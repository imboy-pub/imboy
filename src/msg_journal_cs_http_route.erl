-module(msg_journal_cs_http_route).
-moduledoc "Select the owned customer-service message route before enterprise PG authorization.".

-export([scope/3, route/1, discover_route/1, send/3]).

-include("generated/imboy_product_features.hrl").

-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).

-ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS).
scope(Req, Body, Case) ->
    case
        {
            eb_enterprise_http:org_id(Req),
            eb_enterprise_http:workspace_id(Req, Body),
            eb_enterprise_http:path_params(Case, Req)
        }
    of
        {{ok, Org}, {ok, Workspace}, {ok, #{conversation_id := Conversation}}} when
            ?ID(Org), ?ID(Workspace), ?ID(Conversation)
        ->
            {ok, {Org, Workspace, Conversation}};
        {{error, _} = Error, _, _} ->
            Error;
        {_, {error, _} = Error, _} ->
            Error;
        {_, _, {error, _} = Error} ->
            Error;
        _ ->
            {error, {invalid_argument, conversation_id}}
    end.

-else.
scope(_, _, _) -> {error, enterprise_business_feature_not_selected}.
-endif.

route(Scope) ->
    case discover_route(Scope) of
        missing -> pg;
        Route -> Route
    end.

discover_route(Scope) ->
    Key = msg_journal_cs_send_authority:ownership_key(Scope),
    case classify(journal_revision_guard:read_states([Key]), Key) of
        check_pg -> known_unowned(Scope);
        Route -> Route
    end.

classify({ok, States}, Key) when is_map(States) ->
    case maps:get(Key, States, unknown) of
        {resolved, Revision, <<"owned">>} when ?ID(Revision) -> wal;
        {resolved, Revision, <<"unowned">>} when ?ID(Revision) -> check_pg;
        missing -> check_pg;
        _ -> unavailable
    end;
%% A successful exact PG read may prove unowned even if Ra is unavailable.
%% A successful scoped miss is safe to pass to the existing authenticated error path.
classify({error, _}, _) ->
    check_pg;
classify(_, _) ->
    unavailable.

known_unowned({Org, Workspace, Conversation}) ->
    %% Read old schemas without probing undefined columns inside a transaction.
    %% The canonical write fence independently rejects enrollment races.
    Sql = <<
        "SELECT COALESCE(to_jsonb(c)->>'journal_cs_owned','false')='false'"
        " AND (to_jsonb(c)->>'journal_cs_enrollment_id') IS NULL AS unowned"
        " FROM public.enterprise_conversation c WHERE (organization_id,workspace_id,id)=($1,$2,$3)"
    >>,
    case elib_pg:query(Sql, [Org, Workspace, Conversation]) of
        {ok, [#{<<"unowned">> := true}]} -> pg;
        {ok, []} -> missing;
        _ -> unavailable
    end.

send(Scope, Auth, #{sender_type := <<"business_identity">>, client_msg_id := Client} = Params) ->
    Input = #{
        client_msg_id => Client,
        body => maps:get(body, Params, <<>>),
        asset_ids => maps:get(asset_ids, Params, [])
    },
    Hint = maps:get(identity_id, Params, undefined),
    case
        msg_journal_cs_send:send(
            Scope, Auth, Input, Hint, fun msg_journal_cs_materializer:prepare/5, send_timeout()
        )
    of
        {ok, Receipt} -> {ok, response(Scope, Input, Receipt)};
        {error, _} = Error -> Error
    end;
send(_, _, _) ->
    {error, {invalid_argument, sender_type}}.

send_timeout() ->
    application:get_env(imboy_journal, default_timeout, 5000).

response(
    {Org, Workspace, Conversation},
    #{client_msg_id := Client},
    #{message_id := Message, accepted_at_ms := Stamp, identity := Identity, actor := Actor}
) ->
    #{
        accepted => true,
        message_id => Message,
        message => #{
            id => Message,
            organization_id => Org,
            workspace_id => Workspace,
            conversation_id => Conversation,
            sender_type => <<"business_identity">>,
            sender_business_identity_id => Identity,
            actor_user_id => Actor,
            client_msg_id => Client,
            created_at => Stamp div 1000
        }
    }.

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").

owned_route_test() ->
    Key = <<"test">>,
    ?assertEqual(wal, classify({ok, #{Key => {resolved, 11, <<"owned">>}}}, Key)),
    ?assertEqual(unavailable, classify({ok, #{Key => {pending, 12}}}, Key)),
    ?assertEqual(unavailable, classify({ok, #{Key => {resolved, 0, <<"owned">>}}}, Key)),
    ?assertEqual(unavailable, classify({ok, #{}}, Key)),
    ?assertEqual(check_pg, classify({ok, #{Key => missing}}, Key)),
    ?assertEqual(check_pg, classify({error, unavailable}, Key)).
-endif.
