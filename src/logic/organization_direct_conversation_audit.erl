-module(organization_direct_conversation_audit).
-moduledoc """
Metadata-only audit adapter for organization direct conversations (T27).

All events reuse the existing append-only `enterprise_audit_event` table via
`enterprise_audit_event_repo`. Detail is built from a strict metadata whitelist
(user ids, conversation id, action/result/reason, message id, counts, statuses)
so message bodies, E2EE payloads, descriptors and keys can never enter audit.
Replay reads the same authorized repository entry and decodes detail rows.
Callers MUST enforce administrator authorization (org-scoped audit permission)
before calling replay/replay_org; those functions return metadata only and can
never return message bodies, E2EE envelopes, descriptors or keys.
""".

-export([record/8, record_tx/9, record_member_change/8, replay/3, replay_org/2]).

-define(RESOURCE, <<"organization_direct_conversation">>).
-define(MAX_PAGE_SIZE, 100).
-define(FORBIDDEN_DETAIL_KEYS, [
    <<"text">>,
    <<"payload">>,
    <<"content">>,
    <<"body">>,
    <<"e2ee">>,
    <<"attachment_descriptor">>,
    <<"descriptor">>,
    <<"ciphertext">>,
    <<"plaintext">>,
    <<"key">>,
    <<"content_key">>
]).
-define(ALLOWED_EXTRA, [
    <<"msg_id">>,
    <<"msg_count">>,
    <<"from_status">>,
    <<"to_status">>,
    <<"target_user_id">>,
    <<"source_kind">>,
    <<"source_id">>
]).

%% @doc Append one metadata-only audit event. Audit failures never roll back or
%% change the caller's primary result; they are logged with metadata only.
-spec record(
    integer(),
    integer() | null | undefined,
    binary(),
    integer() | null | undefined,
    integer() | null | undefined,
    atom() | binary(),
    binary() | null | undefined,
    map()
) -> {ok, integer()} | {error, term()} | ok.
record(Org, Conv, Action, Actor, Peer, Result, Reason, Extra) when
    is_integer(Org), Org > 0, is_binary(Action), byte_size(Action) > 0, is_map(Extra)
->
    append(Org, build_event(Org, Conv, Action, Actor, Peer, Result, Reason, Extra));
record(_, _, _, _, _, _, _, _) ->
    ok.

%% @doc Append on an existing transaction connection (member lifecycle audit).
%% The caller's primary write (e.g. member suspension) is security critical:
%% the audit insert runs under its own SAVEPOINT, so a failed append is rolled
%% back locally and only logged; it can never abort the caller's transaction.
-spec record_tx(
    any(),
    integer(),
    integer() | null | undefined,
    binary(),
    integer() | null | undefined,
    integer() | null | undefined,
    atom() | binary(),
    binary() | null | undefined,
    map()
) -> {ok, integer()} | {error, term()}.
record_tx(Conn, Org, Conv, Action, Actor, Peer, Result, Reason, Extra) when
    is_integer(Org), Org > 0, is_binary(Action), byte_size(Action) > 0, is_map(Extra)
->
    Event = build_event(Org, Conv, Action, Actor, Peer, Result, Reason, Extra),
    case elib_pg:query(Conn, <<"SAVEPOINT orgdm_audit">>, []) of
        {ok, _} ->
            append_isolated_tx(Conn, Org, Event);
        {error, Reason} ->
            logger:warning("organization direct audit savepoint failed: ~p", [Reason]),
            {error, Reason}
    end;
record_tx(_, _, _, _, _, _, _, _, _) ->
    {error, invalid_request}.

append_isolated_tx(Conn, Org, Event) ->
    try enterprise_audit_event_repo:append_tx(Conn, Org, Event) of
        {ok, Id} ->
            _ = elib_pg:query(Conn, <<"RELEASE SAVEPOINT orgdm_audit">>, []),
            {ok, Id};
        {error, Reason} ->
            audit_tx_failed(Conn, Reason)
    catch
        Class:Reason ->
            audit_tx_failed(Conn, {Class, Reason})
    end.

audit_tx_failed(Conn, Reason) ->
    _ = elib_pg:query(Conn, <<"ROLLBACK TO SAVEPOINT orgdm_audit">>, []),
    _ = elib_pg:query(Conn, <<"RELEASE SAVEPOINT orgdm_audit">>, []),
    logger:warning("organization direct audit tx append failed: ~p", [Reason]),
    {error, Reason}.

%% @doc Permission-change metadata event for organization member lifecycle
%% (suspend/restore/remove/leave). Never stores message bodies.
-spec record_member_change(
    integer(),
    binary(),
    integer() | null | undefined,
    integer() | null | undefined,
    binary() | null | undefined,
    binary() | null | undefined,
    atom() | binary(),
    binary() | null | undefined
) -> {ok, integer()} | {error, term()} | ok.
record_member_change(Org, Action, Actor, Target, FromStatus, ToStatus, Result, Reason) when
    is_binary(Action), byte_size(Action) > 0
->
    record(Org, null, Action, valid_actor(Actor), Target, Result, Reason, #{
        <<"target_user_id">> => nullable(Target),
        <<"from_status">> => nullable(FromStatus),
        <<"to_status">> => nullable(ToStatus)
    });
record_member_change(_, _, _, _, _, _, _, _) ->
    ok.

build_event(Org, Conv, Action, Actor, Peer, Result, Reason, Extra) ->
    Detail = maps:merge(
        #{
            <<"organization_id">> => Org,
            <<"conversation_id">> => nullable(Conv),
            <<"actor_user_id">> => valid_actor(Actor),
            <<"peer_user_id">> => nullable(Peer),
            <<"action">> => Action,
            <<"result">> => result_bin(Result),
            <<"reason">> => nullable(Reason),
            <<"occurred_at_ms">> => elib_dt:millisecond()
        },
        metadata_extra(Extra)
    ),
    #{
        resource_type => ?RESOURCE,
        resource_id => nullable(Conv),
        action => Action,
        actor_user_id => valid_actor(Actor),
        actor_role => <<"human">>,
        detail => Detail
    }.

%% @doc Replay audit metadata for one conversation (org + conversation scoped).
-spec replay(pos_integer(), pos_integer(), map()) -> {ok, [map()]} | {error, term()}.
replay(Org, Conv, Opts) when
    is_integer(Org), Org > 0, is_integer(Conv), Conv > 0, is_map(Opts)
->
    read_events(Org, Conv, Opts);
replay(_, _, _) ->
    {error, invalid_request}.

%% @doc Replay organization-wide direct-conversation audit events (includes
%% create denials that have no conversation id yet).
-spec replay_org(pos_integer(), map()) -> {ok, [map()]} | {error, term()}.
replay_org(Org, Opts) when is_integer(Org), Org > 0, is_map(Opts) ->
    case read_events(Org, undefined, Opts) of
        {ok, Direct} ->
            case read_events_type(Org, <<"organization_member">>, undefined, Opts) of
                {ok, Member} -> {ok, Direct ++ Member};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end;
replay_org(_, _) ->
    {error, invalid_request}.

append(Org, Event) ->
    try
        elib_pg:with_tx(fun(Conn) ->
            enterprise_audit_event_repo:append_tx(Conn, Org, Event)
        end)
    of
        {ok, Id} ->
            {ok, Id};
        {error, Reason} ->
            logger:warning("organization direct audit append failed: ~p", [Reason]),
            {error, Reason};
        Other ->
            logger:warning("organization direct audit append unexpected: ~p", [Other]),
            {error, unexpected}
    catch
        Class:Reason ->
            logger:warning("organization direct audit append crashed: ~p:~p", [Class, Reason]),
            {error, {Class, Reason}}
    end.

read_events(Org, ResourceId, Opts) ->
    read_events_type(Org, ?RESOURCE, ResourceId, Opts).

read_events_type(Org, ResourceType, ResourceId, Opts) ->
    Page = opt_int(Opts, <<"page">>, 1),
    Size = min(?MAX_PAGE_SIZE, opt_int(Opts, <<"size">>, 50)),
    try
        elib_pg:with_tx(fun(Conn) ->
            enterprise_audit_event_repo:list_tx(
                Conn,
                Org,
                ResourceType,
                ResourceId,
                #{page => Page, size => Size}
            )
        end)
    of
        {ok, Rows} -> {ok, [shape_row(Row) || Row <- Rows]};
        {error, _} = Error -> Error;
        Other -> {error, Other}
    catch
        Class:Reason -> {error, {Class, Reason}}
    end.

shape_row(Row) ->
    #{
        <<"id">> => maps:get(<<"id">>, Row, 0),
        <<"organization_id">> => maps:get(<<"organization_id">>, Row, null),
        <<"resource_type">> => maps:get(<<"resource_type">>, Row, ?RESOURCE),
        <<"resource_id">> => maps:get(<<"resource_id">>, Row, null),
        <<"action">> => maps:get(<<"action">>, Row, <<>>),
        <<"actor_user_id">> => maps:get(<<"actor_user_id">>, Row, null),
        <<"actor_role">> => maps:get(<<"actor_role">>, Row, null),
        <<"detail">> => sanitize_detail(decode_json(maps:get(<<"detail">>, Row, #{}))),
        <<"created_at">> => maps:get(<<"created_at">>, Row, null)
    }.

metadata_extra(Extra) ->
    maps:fold(
        fun(Key, Value, Acc) ->
            case lists:member(Key, ?ALLOWED_EXTRA) andalso metadata_value(Value) of
                true -> Acc#{Key => Value};
                false -> Acc
            end
        end,
        #{},
        Extra
    ).

metadata_value(Value) when is_binary(Value), byte_size(Value) =< 128 -> true;
metadata_value(Value) when is_integer(Value); Value =:= null -> true;
metadata_value(_) -> false.

nullable(null) -> null;
nullable(undefined) -> null;
nullable(Value) -> Value.

valid_actor(Actor) when is_integer(Actor), Actor > 0 -> Actor;
valid_actor(_) -> null.

result_bin(Value) when is_atom(Value) -> atom_to_binary(Value, utf8);
result_bin(Value) when is_binary(Value) -> Value;
result_bin(_) -> <<"unknown">>.

%% Defense in depth for replay output: even if a legacy/other audit writer
%% stored a body-like key, replay never returns those keys to callers.
sanitize_detail(Map) when is_map(Map) ->
    maps:filter(
        fun(Key, _Value) -> not lists:member(Key, ?FORBIDDEN_DETAIL_KEYS) end,
        Map
    );
sanitize_detail(Value) ->
    Value.

decode_json(Value) when is_binary(Value) ->
    try jsone:decode(Value, [{object_format, map}]) of
        Map when is_map(Map) -> Map;
        _ -> #{}
    catch
        _:_ -> #{}
    end;
decode_json(Value) when is_map(Value) ->
    Value;
decode_json(_) ->
    #{}.

opt_int(Opts, Key, Default) ->
    AtomKey =
        try binary_to_existing_atom(Key, utf8) of
            A -> A
        catch
            _:_ -> Key
        end,
    case maps:get(Key, Opts, maps:get(AtomKey, Opts, Default)) of
        N when is_integer(N), N > 0 -> N;
        _ -> Default
    end.
