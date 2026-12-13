-module(cs_pg_journal_widget_session).
-moduledoc "Fence visitor access during mutations of its exact customer-service session.".

-export([with_change_tx/4, reconcile/2]).

-include("generated/imboy_product_features.hrl").

-ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE).

-define(SNAPSHOT, <<
    "SELECT contact_id,status,COALESCE(to_jsonb(s)->>'journal_widget_authority','false')='true' AS widget_owned"
    " FROM public.customer_service_session s WHERE (organization_id,workspace_id,conversation_id,id)=($1,$2,$3,$4)"
>>).

%% Caller owns the conversation advisory lock, but has not acquired the
%% session row lock. Prepare before it checks the projection barrier so the
%% same barrier accounts for both human seats and Widget visitors.
-spec with_change_tx(pid(), msg_journal_cs_conversation_revision:scope(), pos_integer(), fun(
    () -> T
)) -> T.
with_change_tx(Conn, Scope, Session, Mutate) ->
    case read(Conn, Scope, Session) of
        {ok, [#{<<"widget_owned">> := true}]} -> prepare_and_mutate(Conn, Scope, Session, Mutate);
        {ok, [#{<<"widget_owned">> := false}]} -> Mutate();
        {ok, []} -> throw({rollback, {error, not_found}});
        {ok, _} -> throw({rollback, {error, cs_widget_authority_unavailable}});
        {error, Reason} -> throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

prepare_and_mutate(Conn, {Org, Workspace, Conversation} = Scope, Session, Mutate) ->
    try
        _ = journal_revision_guard:prepare_tx(
            Conn,
            msg_journal_cs_widget_authority:session_key(Session),
            fun(C) -> snapshot(C, Scope, Session) end
        ),
        Marker = iolist_to_binary(
            lists:join(
                $:,
                lists:map(fun integer_to_binary/1, [Org, Workspace, Conversation, Session])
            )
        ),
        prepare_marker(Conn, Marker),
        Mutate()
    catch
        throw:{abort_tx, Reason} ->
            track_rollback(Scope, Session, {error, {cs_widget_authority_unavailable, Reason}});
        throw:{rollback, Reason} ->
            track_rollback(Scope, Session, Reason)
    end.

prepare_marker(Conn, Marker) ->
    case
        elib_pg:query(Conn, <<"SELECT set_config('imboy.cs_widget_session_prepared',$1,true)">>, [
            Marker
        ])
    of
        {ok, [_]} -> ok;
        {ok, _} -> throw({rollback, {error, cs_widget_authority_unavailable}});
        {error, Reason} -> throw({rollback, {error, cs_pg_common:normalize_error(Reason)}})
    end.

track_rollback(Scope, Session, Reason) ->
    throw({rollback, {cs_journal_widget_session_change, Scope, Session, Reason}}).

-spec reconcile(msg_journal_cs_conversation_revision:scope(), pos_integer()) ->
    ok | {error, term()}.
reconcile(Scope, Session) ->
    try
        journal_revision_guard:reconcile(
            msg_journal_cs_widget_authority:session_key(Session),
            fun(Conn) -> snapshot(Conn, Scope, Session) end
        )
    of
        ok -> ok;
        {error, _} = Error -> Error;
        _ -> {error, cs_widget_authority_unavailable}
    catch
        _:_ -> {error, cs_widget_authority_unavailable}
    end.

read(Conn, {Org, Workspace, Conversation}, Session) ->
    elib_pg:query(Conn, ?SNAPSHOT, [Org, Workspace, Conversation, Session]).

snapshot(Conn, {Org, Workspace, Conversation} = Scope, Session) ->
    case read(Conn, Scope, Session) of
        {ok, [#{<<"widget_owned">> := true, <<"contact_id">> := Contact, <<"status">> := Status}]} ->
            session_value(Org, Workspace, Conversation, Contact, Status);
        {ok, _} ->
            {ok, <<"revoked">>};
        {error, _} = Error ->
            Error
    end.

session_value(Org, Workspace, Conversation, Contact, Status) ->
    case Status of
        <<"queued">> -> encode(Org, Workspace, Conversation, Contact, queued);
        <<"active">> -> encode(Org, Workspace, Conversation, Contact, active);
        <<"closed">> -> encode(Org, Workspace, Conversation, Contact, closed);
        _ -> {error, invalid_widget_session_status}
    end.

encode(Org, Workspace, Conversation, Contact, Status) ->
    {ok,
        msg_journal_cs_widget_authority:session_value(
            Org,
            Workspace,
            Conversation,
            #{contact_id => Contact, status => Status}
        )}.

-else.
with_change_tx(_, _, _, _) -> elib_pg:abort({rollback, {error, feature_disabled}}).
reconcile(_, _) -> {error, feature_disabled}.
-endif.
