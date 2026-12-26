-module(cs_pg_journal_legacy_inventory).
-moduledoc "Freeze and enumerate the retained PostgreSQL request namespace before Journal cutover.".

-export([begin_enrollment/2, read_page/4, seed_page/4, with_verified_projection_tx/5]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(ID(V), (is_integer(V) andalso V > 0 andalso V =< ?MAX_ID)).

-type scope() :: msg_journal_cs_conversation_revision:scope().
-type enrollment() :: #{
    cutover_id := binary(), session_id := pos_integer(), expected_count := non_neg_integer()
}.

-define(CONVERSATION, <<
    "SELECT journal_cs_enrollment_id AS cutover_id, journal_cs_enrollment_session_id AS session_id,"
    " journal_cs_inventory_count AS expected_count FROM public.enterprise_conversation"
    " WHERE (organization_id,workspace_id,id)=($1,$2,$3) FOR UPDATE"
>>).
-define(SESSION, <<
    "SELECT id FROM public.customer_service_session"
    " WHERE (organization_id,workspace_id,conversation_id,id)=($1,$2,$3,$4)"
    " AND status IN ('queued','active') FOR SHARE NOWAIT"
>>).
-define(CAPTURE, <<
    "WITH captured AS (INSERT INTO public.cs_journal_legacy_inventory"
    " (organization_id,workspace_id,conversation_id,request_key)"
    " SELECT organization_id,workspace_id,conversation_id,"
    " convert_to('cs-msg:','UTF8') || sha256(convert_to(client_msg_id,'UTF8'))"
    " FROM public.enterprise_message WHERE (organization_id,workspace_id,conversation_id)=($1,$2,$3)"
    " RETURNING 1) SELECT count(*) AS expected_count FROM captured"
>>).
-define(STORE, <<
    "UPDATE public.enterprise_conversation SET journal_cs_enrollment_id=$4,"
    " journal_cs_enrollment_session_id=$5, journal_cs_inventory_count=$6"
    " WHERE (organization_id,workspace_id,id)=($1,$2,$3) AND journal_cs_enrollment_id IS NULL"
    " RETURNING journal_cs_enrollment_id AS cutover_id, journal_cs_enrollment_session_id AS session_id,"
    " journal_cs_inventory_count AS expected_count"
>>).
-define(PAGE, <<
    "SELECT k.request_key, c.journal_cs_enrollment_session_id AS session_id,"
    " c.journal_cs_inventory_count AS expected_count FROM public.enterprise_conversation c"
    " LEFT JOIN LATERAL (SELECT i.request_key FROM public.cs_journal_legacy_inventory i"
    " WHERE (i.organization_id,i.workspace_id,i.conversation_id)=(c.organization_id,c.workspace_id,c.id)"
    " AND i.request_key>$5 ORDER BY i.request_key LIMIT $6) k ON true"
    " WHERE (c.organization_id,c.workspace_id,c.id)=($1,$2,$3) AND c.journal_cs_enrollment_id=$4"
    " ORDER BY k.request_key"
>>).

%% This entry point is deliberately separate from send and ownership activation.
%% Reapplying the same scope and session returns the committed capture unchanged.
-spec begin_enrollment(scope(), pos_integer()) -> {ok, enrollment()} | {error, term()}.
begin_enrollment({Org, Workspace, Conversation} = Scope, Session) when
    ?ID(Org), ?ID(Workspace), ?ID(Conversation), ?ID(Session)
->
    Result = elib_pg:with_tx(fun(Conn) -> begin_tx(Conn, Scope, Session) end),
    case Result of
        {rollback, {error, _} = Error} -> Error;
        {rollback, Reason} -> {error, Reason};
        Other -> Other
    end;
begin_enrollment(_, _) ->
    {error, invalid_cs_enrollment_scope}.

begin_tx(Conn, {Org, Workspace, Conversation} = Scope, Session) ->
    Isolation = <<"SELECT current_setting('transaction_isolation') AS isolation">>,
    case query(Conn, Isolation, []) of
        [#{<<"isolation">> := <<"read committed">>}] -> ok;
        _ -> abort(cs_enrollment_requires_read_committed)
    end,
    case cs_pg_journal_policy:guard_workspace_tx(Conn, Org, Workspace) of
        ok -> ok;
        {error, PolicyFailure} -> abort(PolicyFailure)
    end,
    case msg_journal_cs_conversation_revision:lock_tx(Conn, Scope) of
        ok -> ok;
        {error, Reason} -> abort(Reason)
    end,
    Params = [Org, Workspace, Conversation],
    case query(Conn, ?CONVERSATION, Params) of
        [#{<<"cutover_id">> := null}] ->
            capture(Conn, Params, Session);
        [#{<<"session_id">> := Session} = Row] ->
            enrollment(Row);
        [_] ->
            abort(cs_enrollment_session_mismatch);
        [] ->
            abort(cs_enrollment_conversation_missing)
    end.

%% Canonical accept holds the conversation before logging into the CS session.
%% NOWAIT also avoids a lock cycle with any older session-first writers.
capture(Conn, Params, Session) ->
    case query(Conn, ?SESSION, Params ++ [Session]) of
        [#{<<"id">> := Session}] ->
            CaptureMarker = <<"SELECT set_config('imboy.cs_journal_inventory_capture',$1,true)">>,
            Scope = iolist_to_binary(lists:join($:, lists:map(fun integer_to_binary/1, Params))),
            [_] = query(Conn, CaptureMarker, [Scope]),
            [#{<<"expected_count">> := Count}] = query(Conn, ?CAPTURE, Params),
            CutoverId = crypto:strong_rand_bytes(32),
            [Row] = query(Conn, ?STORE, Params ++ [CutoverId, Session, Count]),
            [_] = query(Conn, CaptureMarker, [<<>>]),
            enrollment(Row);
        [] ->
            abort(cs_enrollment_session_missing)
    end.

-spec read_page(scope(), binary(), binary(), pos_integer()) ->
    {ok, enrollment(), [binary()]} | {error, term()}.
read_page({Org, Workspace, Conversation}, CutoverId, After, Limit) when
    ?ID(Org),
    ?ID(Workspace),
    ?ID(Conversation),
    is_binary(CutoverId),
    byte_size(CutoverId) =:= 32,
    is_binary(After),
    (After =:= <<>> orelse byte_size(After) =:= 39),
    is_integer(Limit),
    Limit > 0,
    Limit =< 128
->
    case elib_pg:query(?PAGE, [Org, Workspace, Conversation, CutoverId, After, Limit]) of
        {ok, [Row | _] = Rows} ->
            {ok, Capture} = enrollment(Row#{<<"cutover_id">> => CutoverId}),
            {ok, Capture, [Key || #{<<"request_key">> := <<"cs-msg:", _:32/binary>> = Key} <- Rows]};
        {ok, []} ->
            {error, cs_enrollment_not_found};
        {error, _} = Error ->
            Error
    end;
read_page(_, _, _, _) ->
    {error, invalid_cs_enrollment_page}.

%% Callers may resume from a returned cursor or restart from the empty
%% cursor. Ra reserves each key once and refuses to finish short of count.
-spec seed_page(scope(), binary(), binary(), pos_integer()) ->
    {ok, {continue, binary()} | ready} | {error, term()}.
seed_page(Scope, CutoverId, After, Timeout) when is_integer(Timeout), Timeout > 0 ->
    Deadline = erlang:monotonic_time(millisecond) + Timeout,
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case read_page(Scope, CutoverId, After, 128) of
                {ok, #{expected_count := Count}, Keys} ->
                    Key = msg_journal_cs_conversation_revision:scope_key(Scope),
                    seed(Tenant, Key, CutoverId, Count, After, Keys, Deadline);
                {error, _} = Error ->
                    Error
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end;
seed_page(_, _, _, _) ->
    {error, invalid_cs_enrollment_timeout}.

seed(Tenant, Key, Id, Count, <<>>, Keys, Deadline) ->
    case legacy_request(Tenant, Key, {begin_seed, Id, Count}, Deadline) of
        {ok, #{cutover_id := Id, phase := ready, expected_count := Count, reserved_count := Count},
            _} ->
            {ok, ready};
        {ok, #{cutover_id := Id, phase := pending, expected_count := Count}, _} ->
            seed_keys(Tenant, Key, Id, Count, Keys, Deadline);
        Error ->
            legacy_error(Error)
    end;
seed(Tenant, Key, Id, Count, _, Keys, Deadline) ->
    seed_keys(Tenant, Key, Id, Count, Keys, Deadline).

seed_keys(Tenant, Key, Id, Count, [], Deadline) ->
    case legacy_request(Tenant, Key, {finish_seed, Id}, Deadline) of
        {ok, #{cutover_id := Id, phase := ready, expected_count := Count, reserved_count := Count},
            _} ->
            {ok, ready};
        Error ->
            legacy_error(Error)
    end;
seed_keys(Tenant, Key, Id, Count, Keys, Deadline) ->
    case legacy_request(Tenant, Key, {reserve_batch, Id, Keys}, Deadline) of
        {ok, #{cutover_id := Id, expected_count := Count, reserved_count := Reserved}, _} when
            is_integer(Reserved), Reserved >= 0, Reserved =< Count
        ->
            {ok, {continue, lists:last(Keys)}};
        Error ->
            legacy_error(Error)
    end.

legacy_request(Tenant, Key, Request, Deadline) ->
    case Deadline - erlang:monotonic_time(millisecond) of
        Remaining when Remaining > 0 ->
            msg_journal_route:request(cs_legacy_reservation, [Tenant, Key, Request, Remaining]);
        _ ->
            {error, cs_seed_timeout}
    end.

legacy_error({ok, {error, Reason}, _}) -> {error, Reason};
legacy_error({error, _} = Error) -> Error;
legacy_error({timeout, _}) -> {error, cs_seed_timeout};
legacy_error(_) -> {error, invalid_cs_seed_reply}.

enrollment(#{
    <<"cutover_id">> := <<_:256>> = Id,
    <<"session_id">> := Session,
    <<"expected_count">> := Count
}) when
    ?ID(Session), is_integer(Count), Count >= 0
->
    {ok, #{cutover_id => Id, session_id => Session, expected_count => Count}};
enrollment(_) ->
    {error, invalid_cs_enrollment}.

%% Called by the projector only after verified Ra provenance and exact scope.
%% The marker identifies a single canonical insert and is cleared before the
%% transaction processes any other event.
-spec with_verified_projection_tx(pid(), scope(), pos_integer(), binary(), fun(() -> T)) -> T.
with_verified_projection_tx(Conn, {Org, Workspace, Conversation}, Id, Client, Project) when
    ?ID(Org), ?ID(Workspace), ?ID(Conversation), ?ID(Id), is_binary(Client), is_function(Project, 0)
->
    <<"cs-msg:", Hash:32/binary>> = msg_journal_cs_accepted_event:request_key(Client),
    Parts = lists:map(fun integer_to_binary/1, [Org, Workspace, Conversation, Id]),
    Marker = iolist_to_binary(lists:join($:, Parts ++ [binary:encode_hex(Hash, lowercase)])),
    marker(Conn, Marker),
    Value = Project(),
    marker(Conn, <<>>),
    Value.

marker(Conn, Value) ->
    Sql = <<"SELECT set_config('imboy.cs_journal_verified_projection',$1,true)">>,
    case query(Conn, Sql, [Value]) of
        [_] -> ok;
        _ -> abort(cs_projection_marker_unavailable)
    end.

query(Conn, Sql, Params) ->
    case elib_pg:query(Conn, Sql, Params) of
        {ok, Rows} -> Rows;
        {error, Reason} -> abort(Reason)
    end.

-spec abort(term()) -> no_return().
abort(Reason) ->
    elib_pg:abort({rollback, {error, Reason}}).
