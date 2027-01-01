-module(enterprise_announcement_group_revision).
-moduledoc "Fence explicit integration-system announcement group targets before committed configuration changes.".
-export([prepare_replace_tx/5, prepare_display_tx/2, verified_tx/5, snapshot_tx/4]).

%% Caller already locked org and system row and validated exact configuration
%% version and target scope. Use only changed groups, in sorted order.
-spec prepare_replace_tx(epgsql:connection(), pos_integer(), pos_integer(), [map()], [map()]) ->
    ok | {error, term()}.
prepare_replace_tx(Conn, Org, Source, Before, After) ->
    Old = group_ids(Before),
    New = group_ids(After),
    prepare_tx(Conn, Source, [{Org, G} || G <- lists:usort((Old -- New) ++ (New -- Old))]).

group_ids(Rows) ->
    lists:usort([G || #{<<"type">> := <<"group">>, <<"id">> := G} <- Rows]).

%% The display CAS path MUST hold the source row lock, validate version,
%% and call this before UPDATE. One source row serializes all target edits.
-spec prepare_display_tx(epgsql:connection(), pos_integer()) -> ok | {error, term()}.
prepare_display_tx(Conn, Source) ->
    Sql = <<"SELECT organization_id,target_id FROM public.enterprise_announcement_target_grant"
        " WHERE system_id=$1 AND target_type='group' ORDER BY organization_id,target_id">>,
    case elib_pg:query(Conn, Sql, [Source]) of
        {ok, Rows} ->
            prepare_tx(Conn, Source, [{O, G} || #{<<"organization_id">> := O, <<"target_id">> := G} <- Rows]);
        {error, _} = Error -> Error
    end.

prepare_tx(_, _, []) -> ok;
prepare_tx(Conn, Source, Groups) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} -> ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_ra_tx(Conn, Source, lists:usort(Groups));
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

prepare_ra_tx(Conn, Source, Groups) ->
    %% Existing guard atomically records unresolved revision in Ra BEFORE PG
    %% mutation, and reconciles actual committed outcome after transaction.
    try
        lists:foreach(fun({Org, Group}) ->
            Key = imboy_journal_enterprise_system_group:target_key(Org, Source, Group),
            _ = journal_revision_guard:prepare_tx(Conn, Key, snapshot(Org, Source, Group))
        end, Groups),
        ok
    catch
        throw:{abort_tx, Reason} -> {error, Reason}
    end.

%% Caller already completed existing enterprise_announcement_send_scope
%% authorization (its org/system FOR SHARE protects ordering with mutations),
%% verified account active:3 and exact server shadow/display. Keep this PG
%% transaction OPEN until publication of the exact resource grant.
-spec verified_tx(epgsql:connection(), pos_integer(), pos_integer(), pos_integer(), map()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
verified_tx(Conn, Org, Source, Group, #{shadow_uid := Shadow, display_name := Display}) ->
    Key = imboy_journal_enterprise_system_group:target_key(Org, Source, Group),
    Expected = imboy_journal_enterprise_system_group:target_value(Shadow, Display),
    case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(Org, Source, Group)) of
        {ok, Revision, Expected} -> {ok, {Key, Revision, Expected}};
        {ok, _, _} -> {error, enterprise_resource_stale};
        {error, _} = Error -> Error
    end.

snapshot(Org, Source, Group) ->
    fun(Conn) -> snapshot_tx(Conn, Org, Source, Group) end.

%% Nonlocking committed reads are required while holding advisory revision
%% lock: no lock inversion. Source status and shadow status are independently
%% protected by existing source/account revision rules; this key binds the
%% explicit target, registered display snapshot, and exact esys shadow UID.
-spec snapshot_tx(epgsql:connection(), pos_integer(), pos_integer(), pos_integer()) ->
    {ok, binary()} | {error, term()}.
snapshot_tx(Conn, Org, Source, Group) ->
    Sql = <<"SELECT u.id AS shadow_uid,s.display_name FROM public.enterprise_announcement_target_grant g"
        " JOIN public.enterprise_integration_system s ON s.id=g.system_id"
        " JOIN public.\"user\" u ON u.account=$4 AND u.account_type=3"
        " WHERE g.organization_id=$1 AND g.system_id=$2 AND g.target_type='group' AND g.target_id=$3">>,
    Account = <<"esys_", (integer_to_binary(Source))/binary>>,
    case elib_pg:query(Conn, Sql, [Org, Source, Group, Account]) of
        {ok, [#{<<"shadow_uid">> := Shadow, <<"display_name">> := Display}]}
            when is_integer(Shadow), Shadow > 0, is_binary(Display),
                 byte_size(Display) > 0, byte_size(Display) =< 256 ->
            {ok, imboy_journal_enterprise_system_group:target_value(Shadow, Display)};
        {ok, []} -> {ok, <<0>>};
        {ok, _} -> {error, invalid_announcement_target_snapshot};
        {error, _} = Error -> Error
    end.
