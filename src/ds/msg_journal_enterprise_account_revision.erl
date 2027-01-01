-module(msg_journal_enterprise_account_revision).
-moduledoc "Journal revision for the account state used by enterprise message authorization.".

-export([prepare_change_tx/2, verified_tx/2]).

-spec prepare_change_tx(epgsql:connection(), pos_integer()) -> ok.
prepare_change_tx(Conn, User) ->
    ok = lock_account(Conn, User, <<"FOR NO KEY UPDATE">>),
    %% Physical account deletion/disable must not race a durable committed
    %% typed group decision awaiting PG projection. Lock above serializes
    %% reservation vs writer; if a pending exact target exists retry later.
    case enterprise_group_system_mutation_repo:pending_user_tx(Conn, User) of
        {ok,false}->prepare_unblocked_tx(Conn,User);
        _->elib_pg:abort({abort_tx,security_gate_closed})
    end.

prepare_unblocked_tx(Conn,User) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} -> ok;
        {ok, {ra, Epoch}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            case msg_journal_enterprise_nonce:check_ready_epoch(Epoch, Timeout) of
                ok -> prepare_once_tx(Conn, User);
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

prepare_once_tx(Conn, User) ->
    Setting = <<"imboy.enterprise_account_", (integer_to_binary(User))/binary>>,
    case elib_pg:query(Conn, <<"SELECT current_setting($1,true) AS prepared">>, [Setting]) of
        {ok, [#{<<"prepared">> := <<"yes">>}]} ->
            ok;
        {ok, [_]} ->
            _ = journal_revision_guard:prepare_tx(Conn, key(User), snapshot(User)),
            case elib_pg:query(Conn, <<"SELECT set_config($1,'yes',true)">>, [Setting]) of
                {ok, [_]} -> ok;
                {error, Reason} -> elib_pg:abort({abort_tx, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

%% Follow deletion-worker and guarded status transitions: lock the user row
%% before acquiring its advisory revision lock.
lock_account(Conn, User, LockMode) ->
    Sql = <<"SELECT id FROM public.\"user\" WHERE id=$1 ", LockMode/binary>>,
    case elib_pg:query(Conn, Sql, [User]) of
        {ok, _} -> ok;
        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
    end.

-spec verified_tx(epgsql:connection(), pos_integer()) ->
    {ok, {binary(), pos_integer(), binary()}} | {error, term()}.
verified_tx(Conn, User) ->
    ok = lock_account(Conn, User, <<"FOR SHARE">>),
    Key = key(User),
    case journal_revision_guard:verified_revision_tx(Conn, Key, snapshot(User)) of
        {ok, Revision, <<"active:", _/binary>> = Value} -> {ok, {Key, Revision, Value}};
        {ok, _, <<"inactive">>} -> {error, enterprise_account_inactive};
        {error, _} = Error -> Error
    end.

key(User) -> <<"enterprise-account:", (integer_to_binary(User))/binary>>.

snapshot(User) ->
    fun(Conn) ->
        case
            elib_pg:query(Conn, <<"SELECT status,account_type FROM public.\"user\" WHERE id=$1">>, [
                User
            ])
        of
            {ok, [#{<<"status">> := 1, <<"account_type">> := Type}]} when is_integer(Type) ->
                {ok, <<"active:", (integer_to_binary(Type))/binary>>};
            {ok, [#{<<"status">> := Status}]} when is_integer(Status), Status =/= 1 ->
                {ok, <<"inactive">>};
            {ok, []} ->
                {ok, <<"inactive">>};
            {ok, _} ->
                {error, invalid_enterprise_account_snapshot};
            {error, _} = Error ->
                Error
        end
    end.
