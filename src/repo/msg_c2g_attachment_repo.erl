-module(msg_c2g_attachment_repo).
-moduledoc "Durable reference-only reservation for one confirmed group attachment message.".
-export([reserve/6, finish/3, project_anchor/7]).

%% The restricted database runtime may invoke only the exact definer routines.
%% The old attachment identity and direct winner rules are never relaxed.
-spec reserve(binary(), pos_integer(), pos_integer(), binary(), map(), binary()) ->
    {ok, binary() | committed} | false.
reserve(Id, From, Group, Type, #{<<"uri">> := Key, <<"size">> := Size} = Body, Digest) ->
    try
        Token = binary:encode_hex(crypto:strong_rand_bytes(16), lowercase),
        Timeout = application:get_env(imboy_journal, default_timeout, 5000),
        LeaseMs = min(120000, max(30000, 2 * Timeout + 10000)),
        case
            elib_pg:with_deadlock_retry_tx(fun(Conn) ->
                ok = workspace_guard:abort_on_error(
                    attachment_ds:ensure_upload_scope_tx_retryable(Conn, {group, Group}, From)
                ),
                claim(Conn, Id, From, Group, Type, Key, Size, Body, Digest, Token, LeaseMs)
            end)
        of
            {ok, committed} ->
                {ok, committed};
            {ok, ClaimToken} when is_binary(ClaimToken), byte_size(ClaimToken) =:= 32 ->
                {ok, ClaimToken};
            false ->
                false;
            {error, forbidden} ->
                false;
            _ ->
                %% A transaction return can represent an uncertain outcome. Do
                %% NOT release any possible reservation and never ACK here.
                %% Preserve bounded observability without logging reference,
                %% credential, or database exception contents.
                logger:warning("group attachment reservation transaction unavailable"),
                false
        end
    catch
        _:_ -> false
    end;
reserve(_, _, _, _, _, _) ->
    false.

claim(Conn, Id, From, Group, Type, Key, Size, Body, Digest, Token, LeaseMs) ->
    Sql = <<"SELECT public.fn_c2g_attachment_claim($1,$2,$3,$4,$5,$6,$7,$8,$9,$10) AS state">>,
    Sha = maps:get(<<"file_hash256">>, Body, null),
    case
        elib_pg:query(
            Conn, Sql, [Id, From, Group, Key, Digest, Type, Size, Sha, Token, LeaseMs]
        )
    of
        {ok, [#{<<"state">> := <<"claimed">>}]} -> {ok, Token};
        {ok, [#{<<"state">> := <<"committed">>}]} -> {ok, committed};
        _ -> false
    end.

%% Only a proven non-append for the current token, without any historical
%% uncertain attempt, releases the reference. A crash/timeout/concurrent
%% expired claimant can only retain it. A successful Ra ACK remains durable
%% even if bookkeeping fails; projection resolves the reservation.
-spec finish(binary(), binary() | committed, definite_reject | uncertain) -> ok.
finish(_, committed, _) ->
    ok;
finish(Id, Token, Outcome) ->
    try
        case
            elib_pg:with_deadlock_retry_tx(fun(Conn) ->
                elib_pg:query(
                    Conn,
                    <<"SELECT public.fn_c2g_attachment_finish($1,$2,$3) AS finished">>,
                    [Id, Token, atom_to_binary(Outcome, utf8)]
                )
            end)
        of
            {ok, [_]} -> ok;
            _ -> logger:warning("group attachment reservation finish unavailable")
        end
    catch
        _:_ -> logger:warning("group attachment reservation finish unavailable")
    end,
    ok.

%% A projection binds the exact authoritative sequence once, and transitions
%% the reservation in the same transaction as the message/recipient snapshot.
%% The definer only returns bound=true for an actual new anchor write.
-spec project_anchor(pid(), binary(), integer(), integer(), integer(), binary(), binary()) -> ok.
project_anchor(Conn, MsgId, FromId, Gid, Seq, Key, Digest) ->
    Sql = <<"SELECT * FROM public.fn_c2g_attachment_project($1,$2,$3,$4,$5,$6)">>,
    case elib_pg:query(Conn, Sql, [MsgId, FromId, Gid, Seq, Key, Digest]) of
        {ok, [#{<<"attachment_id">> := Row, <<"bound">> := true}]} ->
            msg_store_repo:audit_group_anchor_binds(Conn, MsgId, FromId, Gid, Seq, [
                #{<<"id">> => Row}
            ]);
        {ok, [#{<<"bound">> := false}]} ->
            ok;
        Other ->
            throw({rollback, {attachment_anchor_bind_failed, Other}})
    end.
