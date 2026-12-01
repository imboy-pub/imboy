-module(v5_session_deadline_tests).
-moduledoc "U-BE-03：V5 上传会话 deadline 状态机真库验证（隔离 DB，SELF-CLEANING）。\n"
"合同（02 §12 / attach_pending_repo 头注）：\n"
"  - 会话绝对 deadline = 登记 + 2h，库内 trigger 不可延长（23510）；\n"
"  - deadline 内：status 可回查（registered），renew 可同 key 重签\n"
"    （GREATEST 单调，不延长 deadline）；\n"
"  - 能力过期而 deadline 未过：仍可 renew（排空窗口）；\n"
"  - deadline 过：renew 拒（not_renewable → handler 410 形状），\n"
"    presign 同 client_upload_id 重试 → session_expired（reupload_new_session）；\n"
"  - 终态（expired，GC/sweep 合法迁移）：renew/presign 重试均不可续期；\n"
"  - 跨主体不可 renew。\n"
"seed 用合成 object_key / client_upload_id / 唯一 uid，不触碰真实平台行；\n"
"after 段强制清理合成行。调用：IMBOY_PG_*=<隔离库> make eunit t=v5_session_deadline_tests".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 900730001).
-define(DIGEST, <<"ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12ab12">>).
-define(CID_LIVE, <<"11111111-1111-4111-8111-000000000001">>).
-define(CID_EXPIRED, <<"22222222-2222-4222-8222-000000000002">>).
-define(CID_TERMINAL, <<"33333333-3333-4333-8333-000000000003">>).

deadline_test_() ->
    {setup, fun eunit_runner:eunit_setup/0, fun eunit_runner:eunit_cleanup/1, fun(_S) ->
        {timeout, 60, ?_test(run_deadline())}
    end}.

snapshot(Filename) ->
    #{
        <<"subject">> =>
            #{<<"kind">> => <<"user">>, <<"principal">> => integer_to_binary(?UID)},
        <<"declaration">> => #{
            <<"filename">> => Filename,
            <<"mime">> => <<"image/jpeg">>,
            <<"scope">> => <<"private">>,
            <<"scope_ref">> => null
        }
    }.

%% seed 直接 INSERT 合成行（与 fn_v5_register_pending 产物同形），deadline/
%% expiry 由用例控制；upload_registration 与 attach_logic:presign 重试快照
%% jsonb 等值，保证 replay 快照等值校验（23510 门）通过。
seed(Key, Cid, DeadlineSql, ExpirySql) ->
    Reg = jsone:encode(snapshot(<<"u-be-03.jpg">>)),
    Bucket = elib_oss:get_bucket(<<"private">>),
    Sql = [
        <<
            "INSERT INTO attach_pending (object_key, bucket, scope, creator_user_id, "
            "storage_driver, storage_namespace, storage_container, storage_locator_sha256, "
            "client_upload_id, upload_registration, session_deadline, upload_expires_at, "
            "session_state) VALUES ($1,$2,'private',$3,'garage','s3v3ua1-ns',"
            "'s3v3ua1-container',$4,$5,$6::jsonb,"
        >>,
        DeadlineSql,
        <<",">>,
        ExpirySql,
        <<",'registered') ON CONFLICT (object_key) DO NOTHING">>
    ],
    case elib_pg:query(iolist_to_binary(Sql), [Key, Bucket, ?UID, ?DIGEST, Cid, Reg]) of
        {ok, _} -> ok;
        {error, R} -> erlang:error({seed_failed, R})
    end.

cleanup() ->
    elib_pg:query(
        <<"DELETE FROM attach_pending WHERE creator_user_id=$1">>, [?UID]
    ),
    ok.

now_sec() ->
    {ok, Rows} = elib_pg:query(
        <<"SELECT extract(epoch from now())::bigint AS now_sec">>, []
    ),
    [Row] = Rows,
    ec_cnv:to_integer(maps:get(<<"now_sec">>, Row)).

run_deadline() ->
    Now = now_sec(),
    KeyLive = <<"s3v3ua1-deadline/live.jpg">>,
    KeyExp = <<"s3v3ua1-deadline/expired.jpg">>,
    KeyTerm = <<"s3v3ua1-deadline/terminal.jpg">>,
    ok =
        seed(
            KeyLive,
            ?CID_LIVE,
            <<"now() + interval '30 minutes'">>,
            <<"now() + interval '10 minutes'">>
        ),
    ok =
        seed(
            KeyExp,
            ?CID_EXPIRED,
            <<"now() - interval '5 seconds'">>,
            <<"now() - interval '1 hour'">>
        ),
    ok =
        seed(
            KeyTerm,
            ?CID_TERMINAL,
            <<"now() + interval '30 minutes'">>,
            <<"now() + interval '10 minutes'">>
        ),
    try
        %% --- 1. deadline 内：status 可回查（registered + 本人可读 + deadline 在场） ---
        {ok, LiveRow} = attachment_ds:status_lookup(?CID_LIVE),
        ?assertEqual(<<"registered">>, maps:get(<<"session_state">>, LiveRow)),
        ?assertEqual(?UID, maps:get(<<"creator_user_id">>, LiveRow)),
        ?assert(is_binary(maps:get(<<"session_deadline">>, LiveRow))),
        ?assert(is_binary(maps:get(<<"upload_expires_at">>, LiveRow))),

        %% --- 2. deadline 内：renew 同 key 重签成功，deadline 不延长 ---
        {ok, #{committed_expires_at := Committed, deadline := RenewDeadline}} =
            attachment_ds:renew_capability(KeyLive, ?UID, Now + 300),
        ?assert(RenewDeadline > Now + 1500),
        ?assert(Committed > Now),
        ?assert(Committed =< RenewDeadline),
        {ok, LiveRow2} = attachment_ds:status_lookup(?CID_LIVE),
        ?assertEqual(
            maps:get(<<"session_deadline">>, LiveRow),
            maps:get(<<"session_deadline">>, LiveRow2)
        ),

        %% --- 3. deadline 库内不可延长（trigger 23510） ---
        {error, Err3} =
            elib_pg:query(
                <<
                    "UPDATE attach_pending SET session_deadline = now() + interval '2 hours' "
                    "WHERE object_key=$1"
                >>,
                [KeyLive]
            ),
        ?assert(is_deadline_immutable_error(Err3)),

        %% --- 4. 能力已过而 deadline 未过：仍可 renew（排空窗口；置 NULL 避免
        %%        触发「expiry cannot shrink」守卫，等价能力自然过期后的旧行） ---
        {ok, _} = elib_pg:query(
            <<"UPDATE attach_pending SET upload_expires_at = NULL WHERE object_key=$1">>,
            [KeyLive]
        ),
        {ok, #{committed_expires_at := Committed4}} =
            attachment_ds:renew_capability(KeyLive, ?UID, Now + 120),
        ?assert(Committed4 >= Now + 120),

        %% --- 5. deadline 过：renew 拒（not_renewable → handler 410 形状）；
        %%        status 仍可读（排空观察窗口不关闭） ---
        {error, not_renewable} = attachment_ds:renew_capability(KeyExp, ?UID, Now + 120),
        {ok, ExpRow} = attachment_ds:status_lookup(?CID_EXPIRED),
        ?assert(is_binary(maps:get(<<"session_deadline">>, ExpRow))),

        %% --- 6. deadline 过：presign 同 client_upload_id 重试 → session_expired
        %%        （handler 映射 410 reupload_new_session；不给任何新能力） ---
        {error, session_expired} =
            attach_logic:presign(
                ?UID, <<"u-be-03.jpg">>, <<"image/jpeg">>, <<"private">>, undefined, ?CID_EXPIRED
            ),

        %% --- 7. 终态 expired（合法迁移 registered→expired，GC/sweep 同款）：
        %%        renew 与 presign 重试均不可续期 ---
        {ok, _} = elib_pg:query(
            <<"UPDATE attach_pending SET session_state='expired' WHERE object_key=$1">>,
            [KeyTerm]
        ),
        {error, not_renewable} = attachment_ds:renew_capability(KeyTerm, ?UID, Now + 120),
        {error, session_not_renewable} =
            attach_logic:presign(
                ?UID, <<"u-be-03.jpg">>, <<"image/jpeg">>, <<"private">>, undefined, ?CID_TERMINAL
            ),

        %% --- 8. 他人会话不可 renew（跨主体 not_renewable；handler 归一 404） ---
        {error, not_renewable} = attachment_ds:renew_capability(KeyLive, ?UID + 1, Now + 120),
        ok
    after
        cleanup()
    end.

%% epgsql 错误形状跨版本有 record/tuple 变体，按格式化文本匹配 23510。
is_deadline_immutable_error(Err) ->
    Bin = iolist_to_binary(io_lib:format("~120p", [Err])),
    binary:match(Bin, <<"23510">>) =/= nomatch orelse
        binary:match(Bin, <<"deadline immutable">>) =/= nomatch.
