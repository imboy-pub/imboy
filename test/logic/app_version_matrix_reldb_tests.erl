-module(app_version_matrix_reldb_tests).
-moduledoc "U-BE-01：合成版本记录矩阵真库验证（隔离 DB，SELF-CLEANING）。\n"
"使用专属合成平台 type（<<\"s3v3ua1-android\">> 等），不触碰任何真实平台行\n"
"（android/ios/web/macos）；after 段强制清理合成行。\n"
"调用：IMBOYENV=local IMBOY_PG_*=<隔离库> make eunit t=app_version_matrix_reldb_tests\n"
"或独立 runner（eunit:test([app_version_matrix_reldb_tests])）。\n"
"断言 check/3 软提示矩阵 + min_vsn_gate/2 硬门矩阵与策略表一致。".

-include_lib("eunit/include/eunit.hrl").

-define(SYN_TYPE, <<"s3v3ua1-android">>).
-define(SYN_TYPE_NOPOLICY, <<"s3v3ua1-ios">>).

matrix_test_() ->
    {setup, fun eunit_runner:eunit_setup/0, fun eunit_runner:eunit_cleanup/1, fun(_S) ->
        {timeout, 60, ?_test(run_matrix())}
    end}.

seed() ->
    %% 合成策略：全局 min_vsn=8.0.0（含 s3v3ua1-android；s3v3ua1-ios 故意不建 policy 行）
    case
        elib_pg:query(
            <<
                "INSERT INTO app_version_policy (id, type, min_vsn, grayscale_enabled, check_interval_hours, status) "
                "VALUES (900710001, $1, '8.0.0', false, 24, 1) ON CONFLICT (id) DO UPDATE SET min_vsn='8.0.0', status=1"
            >>,
            [?SYN_TYPE]
        )
    of
        {ok, _} -> ok;
        {error, R} -> erlang:error({seed_policy_failed, R})
    end,
    %% 合成最新版本行：vsn=10.0.0，min_supported_vsn=9.0.0，recommend，未灰度
    {ok, _} = elib_pg:query(
        <<
            "INSERT INTO app_version (id, region_code, type, package_name, app_name, vsn, download_url, "
            "description, force_update, min_supported_vsn, grayscale_percent, upgrade_type, status, sort, created_at, updated_at) "
            "VALUES (900720001, '', $1, 'pub.s3v3ua1.test', 'S3V3U A1 Matrix', '10.0.0', 'https://example.invalid/dl', "
            "'', false, '9.0.0', 100, 'recommend', 1, 0, now(), now()) "
            "ON CONFLICT (id) DO UPDATE SET vsn='10.0.0', min_supported_vsn='9.0.0', upgrade_type='recommend', status=1, sort=0"
        >>,
        [?SYN_TYPE]
    ),
    ok.

cleanup() ->
    elib_pg:query(<<"DELETE FROM app_version WHERE id IN (900720001)">>, []),
    elib_pg:query(<<"DELETE FROM app_version_policy WHERE id IN (900710001)">>, []),
    ok.

run_matrix() ->
    ok = seed(),
    try
        %% --- 软提示矩阵 check/3（真库 app_version_repo:find 排序取最新） ---
        CheckBelowGlobal = app_version_logic:check(<<"8.0.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckBelowGlobal)),
        ?assertEqual(true, maps:get(<<"updatable">>, CheckBelowGlobal)),

        CheckBelowMinSupported = app_version_logic:check(<<"8.9.9">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckBelowMinSupported)),

        CheckAtMin = app_version_logic:check(<<"9.0.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"recommend">>, maps:get(<<"upgrade_type">>, CheckAtMin)),

        CheckMid = app_version_logic:check(<<"9.5.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"recommend">>, maps:get(<<"upgrade_type">>, CheckMid)),

        CheckLatest = app_version_logic:check(<<"10.0.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"none">>, maps:get(<<"upgrade_type">>, CheckLatest)),
        ?assertEqual(false, maps:get(<<"updatable">>, CheckLatest)),

        CheckAbove = app_version_logic:check(<<"10.1.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"none">>, maps:get(<<"upgrade_type">>, CheckAbove)),

        %% 空 vsn：check 软提示 ec_semver:lt(<<>>, latest)=false → none（软提示
        %% fail-open 边缘）；硬门 min_vsn_gate 归一化 0.0.0 → block（fail-closed）
        CheckEmptyVsn = app_version_logic:check(<<>>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"none">>, maps:get(<<"upgrade_type">>, CheckEmptyVsn)),

        %% force_update=true 覆盖（版本级 force，即使高于 min_supported）
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET force_update=true WHERE id=900720001">>, []
        ),
        CheckForceFlag = app_version_logic:check(<<"9.5.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckForceFlag)),
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET force_update=false WHERE id=900720001">>, []
        ),

        %% 灰度：未命中灰度的设备 none，命中的 recommend
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version_policy SET grayscale_enabled=true WHERE type=$1">>, [?SYN_TYPE]
        ),
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET grayscale_percent=1 WHERE id=900720001">>, []
        ),
        DidHit = pick_gray_did(1),
        DidMiss = pick_gray_did(0),
        CheckGrayHit = app_version_logic:check(<<"9.5.0">>, ?SYN_TYPE, DidHit),
        ?assertEqual(<<"recommend">>, maps:get(<<"upgrade_type">>, CheckGrayHit)),
        CheckGrayMiss = app_version_logic:check(<<"9.5.0">>, ?SYN_TYPE, DidMiss),
        ?assertEqual(<<"none">>, maps:get(<<"upgrade_type">>, CheckGrayMiss)),
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version_policy SET grayscale_enabled=false WHERE type=$1">>, [?SYN_TYPE]
        ),

        %% --- 平台 force 下发现状（U-BE-01 只验证不改策略，2026-12-01）：
        %% --- check/3 无平台守卫，配置 force 即对任意平台（含 macOS/Web）
        %% --- 原样下发 force；约束「macOS/Web 不得下发 force」当前仅靠
        %% --- 管理端配置纪律执行（U-FL-05 死锁风险留证；强制机制属
        %% --- BLOCKED_PRODUCT_DECISION）。本组断言固化该现状，防静默漂移。
        ok = seed_platform(900720003, <<"s3v3ua1-macos">>, <<"10.0.0">>, <<"9.0.0">>, <<"force">>),
        CheckMacosForce = app_version_logic:check(<<"9.5.0">>, <<"s3v3ua1-macos">>, <<"did-m">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckMacosForce)),
        ?assertEqual(true, maps:get(<<"updatable">>, CheckMacosForce)),
        %% 低于最低版本的 macOS 客户端同样得到 force（calculate_upgrade_type
        %% 检查 1：低于 MinVsn → force，与平台无关）
        CheckMacosBelow = app_version_logic:check(<<"8.0.0">>, <<"s3v3ua1-macos">>, <<"did-m">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckMacosBelow)),
        %% force_update=true 布尔位同样原样生效
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET force_update=true WHERE id=900720003">>, []
        ),
        CheckMacosFlag = app_version_logic:check(<<"9.5.0">>, <<"s3v3ua1-macos">>, <<"did-m">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckMacosFlag)),
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET force_update=false WHERE id=900720003">>, []
        ),
        elib_pg:query(<<"DELETE FROM app_version WHERE id=900720003">>, []),

        ok = seed_platform(900720004, <<"s3v3ua1-web">>, <<"10.0.0">>, <<"9.0.0">>, <<"force">>),
        CheckWeb = app_version_logic:check(<<"8.0.0">>, <<"s3v3ua1-web">>, <<"did-w">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckWeb)),
        elib_pg:query(<<"DELETE FROM app_version WHERE id=900720004">>, []),

        %% Android 配置 force 仍原样下发（有 APK 更新动作，可闭环）
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET upgrade_type='force' WHERE id=900720001">>, []
        ),
        CheckAndroidForce = app_version_logic:check(<<"9.5.0">>, ?SYN_TYPE, <<"did-a">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckAndroidForce)),
        {ok, _} = elib_pg:query(
            <<"UPDATE app_version SET upgrade_type='recommend' WHERE id=900720001">>, []
        ),

        %% --- 硬门矩阵 min_vsn_gate/2（真源 = max(policy.min_vsn, row.min_supported_vsn)） ---
        ?assertEqual({block, <<"9.0.0">>}, app_version_logic:min_vsn_gate(<<"8.0.0">>, ?SYN_TYPE)),
        ?assertEqual({block, <<"9.0.0">>}, app_version_logic:min_vsn_gate(<<"8.9.9">>, ?SYN_TYPE)),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"9.0.0">>, ?SYN_TYPE)),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"10.0.0">>, ?SYN_TYPE)),
        ?assertEqual({block, <<"9.0.0">>}, app_version_logic:min_vsn_gate(undefined, ?SYN_TYPE)),

        %% --- 平台无 policy 行：版本级 min_supported_vsn 仍生效 ---
        {ok, _} = elib_pg:query(
            <<
                "INSERT INTO app_version (id, region_code, type, package_name, app_name, vsn, download_url, "
                "description, force_update, min_supported_vsn, grayscale_percent, upgrade_type, status, sort, created_at, updated_at) "
                "VALUES (900720002, '', $1, 'pub.s3v3ua1.test', 'S3V3U A1 Matrix', '10.0.0', 'https://example.invalid/dl', "
                "'', false, '9.0.0', 100, 'recommend', 1, 0, now(), now()) "
                "ON CONFLICT (id) DO UPDATE SET vsn='10.0.0', min_supported_vsn='9.0.0', status=1"
            >>,
            [?SYN_TYPE_NOPOLICY]
        ),
        CheckNoPolicy = app_version_logic:check(<<"8.5.0">>, ?SYN_TYPE_NOPOLICY, <<"did-b">>),
        ?assertEqual(<<"force">>, maps:get(<<"upgrade_type">>, CheckNoPolicy)),
        ?assertEqual(
            {block, <<"9.0.0">>}, app_version_logic:min_vsn_gate(<<"8.5.0">>, ?SYN_TYPE_NOPOLICY)
        ),
        elib_pg:query(<<"DELETE FROM app_version WHERE id=900720002">>, []),

        %% --- 平台无任何版本记录：软提示 none（文档化 rollout 缺省）、硬门 allow（门未配置=未启用） ---
        CheckNoRecord = app_version_logic:check(<<"1.0.0">>, <<"s3v3ua1-missing">>, <<"did-c">>),
        ?assertEqual(false, maps:get(<<"updatable">>, CheckNoRecord)),
        ?assertEqual(<<"none">>, maps:get(<<"upgrade_type">>, CheckNoRecord)),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"1.0.0">>, <<"s3v3ua1-missing">>)),
        ?assertEqual(allow, app_version_logic:min_vsn_gate(<<"1.0.0">>, <<>>))
    after
        cleanup()
    end.

%% 平台维度合成版本行（macOS/Web force 守卫用）：id 唯一 + type 唯一
seed_platform(Id, Type, Vsn, MinSupported, UpgradeType) ->
    {ok, _} = elib_pg:query(
        <<
            "INSERT INTO app_version (id, region_code, type, package_name, app_name, vsn, download_url, "
            "description, force_update, min_supported_vsn, grayscale_percent, upgrade_type, status, sort, created_at, updated_at) "
            "VALUES ($5, '', $1, 'pub.s3v3ua1.test', 'S3V3U A1 Matrix', $2, 'https://example.invalid/dl', "
            "'', false, $3, 100, $4, 1, 0, now(), now()) "
            "ON CONFLICT (id) DO UPDATE SET vsn=$2, min_supported_vsn=$3, upgrade_type=$4, status=1"
        >>,
        [Type, Vsn, MinSupported, UpgradeType, Id]
    ),
    ok.

%% 找一个 phash2(DID,100) 落在 [<Pct] / [>=Pct] 区间的设备 ID（确定性搜索）
pick_gray_did(WantRange) ->
    pick_gray_did(0, WantRange).
pick_gray_did(N, WantRange) ->
    Did = <<"s3v3ua1-did-", (integer_to_binary(N))/binary>>,
    Hash = erlang:phash2(Did, 100),
    case (Hash < 1) =:= (WantRange =:= 1) of
        true -> Did;
        false -> pick_gray_did(N + 1, WantRange)
    end.
