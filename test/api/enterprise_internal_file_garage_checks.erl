-module(enterprise_internal_file_garage_checks).
-export([run/0]).
-include_lib("eunit/include/eunit.hrl").

internal_file_garage_test_() ->
    case missing_garage_env() of
        none ->
            {timeout, 900, fun run/0};
        Name ->
            fun() -> error({missing_garage_env, Name}) end
    end.

run() ->
    {ok, _} = application:ensure_all_started(inets),
    %% V3-14 S3-only 直传：真 Garage env 必须先于 setup_all 声明——
    %% application:load(imboy) 会以 -config 覆盖裸 set_env，故经
    %% declare_real_garage/1（persistent_term）显式声明本套件拥有的 env；
    %% fixture 据此冻结 registry Record（namespace/container/endpoint），
    %% 且不安装 S3 替身（PUT/HEAD/GET 打真实例）。
    ok = intbe02_http_support:declare_real_garage(#{
        endpoint => env("IMBOY_TEST_ENDPOINT"),
        bucket => <<"synthetic-enterprise-assets">>,
        region => <<"garage">>,
        access_key => env("IMBOY_TEST_ACCESS"),
        secret_key => env("IMBOY_TEST_SECRET")
    }),
    %% R05b：应用域凭证腿已被 R04 删除——setup 换 sso_support（=http setup_all
    %% + ibs_ 系统种子），主腿走 sys_headers/1。
    S = intbe02_sso_support:setup_all(),
    try
        journey(S),
        io:format("INTERNAL_FILE_REAL_GARAGE_RESULT=ok~n")
    after
        intbe02_sso_support:teardown_all(S),
        application:unset_env(imboy, garage),
        inttest_marker_db:release(S)
    end.

journey(S) ->
    C = maps:get(conn, S),
    Auth = intbe02_sso_support:sys_headers(S),
    SysId = maps:get(system_id, maps:get(sso, S)),
    Before = count(
        C,
        <<"SELECT count(*)::int AS n FROM enterprise_audit_event WHERE action='file.confirmed'">>,
        []
    ),
    Bytes = <<"synthetic real Internal file bytes">>,
    {Presign, Key} = presign_and_missing(S, C, Auth, SysId, Before),
    Body = #{<<"object_key">> => Key},
    real_upload(Presign, Key, Bytes),
    check_foreign(S, C, Auth, Key, Bytes, Before),
    Confirmed = confirm(S, C, Auth, Body, Key, Bytes),
    check_row(C, SysId, Key, Confirmed, Bytes),
    replay(S, C, Auth, Body, Key, Confirmed, Before).

presign_and_missing(S, C, Auth, SysId, Before) ->
    Presign = ok_json(
        post(
            S,
            <<"/api/internal/v1/files/presign">>,
            #{
                <<"file_name">> => <<"real-internal.txt">>,
                <<"mime_type">> => <<"text/plain">>,
                <<"size_bytes">> => 1
            },
            Auth,
            <<"real-file-presign">>
        )
    ),
    Key = maps:get(<<"object_key">>, Presign),
    ?assert(enterprise_asset_repo:owned_key(Key, integration_system, 995101, SysId)),
    Body = #{<<"object_key">> => Key},
    Missing = post(S, <<"/api/internal/v1/files/confirm">>, Body, Auth, <<"real-file-missing">>),
    error_json(Missing, <<"invalid_request">>),
    ?assertEqual(0, attachment_count(C, Key)),
    ?assertEqual(1, pending_count(C, Key)),
    ?assertEqual(
        Before,
        count(
            C,
            <<"SELECT count(*)::int AS n FROM enterprise_audit_event WHERE action='file.confirmed'">>,
            []
        )
    ),
    io:format("INTERNAL_FILE_MISSING_OBJECT_ROLLBACK=PASS~n"),
    {Presign, Key}.

real_upload(Presign, Key, Bytes) ->
    Url = binary_to_list(maps:get(<<"put_url">>, Presign)),
    {ok, {{_, PutStatus, _}, _, _}} = httpc:request(
        put,
        {Url, [], "text/plain", Bytes},
        [{timeout, 10000}],
        [{body_format, binary}]
    ),
    ?assert(PutStatus =:= 200 orelse PutStatus =:= 201 orelse PutStatus =:= 204),
    {ok, #{size := Size, content_type := Type}} = elib_oss:head_object(
        elib_oss:get_bucket(<<"enterprise">>), Key
    ),
    ?assertEqual(byte_size(Bytes), Size),
    ?assertEqual(<<"text/plain">>, Type),
    io:format("INTERNAL_FILE_PRESIGN_REAL_PUT_HEAD=PASS~n").

%% R05b：跨 Org 系统凭证（绑定 995102 的第二个 ibs_ 系统；一次性段 99595x，
%% 与 sso_support 995901/995902 不冲突）：995102 域对 995101 域 Key 的
%% confirm 必须 resource_not_found（同体不可见）。返回带本系统外部组织头的
%% sys_headers 形状（post/merge 直接消费）。
foreign_system_headers(C) ->
    SysId = 995951,
    KeyId = 995952,
    Prefix = <<"ibs_995952">>,
    Secret = <<"intapi_foreign_secret_0123456789abcdefgh">>,
    ExtOrg = <<"intapi-file-foreign-ext-org">>,
    ok = insert(
        C,
        <<
            "INSERT INTO enterprise_integration_system"
            " (id,name,display_name,status) VALUES ($1,'intapi-file-foreign-sys',"
            "'intapi-file-foreign-sys','active') ON CONFLICT (name) DO NOTHING"
        >>,
        [SysId]
    ),
    ok = insert(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id, external_organization_id, organization_id, enabled)"
            " VALUES ($1,$2,995102,true)"
        >>,
        [SysId, ExtOrg]
    ),
    {ok, PageKey} = application:get_env(imboy, postgre_aes_key),
    {ok, SecretEnc} = elib_cipher:aes_gcm_encrypt(Secret, crypto:hash(sha256, PageKey)),
    ok = insert(
        C,
        <<
            "INSERT INTO enterprise_integration_access_key"
            " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
            " VALUES ($1,$2,$3,'active',$4)"
        >>,
        [KeyId, SysId, Prefix, SecretEnc]
    ),
    #{
        <<"x-imboy-organization">> => ExtOrg,
        signed_credential => <<Prefix/binary, ".", Secret/binary>>
    }.

insert(C, Sql, Params) ->
    case elib_pg:query(C, Sql, Params) of
        {ok, _} -> ok;
        {error, Reason} -> erlang:error({internal_file_foreign_seed_sql_error, Reason})
    end.

foreign_object(C, Bytes) ->
    {ok, ForeignApp} = enterprise_application_repo:create_tx(
        C, 995102, <<"real-file-foreign-app">>, <<"synthetic foreign storage app">>, null
    ),
    Foreign = enterprise_asset_repo:build_object_key(
        995102, maps:get(<<"id">>, ForeignApp), <<"foreign.txt">>
    ),
    Bucket = elib_oss:get_bucket(<<"enterprise">>),
    {ok, inserted} = enterprise_asset_repo:pending_add_tx(C, Foreign, Bucket, <<"enterprise">>),
    {ok, ForeignUrl} = elib_oss:presign_put_for_key(Bucket, Foreign, <<"text/plain">>, 60),
    {ok, {{_, ForeignPutStatus, _}, _, _}} = httpc:request(
        put,
        {binary_to_list(ForeignUrl), [], "text/plain", Bytes},
        [{timeout, 10000}],
        [{body_format, binary}]
    ),
    ?assert(
        ForeignPutStatus =:= 200 orelse ForeignPutStatus =:= 201 orelse ForeignPutStatus =:= 204
    ),
    {ok, #{size := ForeignSize}} = elib_oss:head_object(Bucket, Foreign),
    ?assertEqual(byte_size(Bytes), ForeignSize),
    {Bucket, Foreign}.

check_foreign(S, C, Auth, Key, Bytes, Before) ->
    Body = #{<<"object_key">> => Key},
    {Bucket, Foreign} = foreign_object(C, Bytes),
    ForeignHeaders = foreign_system_headers(C),
    %% V3-14 同体不可见：他域 key 对本主体一律 resource_not_found
    %% （不泄露存在性/归属；旧实现的 invalid_request 属信息泄露面）。
    error_json(
        post(
            S,
            <<"/api/internal/v1/files/confirm">>,
            #{<<"object_key">> => Foreign},
            Auth,
            <<"real-file-foreign">>
        ),
        <<"resource_not_found">>
    ),
    ?assertEqual(0, attachment_count(C, Foreign)),
    ?assertEqual(1, pending_count(C, Foreign)),
    ?assertEqual(
        Before,
        count(
            C,
            <<"SELECT count(*)::int AS n FROM enterprise_audit_event WHERE action='file.confirmed'">>,
            []
        )
    ),
    ok = elib_oss:delete_object(Bucket, Foreign),
    error_json(
        post(
            S,
            <<"/api/internal/v1/files/confirm">>,
            Body,
            ForeignHeaders,
            <<"real-file-scope">>
        ),
        <<"resource_not_found">>
    ),
    ?assertEqual(0, attachment_count(C, Key)),
    io:format("INTERNAL_FILE_FOREIGN_KEY_SCOPE_DENIED=PASS~n").

confirm(S, C, Auth, Body, Key, Bytes) ->
    Confirmed = ok_json(
        post(S, <<"/api/internal/v1/files/confirm">>, Body, Auth, <<"real-file-confirm">>)
    ),
    ?assertEqual(byte_size(Bytes), maps:get(<<"size">>, Confirmed)),
    ?assertEqual(<<"text/plain">>, maps:get(<<"mime_type">>, Confirmed)),
    ?assertEqual(Key, maps:get(<<"object_key">>, Confirmed)),
    ?assertEqual(0, pending_count(C, Key)),
    ?assertEqual(1, attachment_count(C, Key)),
    Confirmed.

check_row(C, SysId, Key, Confirmed, Bytes) ->
    Row = intbe02_http_support:one(
        C,
        <<"SELECT id,size,mime_type,scope,scope_ref,info,cipher IS NULL AS clear FROM attachment WHERE path=$1">>,
        [Key]
    ),
    ?assertEqual(maps:get(<<"file_id">>, Confirmed), maps:get(<<"id">>, Row)),
    ?assertEqual(byte_size(Bytes), maps:get(<<"size">>, Row)),
    ?assertEqual(<<"enterprise">>, maps:get(<<"scope">>, Row)),
    %% R05b：系统槽位行 scope_ref=org:<org>/sys:<sys>，origin 元数据无
    %% origin_application_id（不伪造 null App 归属）。
    ?assertEqual(
        enterprise_asset_repo:scope_ref(integration_system, 995101, SysId),
        maps:get(<<"scope_ref">>, Row)
    ),
    ?assertEqual(true, maps:get(<<"clear">>, Row)),
    Info =
        case maps:get(<<"info">>, Row) of
            V when is_map(V) -> V;
            V -> jsone:decode(V)
        end,
    ?assertEqual(<<"enterprise_integration_system">>, maps:get(<<"origin_kind">>, Info)),
    ?assertEqual(SysId, maps:get(<<"origin_integration_system_id">>, Info)),
    ?assertNot(maps:is_key(<<"origin_application_id">>, Info)),
    io:format("INTERNAL_FILE_CONFIRMED_ACTUAL_SIZE_OWNERSHIP=PASS~n").

replay(S, C, Auth, Body, Key, Confirmed, Before) ->
    Replay = ok_json(
        post(S, <<"/api/internal/v1/files/confirm">>, Body, Auth, <<"real-file-confirm">>)
    ),
    ?assertEqual(Confirmed, Replay),
    ?assertEqual(1, attachment_count(C, Key)),
    ?assertEqual(
        Before + 1,
        count(
            C,
            <<"SELECT count(*)::int AS n FROM enterprise_audit_event WHERE action='file.confirmed'">>,
            []
        )
    ),
    io:format("INTERNAL_FILE_IDEMPOTENT_REPLAY_SINGLE_ROW_AUDIT=PASS~n"),
    ok = elib_oss:delete_object(elib_oss:get_bucket(<<"enterprise">>), Key).

post(S, Path, Body, Auth, Idem) ->
    intbe02_http_support:http(
        maps:get(port, S),
        <<"POST">>,
        Path,
        Body,
        maps:merge(Auth, intbe02_http_support:idem(Idem))
    ).
ok_json(Resp) ->
    ?assertEqual(200, maps:get(status, Resp)),
    jsone:decode(maps:get(body, Resp)).
error_json(Resp, Code) ->
    ?assertEqual(enterprise_internal_error:http_status(Code), maps:get(status, Resp)),
    #{<<"error">> := #{<<"code">> := Actual}} = jsone:decode(maps:get(body, Resp)),
    ?assertEqual(Code, Actual).
attachment_count(C, Key) ->
    count(C, <<"SELECT count(*)::int AS n FROM attachment WHERE path=$1">>, [Key]).
%% V5 会话语义：confirm 后 session 行保留为 confirmed 态（恢复/重放
%% 合同）；「销账」= registered 态清零。
pending_count(C, Key) ->
    count(
        C,
        <<
            "SELECT count(*)::int AS n FROM attach_pending WHERE object_key=$1"
            " AND session_state='registered'"
        >>,
        [Key]
    ).
count(C, Sql, Params) -> maps:get(<<"n">>, intbe02_http_support:one(C, Sql, Params)).
env(Name) -> list_to_binary(os:getenv(Name)).

missing_garage_env() ->
    missing_garage_env(["IMBOY_TEST_ENDPOINT", "IMBOY_TEST_ACCESS", "IMBOY_TEST_SECRET"]).

missing_garage_env([]) ->
    none;
missing_garage_env([Name | Rest]) ->
    case present_env(Name) of
        true -> missing_garage_env(Rest);
        false -> Name
    end.

present_env(Name) ->
    case os:getenv(Name) of
        false -> false;
        "" -> false;
        _ -> true
    end.
