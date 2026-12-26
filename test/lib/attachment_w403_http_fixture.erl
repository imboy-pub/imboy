%%% Real W4-03 application HTTP behind TLS termination. The advertised HTTPS
%%% origin is reserved; only its unchanged path/query is forwarded to our owned
%%% loopback listener. This does not test TLS transport or bypass certificates.
%%% All credentials, authorization facts, handlers, PG and storage are real.
-module(attachment_w403_http_fixture).
-behaviour(cowboy_middleware).
-compile({no_auto_import, [put/2]}).
-export([
    setup/0,
    cleanup/1,
    execute/2,
    register/4,
    put/2,
    confirm/1,
    read/1,
    roundtrip/3,
    evidence/1,
    bind_request/4,
    overlap/3,
    inflight_overlap/3,
    request/6,
    success/1,
    max_bytes/1,
    user_headers/3,
    %% W6-01 C 组拆分（attachment_w403_http_fixture_w601）所需的内部入口：
    %% 只增导出，上方导出与实现保持 W4-03 验收原样。
    payload/1,
    seat_path/2,
    widget_path/2
]).
-ifdef(TEST).
-export([register_observed/2, cancel_observation/1]).
-endif.
-include_lib("eunit/include/eunit.hrl").
-define(LISTENER, attachment_w403_http).
-define(TABLE, attachment_w403_http_evidence).
-define(ORIGIN, <<"https://w403.invalid">>).

setup() ->
    %% The common owner verifies a reused pool; evidence/listener remain ours.
    undefined = ets:whereis(?TABLE),
    try
        S0 = attachment_w403_owned_fixture:setup(),
        erlang:put(w403_setup_resources, S0),
        true = ets:new(?TABLE, [named_table, public, ordered_set]) =:= ?TABLE,
        S = S0#{evidence_table_owned => ets:whereis(?TABLE)},
        erlang:put(w403_setup_resources, S),
        setup_throttle(),
        own_resource(previous_gateway_tmp, os:getenv("IMBOY_V5_GATEWAY_TMP")),
        %% V3-20：gateway_protocol 不再建 run-owned 根，gateway-tmp 改为系统
        %% 临时目录下的 run 专属子目录（cleanup 删除）。
        Tmp = filename:join(
            system_tmp(),
            "w403-gateway-tmp-" ++
                binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(8), lowercase))
        ),
        ok = file:make_dir(Tmp),
        ok = file:change_mode(Tmp, 8#700),
        own_resource(gateway_tmp_dir, Tmp),
        true = os:putenv("IMBOY_V5_GATEWAY_TMP", Tmp),
        application:set_env(imboy, api_auth_switch, <<"on">>),
        application:set_env(imboy, base_url, ?ORIGIN),
        application:set_env(
            imboy,
            enterprise_internal_rate_limits,
            #{internal_read => 10000, internal_write => 10000, internal_sso => 10000}
        ),
        application:unset_env(imboy, eb_asset_object_store),
        _ = cs_pg_test_fixture:install_keyring(),
        S1 = seed(erlang:get(w403_setup_resources)),
        erlang:put(w403_setup_resources, S1),
        Dispatch = cowboy_router:compile(imboy_router:get_routes()),
        {ok, Listener} = cowboy:start_clear(
            ?LISTENER,
            [{ip, {127, 0, 0, 1}}, {port, 0}],
            #{
                env => #{dispatch => Dispatch},
                middlewares => [cowboy_router, ?MODULE, auth_middleware, cowboy_handler]
            }
        ),
        erlang:put(w403_setup_resources, S1#{listener_owned => Listener}),
        S1#{
            listener_owned => Listener,
            http_base =>
                <<"http://127.0.0.1:", (integer_to_binary(ranch:get_port(?LISTENER)))/binary>>
        }
    catch
        Class:Reason:Stack ->
            cleanup(
                (case erase(w403_setup_resources) of
                    M when is_map(M) -> M;
                    _ -> #{}
                end)
            ),
            erlang:raise(Class, Reason, Stack)
    end.

cleanup(S) ->
    try
        case maps:get(listener_owned, S, undefined) of
            Listener when is_pid(Listener) ->
                best_effort(fun() ->
                    case ranch:info(?LISTENER) of
                        #{pid := Listener} -> cowboy:stop_listener(?LISTENER);
                        _ -> ok
                    end
                end);
            _ ->
                ok
        end,
        %% Objects are unique to this run. Keep PG rows for failed-run diagnostics;
        %% the manifest database lifecycle belongs to the outer owned-DB runner.
        case {maps:get(evidence_table_owned, S, undefined), ets:whereis(?TABLE)} of
            {Table, Table} when Table =/= undefined ->
                [
                    best_effort(fun() -> attachment_storage:delete_snapshot(I) end)
                 || {{object, _}, I} <- ets:tab2list(Table)
                ],
                ets:delete(Table);
            _ ->
                ok
        end
    after
        try
            cleanup_throttle(S)
        after
            case maps:find(previous_gateway_tmp, S) of
                {ok, false} -> os:unsetenv("IMBOY_V5_GATEWAY_TMP");
                {ok, Previous} -> os:putenv("IMBOY_V5_GATEWAY_TMP", Previous);
                error -> ok
            end,
            case maps:get(gateway_tmp_dir, S, undefined) of
                Dir when is_list(Dir) ->
                    _ = file:del_dir_r(Dir),
                    ok;
                _ ->
                    ok
            end,
            attachment_w403_owned_fixture:cleanup(S),
            erase(w403_setup_resources)
        end
    end,
    ok.

own_resource(Key, Value) ->
    erlang:put(w403_setup_resources, (erlang:get(w403_setup_resources))#{Key => Value}),
    ok.

%% Use the explicit control plane and restore policy without resetting usage.
%% Fixture identities are unique; no second worker or persistent setup marker.
setup_throttle() ->
    throttle_ets = application:get_env(throttle, driver, throttle_ets),
    {ok, Started} = application:ensure_all_started(throttle),
    own_resource(throttle_owned_apps, lists:reverse(Started)),
    Buckets = enterprise_internal_rate:buckets(),
    Previous = [{B, throttle:configuration(B)} || B <- Buckets],
    own_resource(throttle_configurations, Previous),
    lists:foreach(
        fun
            ({B, rate_not_set}) -> ok = throttle:setup(B, 10000, per_minute);
            ({B, {ok, _, _, _}}) -> ok = throttle:configure(B, 10000, per_minute)
        end,
        Previous
    ).

cleanup_throttle(S) ->
    try
        lists:foreach(
            fun
                ({B, {ok, Limit, Interval, _}}) ->
                    best_effort(fun() -> throttle:configure(B, Limit, Interval) end);
                ({B, rate_not_set}) ->
                    best_effort(fun() ->
                        _ = supervisor:terminate_child(throttle_sup, {throttle, B}),
                        _ = supervisor:delete_child(throttle_sup, {throttle, B}),
                        ets:delete(throttle_state_table, B),
                        ets:match_delete(throttle_counter_table, {{B, '_', '_'}, '_'})
                    end)
            end,
            maps:get(throttle_configurations, S, [])
        )
    after
        [
            best_effort(fun() -> application:stop(App) end)
         || App <- maps:get(throttle_owned_apps, S, [])
        ]
    end.

best_effort(Fun) ->
    try
        Fun()
    catch
        _:_ -> ok
    end.

seed(S) ->
    Scope = cs_pg_test_fixture:new_scope(),
    Org = maps:get(org_id, Scope),
    Ws = maps:get(workspace_id, Scope),
    Actor = maps:get(actor_user_id, Scope),
    Identity = maps:get(service_identity_id, Scope),
    ok = cs_pg_test_fixture:exec(
        <<"UPDATE organization_business_identity_assignment SET business_identity_id=$3,function_key='customer_service' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Actor, Identity]
    ),
    Installation = cs_pg_test_fixture:id(),
    Visitor = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, _} = cs_pg_widget:insert_widget_installation(Org, #{
        id => Installation,
        public_widget_id => integer_to_binary(Installation),
        display_name => <<"w403">>,
        allowed_origins => [],
        branding => #{},
        consent_version => <<"w403-v1">>
    }),
    VisitId = cs_pg_test_fixture:id(),
    {ok, _} = cs_pg_widget:insert_widget_bootstrap_token(Org, #{
        id => VisitId,
        contact_id => maps:get(contact_id, Scope),
        token_digest => cs_widget_support:token_digest(#{}, Visitor),
        expires_at => os:system_time(second) + 3600,
        widget_installation_id => Installation
    }),
    {ok, Session} = cs_session_app:open_session(Org, #{
        workspace_id => Ws,
        contact_id => maps:get(contact_id, Scope),
        conversation_id => maps:get(conversation_id, Scope),
        visit_token_id => VisitId,
        at => os:system_time(second)
    }),
    SessionId = maps:get(id, Session),
    {ok, _} = cs_session_app:claim(Org, #{
        workspace_id => Ws,
        session_id => SessionId,
        expected_version => 1,
        business_identity_id => Identity,
        actor_user_id => Actor,
        at => os:system_time(second)
    }),
    Did = <<"w403-device-", (maps:get(run, S))/binary>>,
    own_resource(owned_cache_keys, [{user_device_active, Actor, Did}]),
    %% seat 令牌走 verify_bound_token→native_status：native 面设备行
    %% `device_type IS DISTINCT FROM 'web'`（web 会话不进设备绑定校验域），
    %% seat 凭证设备登录必须用非 web 平台；返回形态按 -spec 双形态解包。
    case qr_login_logic:log_device_login(Actor, Did, <<"w403">>, <<"android">>) of
        ok -> ok;
        {ok, _DeviceRowId} -> ok
    end,
    SeatToken = token_ds:encrypt_seat_token(Actor, Did),
    application:set_env(imboy, postgre_aes_key, crypto:strong_rand_bytes(32)),
    %% R04/R05b：internal 面凭证=ibs_ 系统域（enterprise_internal_signature
    %% 只分派 integration_system 槽位）。系统 + org 绑定 + 活跃 access key
    %% （prefix ibs_<id>，secret 用当前 postgre_aes_key 派生密钥 aes-gcm 落库）
    %% —— 与 enterprise_asset_garage_pg_checks:foreign_system_headers 同形。
    {ok, InternalCred} = elib_pg:with_tx(fun(C) ->
        SysId = 995901,
        KeyId = 995902,
        KeyPrefix = <<"ibs_995902">>,
        KeySecret = <<"intapi_w403_secret_0123456789abcdefghij">>,
        ExtOrg = <<"w403-int-ext-org">>,
        {ok, [_]} = elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_integration_system (id,name,display_name,status)"
                " VALUES ($1,'w403-int-sys','w403-int-sys','active')"
                " ON CONFLICT (name) DO UPDATE SET status = 'active' RETURNING id"
            >>,
            [SysId]
        ),
        {ok, _} = elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_integration_org_binding (system_id,"
                " external_organization_id, organization_id, enabled)"
                " VALUES ($1,$2,$3,true) ON CONFLICT DO NOTHING"
            >>,
            [SysId, ExtOrg, Org]
        ),
        {ok, PageKey} = application:get_env(imboy, postgre_aes_key),
        {ok, SecretEnc} = elib_cipher:aes_gcm_encrypt(KeySecret, crypto:hash(sha256, PageKey)),
        {ok, _} = elib_pg:query(
            C,
            <<
                "INSERT INTO enterprise_integration_access_key"
                " (id, integration_system_id, credential_prefix, status, signing_secret_enc)"
                " VALUES ($1,$2,$3,'active',$4)"
                " ON CONFLICT (id) DO UPDATE SET signing_secret_enc = EXCLUDED.signing_secret_enc, status = 'active'"
            >>,
            [KeyId, SysId, KeyPrefix, SecretEnc]
        ),
        {ok, <<KeyPrefix/binary, ".", KeySecret/binary>>}
    end),
    Credential = InternalCred,
    SignKey = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    Vsn = binary:part(maps:get(run, S), 0, 12),
    ConfigKey = <<"pub.imboy.w403_android_", Vsn/binary>>,
    CacheKeys = [
        {config5, ConfigKey},
        {config5, ConfigKey, uncached_v1},
        {user_device_active, Actor, Did}
    ],
    own_resource(owned_cache_keys, CacheKeys),
    {ok, [_]} = elib_pg:query(
        <<"INSERT INTO config(tab,key,value,title) VALUES('sys',$1,'aes_cbc_' || encode(encrypt(encode($2::bytea,'base64')::bytea,$3,'aes-cbc/pad:pkcs'),'base64'),'w403') RETURNING key">>,
        [ConfigKey, jsone:encode(SignKey), config_ds:env(postgre_aes_key)]
    ),
    Plain = <<Did/binary, "|", Vsn/binary, "|android|pub.imboy.w403">>,
    SignHeaders = #{
        <<"did">> => Did,
        <<"vsn">> => Vsn,
        <<"cos">> => <<"android">>,
        <<"pkg">> => <<"pub.imboy.w403">>,
        <<"sk">> => Vsn,
        <<"method">> => <<"sha256">>,
        <<"sign">> => elib_hasher:hmac_sha256(Plain, SignKey)
    },
    S#{
        scope => Scope,
        session_id => SessionId,
        installation_id => Installation,
        owned_cache_keys => CacheKeys,
        ordinary_headers => SignHeaders#{
            <<"authorization">> => bearer(token_ds:encrypt_token(maps:get(uid, S)))
        },
        seat_headers => #{<<"authorization">> => bearer(SeatToken)},
        internal_headers => #{
            signed_credential => Credential,
            <<"x-imboy-organization">> => <<"w403-int-ext-org">>
        },
        widget_headers => #{<<"x-cs-visit-token">> => Visitor}
    }.

register(S0, Surface, Driver, Bytes) ->
    Leaf = maps:get(leaf, S0, elib_uuid:gen_v7()),
    S = S0#{leaf => Leaf},
    %% V3-20：disk 驱动退役，disk 注册场景随驱动删除，仅保留 garage 注册面。
    Ns =
        case Driver of
            garage -> <<"w403-garage">>
        end,
    Registry = attachment_storage:registry(),
    application:set_env(
        imboy,
        attachment_storage_registry,
        Registry#{upload_namespaces => #{<<"private">> => Ns, <<"enterprise">> => Ns}}
    ),
    Cid = maps:get(registration_cid, S, elib_uuid:gen_v7()),
    {Method, Path, Body, Headers} = registration_request(S, Surface, Bytes, Cid),
    %% Every leaf proves the named entrypoint denies a missing principal.
    Denied = request(
        S,
        Method,
        Path,
        Body,
        maps:without(
            [signed_credential, <<"authorization">>, <<"x-cs-visit-token">>], Headers
        ),
        <<"application/json">>
    ),
    ?assertNot(success(Denied)),
    Registered = request(S, Method, Path, Body, Headers, <<"application/json">>),
    ?assert(success(Registered)),
    Data = payload(Registered),
    {Key, I, Upload, ConfirmBody, Direct} =
        case Surface of
            Ordinary when Ordinary =:= ordinary; Ordinary =:= enterprise_internal ->
                K = maps:get(<<"object_key">>, Data),
                {ok, Location} = attachment_storage:session_location(K),
                CB =
                    case Surface of
                        ordinary -> #{object_key => K, scope => <<"private">>};
                        enterprise_internal -> #{object_key => K}
                    end,
                PutUrl = maps:get(<<"put_url">>, Data),
                %% V3-14 S3-only 合同：INT-07 的 put_url 是真 Garage 签名
                %% URL（host = 车道 endpoint，不依赖 base_url）——非
                %% w403.invalid/相对路径形态时为直传 URL，put 分流直连。
                Direct =
                    case PutUrl of
                        <<"https://w403.invalid/", _/binary>> -> false;
                        <<"/", _/binary>> -> false;
                        _ -> true
                    end,
                {K, Location, PutUrl, CB, Direct};
            _ ->
                Id = int(maps:get(<<"asset_id">>, Data)),
                Scope = maps:get(scope, S),
                {ok, Row} = eb_pg_asset_meta:fetch_asset(
                    maps:get(org_id, Scope),
                    maps:get(workspace_id, Scope),
                    Id
                ),
                K = maps:get(object_key, Row),
                Frozen = maps:from_list([
                    {atom_to_binary(F), maps:get(F, Row)}
                 || F <-
                        [
                            storage_driver,
                            storage_namespace,
                            storage_container,
                            storage_locator_sha256
                        ]
                ]),
                {ok, Location} = attachment_storage:frozen_location(K, Frozen),
                Base = #{upload_ref => maps:get(<<"upload_ref">>, Data)},
                CB =
                    case Surface of
                        enterprise_seat -> Base#{workspace_id => maps:get(workspace_id, Scope)};
                        cs_widget -> Base#{installation_id => maps:get(installation_id, S)}
                    end,
                Direct = false,
                {K, Location, maps:get(<<"url">>, maps:get(<<"upload">>, Data)),
                    CB#{
                        asset_id => Id
                    },
                    Direct}
        end,
    ?assertEqual(Driver, maps:get(driver, I)),
    true = ets:insert(?TABLE, {{object, Key}, I}),
    ok = bind_request(S, Registered, Key, presign),
    #{
        fixture => S,
        leaf => Leaf,
        surface => Surface,
        driver => Driver,
        key => Key,
        location => I,
        upload_url => Upload,
        direct_put => Direct,
        headers => Headers,
        confirm_body => ConfirmBody,
        registration => Data,
        registration_request_id => maps:get(request_id, Registered),
        client_upload_id => Cid
    }.

%% A second principal must pass the same real client-signature gate, otherwise
%% an authorization probe merely measures a missing-signature rejection.
%% 第二主体也须通过真实客户端签名门，避免越权探针只测到缺签名拒绝。
user_headers(S, Uid, Did) ->
    H = maps:get(ordinary_headers, S),
    Vsn = maps:get(<<"vsn">>, H),
    Cos = maps:get(<<"cos">>, H),
    Pkg = maps:get(<<"pkg">>, H),
    Key = app_version_ds:sign_key(Cos, maps:get(<<"sk">>, H), Pkg),
    Plain = <<Did/binary, "|", Vsn/binary, "|", Cos/binary, "|", Pkg/binary>>,
    H#{
        <<"did">> => Did,
        <<"sign">> => elib_hasher:hmac_sha256(Plain, Key),
        <<"authorization">> => <<"Bearer ", (token_ds:encrypt_token(Uid))/binary>>
    }.

registration_request(S, ordinary, _Bytes, Cid) ->
    Q = uri_string:compose_query([
        {<<"filename">>, <<"w403.txt">>},
        {<<"mime_type">>, <<"text/plain">>},
        {<<"client_upload_id">>, Cid}
    ]),
    {get, <<"/api/v1/attachment/presign?", Q/binary>>, <<>>, maps:get(ordinary_headers, S)};
registration_request(S, enterprise_internal, Bytes, Cid) ->
    {post, <<"/api/internal/v1/files/presign">>,
        #{
            file_name => <<"w403.txt">>,
            mime_type => <<"text/plain">>,
            size_bytes => byte_size(Bytes),
            client_upload_id => Cid
        },
        maps:get(internal_headers, S)};
registration_request(S, Surface, Bytes, Cid) ->
    Base = #{
        mime => <<"text/plain">>,
        size_bytes => byte_size(Bytes),
        object_hash => eb_asset_content:sha256_hex(Bytes),
        file_name => <<"w403.txt">>,
        client_upload_id => Cid
    },
    Scope = maps:get(scope, S),
    case Surface of
        enterprise_seat ->
            {post, seat_path(S, <<"presign">>),
                Base#{
                    workspace_id => maps:get(workspace_id, Scope),
                    conversation_id => maps:get(conversation_id, Scope)
                },
                maps:get(seat_headers, S)};
        cs_widget ->
            {post, widget_path(S, <<"presign">>),
                Base#{installation_id => maps:get(installation_id, S)}, maps:get(widget_headers, S)}
    end.

put(#{fixture := S, surface := Surface, upload_url := Url} = Session, Bytes) ->
    case maps:get(direct_put, Session, false) of
        true ->
            %% V3-14 S3-only 直传：INT-07 put_url 是真 Garage 签名 URL——
            %% 字节直连车道 endpoint（不load本地 listener 观察面），观察
            %% 记录手工落表（bind_request 契约：先有 {request,leaf,Id}）。
            Response = direct_put_request(S, Url, Bytes),
            ok = bind_request(S, Response, maps:get(key, Session), put),
            Response;
        false ->
            Headers =
                case Surface of
                    enterprise_seat -> maps:get(headers, Session);
                    _ -> #{}
                end,
            Response = request(S, put, Url, Bytes, Headers, <<"text/plain">>),
            ok = bind_request(S, Response, maps:get(key, Session), put),
            Response
    end.

%% S3 直传签名 URL 的 PUT：不经本地 Cowboy（无 execute/2 trace），按
%% 观察记录契约手工落一条最小证据（不含 object_key/action——bind_request
%% 只查这两个键缺席）。返回形状与 request/6 一致。
direct_put_request(S, Url, Bytes) ->
    Id = <<"w403-", (elib_uuid:gen_v7())/binary>>,
    Started = erlang:monotonic_time(millisecond),
    Req = {binary_to_list(Url), [{"content-type", "text/plain"}], "text/plain", Bytes},
    {ok, {{_, Status, _}, _RH, RespBody}} = isolated_request(put, Req),
    true = ets:insert(
        ?TABLE,
        {{request, maps:get(leaf, S), Id}, #{
            request_id => Id,
            route => <<"<garage-direct-put>">>,
            method => <<"PUT">>,
            handler => <<"garage_s3">>,
            server_process => <<"<garage>">>,
            connection_id => <<"<direct>">>,
            observed_at_us => erlang:monotonic_time(microsecond),
            status => Status,
            elapsed_ms => erlang:monotonic_time(millisecond) - Started,
            diagnostic_untrusted_locations => []
        }}
    ),
    #{status => Status, body => RespBody, request_id => Id}.

confirm(#{fixture := S, surface := Surface, confirm_body := Body, headers := Headers}) ->
    Path =
        case Surface of
            ordinary -> <<"/api/v1/attachment/confirm">>;
            enterprise_internal -> <<"/api/internal/v1/files/confirm">>;
            enterprise_seat -> seat_path(S, <<"confirm">>);
            cs_widget -> widget_path(S, <<"confirm">>)
        end,
    request(S, post, Path, Body, Headers, <<"application/json">>).

read(#{location := I, driver := Driver}) ->
    Mod = attachment_storage:driver_module(atom_to_binary(Driver)),
    Mod:read_snapshot(I).

roundtrip(S, Surface, Driver) ->
    Bytes = <<"w403 authenticated immutable content">>,
    Session = register(S, Surface, Driver, Bytes),
    ?assertEqual({error, not_found}, read(Session)),
    ?assert(success(put(Session, Bytes))),
    ?assertEqual({ok, Bytes}, read(Session)),
    ?assert(success(confirm(Session))),
    ?assertNot(success(put(Session, <<"different bytes">>))),
    ?assertEqual({ok, Bytes}, read(Session)),
    Session.

%% Observed after Cowboy routing, before real authentication. Never record query
%% strings, capability tokens, headers, response bodies or storage credentials.
execute(Req, Env) ->
    case cowboy_req:header(<<"x-w403-request-id">>, Req) of
        <<"w403-", _/binary>> = Id ->
            %% Trace only this routed request process. The returned location
            %% comes from production storage resolution, not client labels.
            {ok, Tracer} = attachment_w403_server_trace:start(self()),
            register_observed(Id, #{
                request_id => Id,
                route => cowboy_req:path(Req),
                method => cowboy_req:method(Req),
                handler => atom_to_binary(maps:get(handler, Env)),
                server_process => list_to_binary(pid_to_list(self())),
                connection_id => list_to_binary(pid_to_list(maps:get(pid, Req))),
                observed_at_us => erlang:monotonic_time(microsecond),
                trace_process => Tracer
            });
        _ ->
            ok
    end,
    {ok, Req, Env}.

request(S, Method, Target, Body0, Headers0, Mime) ->
    Path = local_target(Target),
    Id = <<"w403-", (elib_uuid:gen_v7())/binary>>,
    BaseHeaders = Headers0#{
        <<"x-w403-request-id">> => Id,
        <<"idempotency-key">> => Id,
        <<"connection">> => <<"close">>
    },
    Url = binary_to_list(<<(maps:get(http_base, S))/binary, Path/binary>>),
    Body =
        case Body0 of
            M when is_map(M) -> jsone:encode(M);
            B -> B
        end,
    Headers =
        case maps:find(signed_credential, BaseHeaders) of
            {ok, Credential} ->
                intbe02_http_support:signed_headers(
                    Credential,
                    string:uppercase(atom_to_binary(Method)),
                    Path,
                    Body,
                    (maps:remove(signed_credential, BaseHeaders))#{<<"content-type">> => Mime},
                    sha256
                );
            error ->
                BaseHeaders
        end,
    H = [{binary_to_list(K), binary_to_list(V)} || {K, V} <- maps:to_list(Headers)],
    Req =
        case Method of
            get -> {Url, H};
            head -> {Url, H};
            _ -> {Url, H, binary_to_list(Mime), Body}
        end,
    Started = erlang:monotonic_time(millisecond),
    try
        {ok, {{_, Status, _}, _ResponseHeaders, ResponseBody}} = isolated_request(Method, Req),
        [{{observed, Id}, Observed}] = ets:lookup(?TABLE, {observed, Id}),
        {ok, Locations} = attachment_w403_server_trace:collect(maps:get(trace_process, Observed)),
        true = ets:insert(
            ?TABLE,
            {{request, maps:get(leaf, S), Id}, (maps:remove(trace_process, Observed))#{
                status => Status,
                elapsed_ms => erlang:monotonic_time(millisecond) - Started,
                diagnostic_untrusted_locations => Locations
            }}
        ),
        #{status => Status, body => ResponseBody, request_id => Id}
    after
        cancel_observation(Id)
    end.

%% The cancellation marker closes the race where the client fails before
%% Cowboy publishes its tracer. It remains until the run-owned table dies.
register_observed(Id, Observed) ->
    true = ets:insert(?TABLE, {{observed, Id}, Observed}),
    case ets:member(?TABLE, {cancelled, Id}) of
        true -> discard_observation(Id);
        false -> ok
    end.

cancel_observation(Id) ->
    true = ets:insert(?TABLE, {{cancelled, Id}, true}),
    discard_observation(Id).

discard_observation(Id) ->
    case ets:take(?TABLE, {observed, Id}) of
        [{{observed, Id}, #{trace_process := Tracer}}] ->
            attachment_w403_server_trace:stop(Tracer);
        [] ->
            ok
    end.

%% OTP's default keep-alive profile queues concurrent requests on one socket.
%% Each application request therefore owns a standalone profile and connection.
%% Four literal slots bound OTP's profile-table atoms; no generated atom per leaf.
isolated_request(Method, Req) ->
    Slot = claim_profile([w403_http_1, w403_http_2, w403_http_3, w403_http_4]),
    try
        {ok, Pid} = inets:start(httpc, [{profile, Slot}], stand_alone),
        try
            httpc:request(
                Method,
                Req,
                [{timeout, 120000}, {autoredirect, false}],
                [{body_format, binary}],
                Pid
            )
        after
            unlink(Pid),
            gen_server:stop(Pid, shutdown, 5000)
        end
    after
        ets:delete(?TABLE, {http_profile, Slot})
    end.

claim_profile([]) ->
    erlang:error(w403_http_concurrency_exceeded);
claim_profile([Slot | Rest]) ->
    case ets:insert_new(?TABLE, {{http_profile, Slot}, self()}) of
        true -> Slot;
        false -> claim_profile(Rest)
    end.

%% Called before releasing the paused request. Both identities are observed at
%% actual Cowboy dispatch, and the competing response has already completed.
overlap(Leaf, Paused, #{request_id := CompetingId}) ->
    ?assert(is_process_alive(Paused)),
    %% 已完成竞争请求的 {observed, Id} 短记录在 request() 返回时即被
    %% cancel_observation 取走；其常驻镜像存于 {request, Leaf, Id}（同一份
    %% server_process / connection_id / observed_at_us，仅去 trace_process、
    %% 附 status 等）。Second 从常驻镜像读取；First 为在途 Paused，其
    %% observed 记录仍在，照旧直读。
    PausedId = list_to_binary(pid_to_list(Paused)),
    [First] = [
        R
     || {{observed, _}, #{server_process := P} = R} <- ets:tab2list(?TABLE),
        P =:= PausedId
    ],
    [{{request, Leaf, CompetingId}, Second}] = ets:lookup(
        ?TABLE, {request, Leaf, CompetingId}
    ),
    ?assertNotEqual(maps:get(connection_id, First), maps:get(connection_id, Second)),
    ?assert(maps:get(observed_at_us, Second) >= maps:get(observed_at_us, First)),
    ?assert(is_process_alive(Paused)),
    io:format(user, "W403_HTTP_OVERLAP ~s~n", [
        jsone:encode(#{
            leaf => Leaf,
            paused_request => First,
            completed_competing_request => Second
        })
    ]),
    ok.

%% The caller observes Competing at the real receipt-admission boundary, after
%% gateway capability verification and body sealing. Admission may wait for the
%% paused confirm transaction, so its response cannot be required before release.
inflight_overlap(Leaf, Paused, Competing) ->
    ?assert(is_process_alive(Paused)),
    ?assert(is_process_alive(Competing)),
    ?assertNotEqual(Paused, Competing),
    Observed = ets:tab2list(?TABLE),
    ForPid = fun(Pid) ->
        PidBin = list_to_binary(pid_to_list(Pid)),
        [R] = [
            R0
         || {{observed, _}, #{server_process := P} = R0} <- Observed,
            P =:= PidBin
        ],
        R
    end,
    First = ForPid(Paused),
    Second = ForPid(Competing),
    ?assertNotEqual(maps:get(connection_id, First), maps:get(connection_id, Second)),
    ?assert(maps:get(observed_at_us, Second) >= maps:get(observed_at_us, First)),
    ?assert(is_process_alive(Paused)),
    ?assert(is_process_alive(Competing)),
    io:format(user, "W403_HTTP_OVERLAP ~s~n", [
        jsone:encode(#{
            leaf => Leaf,
            paused_request => First,
            inflight_competing_request => Second,
            observed_boundary => <<"attach_pending_repo:register_content_pin/2">>
        })
    ]),
    maps:get(request_id, Second).

local_target(<<"/", _/binary>> = Path) -> Path;
local_target(<<"https://w403.invalid/", Rest/binary>>) -> <<"/", Rest/binary>>;
local_target(_) -> erlang:error(unexpected_upload_origin).

success(#{status := Status, body := Body}) when Status >= 200, Status < 300 ->
    Decoded =
        try
            jsone:decode(Body)
        catch
            _:_ -> undefined
        end,
    case Decoded of
        #{<<"code">> := Code} -> Code =:= 0;
        #{<<"error">> := _} -> false;
        _ -> true
    end;
success(_) ->
    false.

payload(#{body := Body}) ->
    case jsone:decode(Body) of
        #{<<"payload">> := P} -> P;
        M -> M
    end.
evidence(Leaf) -> [R || {{request, L, _}, R} <- ets:tab2list(?TABLE), L =:= Leaf].
bind_request(S, #{request_id := Id}, Key, Action) when is_binary(Key) ->
    Entry = {request, maps:get(leaf, S), Id},
    [{Entry, Observed}] = ets:lookup(?TABLE, Entry),
    false = maps:is_key(object_key, Observed),
    false = maps:is_key(action, Observed),
    true = ets:insert(?TABLE, {Entry, Observed#{object_key => Key, action => Action}}),
    ok.
system_tmp() ->
    case os:getenv("IMBOY_TMP_ROOT") of
        Dir when is_list(Dir), Dir =/= "" -> Dir;
        _ ->
            case file:read_link_all("/tmp") of
                {ok, Target} -> filename:absname(Target, "/");
                {error, einval} -> "/tmp"
            end
    end.
max_bytes(ordinary) -> elib_oss:max_file_size();
max_bytes(enterprise_internal) -> elib_oss:max_file_size();
max_bytes(_) -> eb_asset_content:max_size_bytes().
bearer(Token) -> <<"Bearer ", Token/binary>>.
int(I) when is_integer(I) -> I;
int(B) when is_binary(B) -> binary_to_integer(B).
seat_path(S, Action) ->
    Org = maps:get(org_id, maps:get(scope, S)),
    <<"/api/v1/seat/enterprise/organizations/", (integer_to_binary(Org))/binary, "/assets/",
        Action/binary>>.
widget_path(S, Action) ->
    <<"/api/v1/cs/widget/sessions/", (integer_to_binary(maps:get(session_id, S)))/binary,
        "/assets/", Action/binary>>.
