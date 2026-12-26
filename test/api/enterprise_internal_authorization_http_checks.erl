-module(enterprise_internal_authorization_http_checks).
-export([run/0, run/1]).
-include_lib("eunit/include/eunit.hrl").

run() ->
    S = intbe02_http_support:setup_all(),
    try
        run(S)
    after
        intbe02_http_support:teardown_all(S),
        inttest_marker_db:release(S)
    end.

%% R05b（IMBOY_Internal_API_ROOT）：R04 删 App 凭证腿后，认证矩阵迁 ibs_
%% 系统凭证域（sso_support 种子）。事实等价表：
%%   application_disabled（403）→ 系统停用（403 integration_system_disabled，
%%   middleware check_integration_system fail-closed）；
%%   credential_expired（401）→ access key expires_at（401 credential_expired，
%%   实证与 enterprise_oa_expiry_http_checks r7 同码）；
%%   credential revoked（401）→ access key 撤销（401 invalid_credential）。
run(#{conn := C} = S) ->
    Routes = enterprise_internal_routes:routes(),
    %% BE10 GI-31 + INT-51..56 + BE21 INT-57 合入后 INT-64/65 合入后 manifest 共 60 条。
    ?assertEqual(62, length(Routes)),
    Sso = maps:get(sso, S),
    Credential = <<
        (maps:get(key_prefix, Sso))/binary, ".", (maps:get(secret, Sso))/binary
    >>,
    CredId = maps:get(key_id, Sso),
    SysId = maps:get(system_id, Sso),
    matrix(S, Routes, Credential, missing, <<"invalid_credential">>),
    matrix(S, Routes, Credential, bearer, <<"invalid_credential">>),
    matrix(S, Routes, Credential, wrong_signature, <<"invalid_credential">>),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_system SET status='disabled' WHERE id=$1">>, [SysId]
    ),
    matrix(S, Routes, Credential, signed, <<"integration_system_disabled">>),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_system SET status='active' WHERE id=$1">>, [SysId]
    ),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_access_key SET expires_at='2020-01-01' WHERE id=$1">>, [
            CredId
        ]
    ),
    matrix(S, Routes, Credential, signed, <<"credential_expired">>),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_access_key SET expires_at=NULL WHERE id=$1">>, [CredId]
    ),
    ok = enterprise_integration_ops:revoke_key_tx(C, SysId, CredId),
    matrix(S, Routes, Credential, signed, <<"invalid_credential">>),
    %% R05b：演练收尾恢复 key（本套件与后续并发席位腿共用 sso 种子——
    %% 撤销事实不恢复会让同 State 后续腿全 401）。
    ok = intbe02_http_support:sql_exec(
        C,
        <<"UPDATE enterprise_integration_access_key SET status='active', revoked_at=NULL WHERE id=$1">>,
        [CredId]
    ).

matrix(#{port := Port}, Routes, Credential, Kind, Code) ->
    lists:foreach(
        fun(#{method := Method, path := Template}) ->
            Path = re:replace(Template, "\\{[a-z_]+\\}", "1", [global, {return, binary}]),
            Body = <<"{}">>,
            H =
                case Kind of
                    missing ->
                        #{};
                    bearer ->
                        #{<<"authorization">> => <<"Bearer ", Credential/binary>>};
                    signed ->
                        intbe02_http_support:signed_headers(
                            Credential,
                            Method,
                            Path,
                            Body,
                            #{<<"content-type">> => <<"application/json">>},
                            sha256
                        );
                    wrong_signature ->
                        Signed = intbe02_http_support:signed_headers(
                            Credential,
                            Method,
                            Path,
                            Body,
                            #{<<"content-type">> => <<"application/json">>},
                            sha256
                        ),
                        Signed#{
                            <<"x-imboy-signature">> =>
                                <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>
                        }
                end,
            Reply = intbe02_http_support:http(Port, Method, Path, Body, H),
            ?assertEqual(
                enterprise_internal_error:http_status(Code),
                maps:get(status, Reply),
                {Kind, Method, Path}
            ),
            #{<<"error">> := #{<<"code">> := Actual}} = jsone:decode(maps:get(body, Reply)),
            ?assertEqual(Code, Actual, {Kind, Method, Path})
        end,
        Routes
    ).
