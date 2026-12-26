-module(enterprise_workspace_write_http_checks).
-export([run/1]).
-include_lib("eunit/include/eunit.hrl").
-define(BASE, <<"/api/internal/v1/workspaces">>).

run(S) ->
    B37 = #{<<"owner_user_id">> => 995001, <<"name">> => <<"Internal workspace">>},
    R37 = audited_req(S, <<"POST">>, ?BASE, B37, <<"ws-37">>),
    #{<<"workspace_id">> := W, <<"version">> := 1} = ok_json(R37),
    cover(37),
    Path = path(W),
    B38 = #{<<"expected_version">> => 1, <<"name">> => <<"Updated workspace">>},
    R38 = audited_req(S, <<"PATCH">>, Path, B38, <<"ws-38">>),
    #{<<"version">> := 2} = ok_json(R38),
    cover(38),
    negatives(S, Path, B37, B38),
    audit_failure(S, Path, W),
    concurrent(S, Path),
    B39 = #{<<"expected_version">> => 3},
    R39 = audited_req(S, <<"DELETE">>, Path, B39, <<"ws-39">>),
    #{<<"version">> := 4, <<"status">> := <<"archived">>} = ok_json(R39),
    cover(39),
    lists:foreach(
        fun({M, P, B, K, Original}) ->
            Replay = req(S, M, P, B, K),
            ?assertEqual(200, maps:get(status, Replay)),
            ?assertEqual(maps:get(body, Original), maps:get(body, Replay)),
            ?assertEqual(
                <<"true">>, intbe02_http_support:json_header_val(Replay, <<"idempotent-replayed">>)
            )
        end,
        [
            {<<"POST">>, ?BASE, B37, <<"ws-37">>, R37},
            {<<"PATCH">>, Path, B38, <<"ws-38">>, R38},
            {<<"DELETE">>, Path, B39, <<"ws-39">>, R39}
        ]
    ),
    assert_audits(S, W),
    revoked_replay(S, Path, B39).

negatives(S, Path, B37, B38) ->
    lists:foreach(
        fun({M, P, B, K}) ->
            Missing = intbe02_http_support:http(
                maps:get(port, S), M, P, B, intbe02_http_support:idem(K)
            ),
            err(Missing, <<"invalid_credential">>),
            err(req(S, M, P, B, undefined), <<"invalid_request">>),
            err(req(S, M, P, B, binary:copy(<<"x">>, 129)), <<"invalid_request">>),
            err(req(S, M, P, B#{<<"unknown">> => 1}, K), <<"invalid_request">>)
        end,
        [
            {<<"POST">>, ?BASE, B37, <<"negative-post">>},
            {<<"PATCH">>, Path, B38, <<"negative-patch">>},
            {<<"DELETE">>, Path, #{<<"expected_version">> => 2}, <<"negative-delete">>}
        ]
    ),
    err(
        foreign_request(S, <<"POST">>, ?BASE, B37, <<"narrow-create">>),
        <<"organization_boundary_violation">>
    ),
    err(
        foreign_request(S, <<"PATCH">>, Path, B38, <<"narrow-update">>),
        <<"organization_boundary_violation">>
    ),
    err(req(S, <<"PATCH">>, Path, B38, <<"stale-version">>), <<"version_conflict">>),
    err(
        req(S, <<"POST">>, ?BASE, B37#{<<"name">> => <<"different">>}, <<"ws-37">>),
        <<"idempotency_conflict">>
    ),
    err(
        req(S, <<"PATCH">>, Path, B38#{<<"name">> => <<"different">>}, <<"ws-38">>),
        <<"idempotency_conflict">>
    ),
    err(req(S, <<"PATCH">>, path(995211), B38, <<"foreign">>), <<"resource_not_found">>),
    err(
        req(S, <<"POST">>, ?BASE, B37#{<<"owner_user_id">> => 995021}, <<"foreign-owner">>),
        <<"organization_boundary_violation">>
    ).

audit_failure(S, Path, W) ->
    C = maps:get(conn, S),
    ok = intbe02_http_support:sql_exec(
        C,
        <<"ALTER TABLE enterprise_audit_event ADD CONSTRAINT synthetic_workspace_audit_reject CHECK(resource_type <> 'workspace') NOT VALID">>
    ),
    try
        err(
            req(
                S,
                <<"PATCH">>,
                Path,
                #{<<"expected_version">> => 2, <<"name">> => <<"Must roll back">>},
                <<"ws-audit-reject">>
            ),
            <<"internal_error">>
        ),
        #{<<"version">> := 2, <<"name">> := <<"Updated workspace">>} = intbe02_http_support:one(
            C,
            <<"SELECT version,name FROM workspace WHERE id=$1">>,
            [W]
        ),
        #{<<"n">> := 0} = intbe02_http_support:one(
            C,
            <<"SELECT count(*) AS n FROM enterprise_internal_idempotency WHERE idempotency_key='ws-audit-reject'">>
        )
    after
        ok = intbe02_http_support:sql_exec(
            C,
            <<"ALTER TABLE enterprise_audit_event DROP CONSTRAINT synthetic_workspace_audit_reject">>
        )
    end.

concurrent(S, Path) ->
    Parent = self(),
    Pids = [
        spawn(fun() ->
            receive
                go ->
                    Parent !
                        {
                            self(),
                            req(
                                S,
                                <<"PATCH">>,
                                Path,
                                #{<<"expected_version">> => 2, <<"name">> => Name},
                                Name
                            )
                        }
            end
        end)
     || Name <- [<<"race-a">>, <<"race-b">>]
    ],
    [Pid ! go || Pid <- Pids],
    Rs = [
        receive
            {Pid, R} -> R
        after 10000 -> error(workspace_patch_timeout)
        end
     || Pid <- Pids
    ],
    ?assertEqual([200, 409], lists:sort([maps:get(status, R) || R <- Rs])),
    [Conflict] = [R || R <- Rs, maps:get(status, R) =:= 409],
    err(Conflict, <<"version_conflict">>).

assert_audits(S, W) ->
    C = maps:get(conn, S),
    #{<<"n">> := 4} = intbe02_http_support:one(
        C,
        %% BE12 §D.2 值域扩展：R05 家族迁移后本面走 ibs_ 腿，actor_role
        %% 落库为 enterprise_integration_system（audit_source 真源，source
        %% 双键 detail）。
        <<"SELECT count(*) AS n FROM enterprise_audit_event WHERE resource_type='workspace' AND resource_id=$1 AND actor_user_id IS NULL AND actor_role='enterprise_integration_system' AND detail ? 'source_kind' AND detail ? 'correlation_id'">>,
        [W]
    ),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<"SELECT count(*) AS n FROM \"group\" WHERE workspace_id=$1 AND scope='workspace'">>,
        [W]
    ),
    #{<<"n">> := 1} = intbe02_http_support:one(
        C,
        <<"SELECT count(*) AS n FROM channel WHERE workspace_id=$1 AND scope='workspace'">>,
        [W]
    ).

revoked_replay(S, Path, Body) ->
    %% R05 家族迁移：App 停用事实随 R04 腿退役——ibs_ 腿等价授权事实=
    %% 系统停用（auth 中间件先拒 403 integration_system_disabled，
    %% 已落库幂等记录不被动用）。
    C = maps:get(conn, S),
    SysId = maps:get(system_id, maps:get(sso, S)),
    ok = intbe02_http_support:sql_exec(
        C, <<"UPDATE enterprise_integration_system SET status='disabled' WHERE id=$1">>, [SysId]
    ),
    try
        err(req(S, <<"DELETE">>, Path, Body, <<"ws-39">>), <<"integration_system_disabled">>)
    after
        ok = intbe02_http_support:sql_exec(
            C, <<"UPDATE enterprise_integration_system SET status='active' WHERE id=$1">>, [SysId]
        )
    end.

path(W) -> <<?BASE/binary, "/", (integer_to_binary(W))/binary>>.
audited_req(S, M, P, B, K) ->
    enterprise_internal_audit_http_checks:request(S, M, P, B, K).
%% R05 家族迁移（IMBOY_Internal_API_ROOT）：App 凭证腿已随 R04 退役，
%% 本套件 mutation 面原地换 ibs_ 系统腿（sys_headers 单点替代）。
req(S, M, P, B, K) ->
    A = intbe02_sso_support:sys_headers(S),
    H =
        case K of
            undefined -> A;
            _ -> maps:merge(A, intbe02_http_support:idem(K))
        end,
    intbe02_http_support:http(maps:get(port, S), M, P, B, H).
ok_json(R) ->
    ?assertEqual(200, maps:get(status, R), maps:get(body, R)),
    jsone:decode(maps:get(body, R)).
err(R, Code) ->
    ?assertEqual(
        enterprise_internal_error:http_status(Code), maps:get(status, R), maps:get(body, R)
    ),
    ?assertEqual(
        Code, maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(maps:get(body, R))))
    ).
cover(N) -> intbe02_http_support:cover(<<"INT-", (integer_to_binary(N))/binary>>, ok).

foreign_request(S, Method, Path, Body, Key) ->
    %% R05 家族迁移：ibs_ 腿 foreign org=伪造未绑定外部 org id 头
    %% （binding 决议空集 → organization_boundary_violation fail-closed）。
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(S),
        #{
            <<"idempotency-key">> => Key,
            <<"x-imboy-organization">> => <<"intapi-sso-foreign-org">>
        }
    ),
    intbe02_http_support:http(maps:get(port, S), Method, Path, Body, Headers).
