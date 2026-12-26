-module(test_pg_guard).

%% 共享 dev PG 的测试侧默认拒绝闸（engineering-guardrails §7 的机制化）。
%%
%% 背景（2026-12-16 共享 PG 数据卷事故）：任何测试/工具在未显式放行时连接
%%   * imboy_pg18（他会话 dev 库）@ 127.0.0.1:4323
%%   * oa-sandbox-pg18 @ 127.0.0.1:15432
%% 都等于往他会话的 dev 数据面写。本模块把这类目标在【连接前】直接拒掉
%% （erlang:error({shared_pg_refused, Port, Hint})），而不是连上去之后再靠
%% 迁移守卫兜底。汇合点（当前全部走这里）：
%%   * inttest_marker_db:resolve_server/2 与 safe_connect/1（全部 marker 套件、
%%     intbe02_http_support 等）
%%   * test_config:get_test_db_config/0
%%
%% 放行口径（显式且唯一，二选一）：
%%   * IMBOY_ALLOW_SHARED_PG=1 —— 人审场景自担风险；AI 车道禁止设置该变量。
%%   * GITHUB_ACTIONS=true —— CI runner 上的 4323 是 job 自建的一次性容器
%%     （backend-ci.yml / nightly.yml 的 imboy_pg_eunit -p 4323:5432），不是
%%     共享 dev 库；该豁免保证 CI 等价、仓库工作流零改动。
%%     （15432 在 CI 同理是 job 本地端口面，不指向任何跨会话共享实例。）

-export([refuse_shared_pg/1, refuse_shared_pg/2, shared_pg_port/1]).

%% @doc 127.0.0.1 上的端口判定（等价 refuse_shared_pg/2 的缺省 host 形态）。
-spec refuse_shared_pg(inet:port_number()) -> ok.
refuse_shared_pg(Port) when is_integer(Port) ->
    refuse_shared_pg("127.0.0.1", Port).

%% @doc 共享 dev PG 端口判定：仅当端口属于共享判定集（4323/15432）且未放行
%% 时 error，不发起连接；其余端口（含 unix socket 的 0）一律放行。
-spec refuse_shared_pg(string() | binary() | undefined, term()) -> ok.
refuse_shared_pg(_Host, Port) when is_integer(Port) ->
    case shared_pg_port(Port) andalso not allow_shared_pg() of
        true ->
            erlang:error({shared_pg_refused, Port, hint()});
        false ->
            ok
    end;
refuse_shared_pg(_Host, _Port) ->
    ok.

%% @doc 端口是否属于共享 dev PG 判定集（供日志/工具复用同一口径）。
-spec shared_pg_port(term()) -> boolean().
shared_pg_port(4323) -> true;
shared_pg_port(15432) -> true;
shared_pg_port(_) -> false.

allow_shared_pg() ->
    os:getenv("GITHUB_ACTIONS") =:= "true" orelse
        os:getenv("IMBOY_ALLOW_SHARED_PG") =:= "1".

hint() ->
    <<
        "refusing shared dev PG (imboy_pg18@4323 / oa-sandbox@15432); "
        "point tests at an isolated PG, or set IMBOY_ALLOW_SHARED_PG=1 "
        "(human-reviewed opt-in only; AI lanes must not set it)"
    >>.
