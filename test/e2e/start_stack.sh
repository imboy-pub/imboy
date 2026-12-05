#!/usr/bin/env bash
# start_stack.sh — E2E 测试栈起栈（RUN01 E2E01 前置）。
#
# 口径：IMBOYENV=test + 沙箱 run01-sandbox-pg18@15432（database=imboy_v1，
# 全链迁移已 UP——RESIDUAL-P1 收据 §b）+ config/sys.quality.sandbox.config。
# env 注入用 file:consult 显式 set_env（与 -config 等价的解析期形态，规避
# 该 erl 构建下 -config 未应用的既有之谜——probe 记录见 E2E01 receipt）。
# 端口：HTTP 9800 / ADM 9706（继承 sys.config 段）。
#
# 用法：bash test/e2e/start_stack.sh          # 前台起栈（健康探针过即 STACK_UP）
#       bash test/e2e/start_stack.sh stop     # 收栈（kill 记录的 pid）
set -u
cd "$(dirname "$0")/../.." || exit 1
PIDFILE=/tmp/run01_e2e_stack.pid

if [ "${1:-}" = "stop" ]; then
    if [ -f "$PIDFILE" ]; then
        kill "$(cat "$PIDFILE")" 2>/dev/null && echo "stack stopped ($(cat "$PIDFILE"))"
        rm -f "$PIDFILE"
    else
        echo "no stack pidfile"
    fi
    exit 0
fi

if [ -f "$PIDFILE" ] && kill -0 "$(cat "$PIDFILE")" 2>/dev/null; then
    echo "stack already running (pid $(cat "$PIDFILE"))"
    exit 0
fi

IMBOYENV=test erl -noshell -pa ebin -pa deps/*/ebin -pa "$(dirname "$0")/ebin" -noshell -eval '
{ok, [Terms]} = file:consult("config/sys.quality.sandbox.config"),
lists:foreach(
    fun({App, EnvList}) when is_list(EnvList) ->
        lists:foreach(fun({K, V}) -> application:set_env(App, K, V) end, EnvList);
       (_) -> ok
    end,
    Terms
),
application:set_env(imboy, env, <<"test">>),
application:set_env(imboy, scripts_path, "priv/migrations"),
%% E2E09：cursor-v2 签名密钥供给（security_gate_closed fail-closed 的
%% 测试栈配置侧补齐；32 字节 ≥ MIN_KEY_BYTES；仅测试栈，产品部署密钥
%% 走 IMBOY_* env 注入不受影响——R-17 env_prefix 全覆盖口径）。
application:set_env(imboy, enterprise_internal_cursor_signing_key,
                    <<"run01-e2e-cursor-signing-key-0123456789abcdef">>),
%% E2E05：widget 面四类服务端事实的 env 装配（cs_widget_env）——
%% 匿名 subject HMAC 材料（bootstrap 形状校验缺配置即 422）仅测试栈注入。
application:set_env(imboy, cs_widget_subject_key,
                    <<"run01-e2e-widget-subject-key-0123456789abcdef">>),
%% E2E05：企业托管密钥环（F6）。widget bootstrap 建 contact（subject HMAC）
%% 与访客/坐席消息 canonical 加密均经 eb_env_keyring 装配；缺配置即
%% missing_key fail-closed。下方为测试专用 32-byte 占位键（非真实密钥）。
application:set_env(imboy, eb_enterprise_keyring, #{
    active_version => 1,
    keys => #{1 => <<"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef">>}
}),
case application:ensure_all_started(imboy) of
    {ok, _} ->
        io:format("STACK_UP http=~p adm=~p~n",
                  [application:get_env(imboy, http_port),
                   application:get_env(imboy, http_port_adm)]),
        %% RESIDUAL-E2E01（Q1 X-8 栈 VM 同路径）：E2E_LEG_MOD=e2e01_leg 时
        %% STACK_UP 后栈内执行 Mod:run_stack()（elib_pg 池同编码/同触发顺序
        %% ——独立 VM epgsql 直连的 22021 对照路径保留 run/0）。
        case os:getenv("E2E_LEG_MOD") of
            false -> ok;
            "" -> ok;
            LegMod ->
                case catch list_to_atom(LegMod):run_stack() of
                    {ok, _Report} -> io:format("E2E_LEG_PASS ~s~n", [LegMod]);
                    Other -> io:format("E2E_LEG_RESULT ~p~n", [Other])
                end,
                %% E2E_LEG_AUTOSTOP=1：腿完即收栈退出（前台批跑形态，
                %% 结果全落 log；beam 不常驻）
                case os:getenv("E2E_LEG_AUTOSTOP") of
                    "1" -> timer:sleep(2000), init:stop();
                    _ -> ok
                end
        end,
        timer:sleep(infinity);
    {error, Reason} ->
        io:format("STACK_FAIL ~p~n", [Reason]),
        halt(1)
end.' > /tmp/run01_e2e_stack.log 2>&1 &
STACK_PID=$!
echo "$STACK_PID" > "$PIDFILE"

UP=0
for _ in $(seq 1 60); do
    if grep -q "E2E_LEG_PASS\|E2E_LEG_RESULT\|STACK_FAIL" /tmp/run01_e2e_stack.log 2>/dev/null; then break; fi
    if grep -q "STACK_UP" /tmp/run01_e2e_stack.log 2>/dev/null && [ -z "${E2E_LEG_MOD:-}" ]; then UP=1; break; fi
    if grep -q "STACK_UP" /tmp/run01_e2e_stack.log 2>/dev/null; then UP=1; fi
    if grep -q "STACK_FAIL" /tmp/run01_e2e_stack.log 2>/dev/null; then break; fi
    sleep 2
done

# 腿模式收尾补判（E2E05 首跑实证）：结果行可能与 STACK_UP 同轮落盘，
# 循环先命中 E2E_LEG_RESULT 而 break 时 UP 尚未置位——已起栈不得误报
# BOOT_FAILED（把「腿自身结果」与「栈没起来」两种事实分开）。
if grep -q "STACK_UP" /tmp/run01_e2e_stack.log 2>/dev/null; then UP=1; fi

if [ "$UP" -eq 1 ]; then
    echo "STACK_UP pid=$STACK_PID log=/tmp/run01_e2e_stack.log"
    exit 0
else
    echo "STACK_BOOT_FAILED — tail:"
    tail -8 /tmp/run01_e2e_stack.log
    kill "$STACK_PID" 2>/dev/null
    rm -f "$PIDFILE"
    exit 1
fi
