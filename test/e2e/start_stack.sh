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

IMBOYENV=test erl -noshell -pa ebin -pa deps/*/ebin -noshell -eval '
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
case application:ensure_all_started(imboy) of
    {ok, _} ->
        io:format("STACK_UP http=~p adm=~p~n",
                  [application:get_env(imboy, http_port),
                   application:get_env(imboy, http_port_adm)]),
        timer:sleep(infinity);
    {error, Reason} ->
        io:format("STACK_FAIL ~p~n", [Reason]),
        halt(1)
end.' > /tmp/run01_e2e_stack.log 2>&1 &
STACK_PID=$!
echo "$STACK_PID" > "$PIDFILE"

UP=0
for _ in $(seq 1 60); do
    if grep -q "STACK_UP" /tmp/run01_e2e_stack.log 2>/dev/null; then UP=1; break; fi
    if grep -q "STACK_FAIL" /tmp/run01_e2e_stack.log 2>/dev/null; then break; fi
    sleep 2
done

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
