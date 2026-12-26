%% Journal 分流镜像委托宏（每 arity 一个，单一真源）。
%%
%% 各 msg_journal_route_* 族模块的逐 op 委托子句由本头文件的宏生成：
%% 函数头与 dispatch 参数表出自同一处定义，消除逐 op 复制粘贴漂移面
%% （与 gpb 生成代码同理的机器样板治理）。行为与手写子句逐字一致。
%% 多行宏体不携带子句终止句点；单行形态的末尾句点是 -define 自身的终止符。
-define(MIRROR0(Name), Name() -> msg_journal_route_dispatch:dispatch(Name, [])).
-define(MIRROR1(Name, A1),
    Name(A1) ->
        msg_journal_route_dispatch:dispatch(Name, [A1])
).

-define(MIRROR2(Name, A1, A2),
    Name(A1, A2) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2])
).

-define(MIRROR3(Name, A1, A2, A3),
    Name(A1, A2, A3) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3])
).

-define(MIRROR4(Name, A1, A2, A3, A4),
    Name(A1, A2, A3, A4) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4])
).

-define(MIRROR5(Name, A1, A2, A3, A4, A5),
    Name(A1, A2, A3, A4, A5) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4, A5])
).

-define(MIRROR6(Name, A1, A2, A3, A4, A5, A6),
    Name(A1, A2, A3, A4, A5, A6) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4, A5, A6])
).

-define(MIRROR7(Name, A1, A2, A3, A4, A5, A6, A7),
    Name(A1, A2, A3, A4, A5, A6, A7) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4, A5, A6, A7])
).

-define(MIRROR8(Name, A1, A2, A3, A4, A5, A6, A7, A8),
    Name(A1, A2, A3, A4, A5, A6, A7, A8) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4, A5, A6, A7, A8])
).

-define(MIRROR9(Name, A1, A2, A3, A4, A5, A6, A7, A8, A9),
    Name(A1, A2, A3, A4, A5, A6, A7, A8, A9) ->
        msg_journal_route_dispatch:dispatch(Name, [A1, A2, A3, A4, A5, A6, A7, A8, A9])
).
