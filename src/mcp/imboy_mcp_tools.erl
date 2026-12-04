-module(imboy_mcp_tools).

%%%
% MCP tool wrapper（Phase 3 T3.4）
%
% 把 imboy 现有 logic/ds 层薄封装成 MCP tool，供外部 AI（Claude/Cursor）经
% POST /api/v1/mcp 的 tools/call 调用。本模块只做参数规整 + 越权门控 + 调 logic，
% 零新业务（分层：MCP tool → logic/ds，绝不直连 repo）。
%
% 越权红线：调用者身份一律以 Ctx.auth_info（mcp_handler 从 JWT 注入的 uid）为准，
% **绝不信任** Args 里客户端自报的 uid/gid；先用 auth_info 做 owner/member 判定再调 logic。
%
% 7 个 tool：
%   get_user_profile   → user_logic:find_by_id/1（仅本人或好友可查）
%   get_contacts       → friend_ds:page_by_uid/3（只查调用者自己的好友）
%   search_messages    → fts_logic:search_msg/5（uid 强制为调用者，权限过滤内建）
%   list_group_members → group_member_ds:list_members/1（仅群成员可列）
%   list_conversations → conversation_logic:list/2（只取调用者自己的会话）
%   create_group       → group_logic:add/4（建群者=调用者，配额 count_by_owner 内建）
%   send_message       → msg_c2c_logic:c2c/4（发送者=调用者，仅明文 text，限流+长度门控）
%
% send_message 触及消息投递通道：发送者强制为调用者、只发明文 text（不构造 e2ee
% 字段，E2EE 会话不经此通道），关系门控（好友/黑名单）由 c2c/4 内建。
%
% 常驻 worker：挂 imboy_sup（transient），启动后等 registry 就绪即注册全部 tool；
% reg_all/0 幂等（reg 覆盖同名），registry 若异常重启则监听 DOWN 后自动重注册。
%%%

-behaviour(gen_server).

%% do_send_message 的 `ok ->` 分支运行时确实可达（msg_c2c_logic:c2c 成功即返回 ok），
%% 但 dialyzer 因 msg_c2c_logic 内 c2c_send 的 none() 级联误判 c2c 只返回 {reply,_}，
%% 报 pattern 'ok' can never match（假阴性）。与 msg_c2c_logic 对该链的 nowarn 约定一致。
-dialyzer({nowarn_function, [do_send_message/2]}).

%% 启动 + 注册 API
-export([start_link/0, reg_all/0, reg_plugin_tools/0]).
%% gen_server 回调
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, handle_continue/2]).
%% tool handlers（arity 2：第二参 Ctx 携带 auth_info）
-export([
    get_user_profile/2,
    get_contacts/2,
    search_messages/2,
    list_group_members/2,
    list_conversations/2,
    create_group/2,
    send_message/2,
    create_agent_task/2,
    update_agent_task/2,
    request_task_approval/2,
    get_agent_task/2
]).

%% registry 就绪等待超时；重试间隔
-define(WAIT_TIMEOUT, 5000).
-define(RETRY_MS, 1000).
%% 分页上限（防客户端拉全表）
-define(MAX_PAGE_SIZE, 100).
-define(DEF_PAGE_SIZE, 50).
%% 会话列表拉取上限 / 默认
-define(MAX_CONV_LIMIT, 500).
-define(DEF_CONV_LIMIT, 100).
%% send_message 明文 body 字节上限
-define(MAX_BODY_BYTES, 4096).

%%====================================================================
%% 启动 / 注册
%%====================================================================

-spec start_link() -> {ok, pid()} | ignore | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

%% @doc 幂等注册全部 tool（reg 覆盖同名）。registry 须已就绪。
-spec reg_all() -> ok.
reg_all() ->
    ok = reg(
        <<"get_user_profile">>,
        get_user_profile,
        <<"查询用户资料（仅本人或好友，返回昵称/头像等）"/utf8>>,
        profile_schema()
    ),
    ok = reg(
        <<"get_contacts">>,
        get_contacts,
        <<"分页获取调用者自己的好友列表"/utf8>>,
        contacts_schema()
    ),
    ok = reg(
        <<"search_messages">>,
        search_messages,
        <<"在调用者可见范围内全文搜索消息（C2C/C2G）"/utf8>>,
        search_schema()
    ),
    ok = reg(
        <<"list_group_members">>,
        list_group_members,
        <<"列出群成员（仅群成员可调用）"/utf8>>,
        members_schema()
    ),
    ok = reg(
        <<"list_conversations">>,
        list_conversations,
        <<"获取调用者自己的会话列表（C2C + C2G）"/utf8>>,
        conversations_schema()
    ),
    ok = reg(
        <<"create_group">>,
        create_group,
        <<"创建群（建群者为调用者，受其建群配额限制）"/utf8>>,
        create_group_schema()
    ),
    ok = reg(
        <<"send_message">>,
        send_message,
        <<"以调用者身份给某好友发一条明文文本消息（C2C）"/utf8>>,
        send_message_schema()
    ),
    ok = reg(
        <<"create_agent_task">>,
        create_agent_task,
        <<"创建 Agent 任务（幂等：同 idempotency_key 返回原任务）"/utf8>>,
        create_agent_task_schema()
    ),
    ok = reg(
        <<"update_agent_task">>,
        update_agent_task,
        <<"上报任务进度/完成/失败/取消（action: start|progress|complete|fail|cancel)"/utf8>>,
        update_agent_task_schema()
    ),
    ok = reg(
        <<"request_task_approval">>,
        request_task_approval,
        <<"请求人工审批（working → awaiting_approval，群内卡片）"/utf8>>,
        request_approval_schema()
    ),
    ok = reg(
        <<"get_agent_task">>,
        get_agent_task,
        <<"读取任务状态与审批结果（轮询权威兜底）"/utf8>>,
        get_agent_task_schema()
    ),
    %% Phase 4 T4.1：桥接生产插件 manifest 声明的 mcp_tools
    ok = reg_plugin_tools(),
    ok.

%% @doc Phase 4 T4.1：把生产插件 manifest 声明的 mcp_tools 注册进 MCP 表。
%% 声明源仅 imboy_plugin_registry:mcp_tool_declarations/0（硬编码生产 manifest，
%% 在仓可信代码）——第三方动态 manifest 不进此路径，规避任意 mfa 越权。
%% 结构不完整的声明跳过并告警，避免单个插件手误崩掉整批注册。
-spec reg_plugin_tools() -> ok.
reg_plugin_tools() ->
    lists:foreach(fun try_reg_plugin_tool/1, imboy_plugin_registry:mcp_tool_declarations()),
    ok.

-spec try_reg_plugin_tool(map()) -> ok.
try_reg_plugin_tool(#{
    name := N,
    module := M,
    function := F,
    description := D,
    input_schema := S
}) when is_binary(N), is_atom(M), is_atom(F), is_binary(D), is_map(S) ->
    _ = barrel_mcp_registry:reg(tool, N, M, F, #{description => D, input_schema => S}),
    ok;
try_reg_plugin_tool(Bad) ->
    logger:warning("[MCP_PLUGIN_TOOL_SKIP] malformed mcp_tool declaration: ~p", [Bad]),
    ok.

reg(Name, Fun, Desc, Schema) ->
    barrel_mcp_registry:reg(tool, Name, ?MODULE, Fun, #{
        description => Desc,
        input_schema => Schema
    }).

%%====================================================================
%% tool handlers
%%====================================================================

%% @doc 查用户资料：仅允许查本人或好友。
get_user_profile(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        Target = to_int(maps:get(<<"uid">>, Args, Caller)),
        case Target =:= Caller orelse friend_ds:is_friend(Caller, Target) of
            true -> {structured, user_logic:find_by_id(Target)};
            false -> tool_error(<<"无权查看该用户资料"/utf8>>)
        end
    end).

%% @doc 好友列表：只查调用者自己（忽略 Args 自报 uid）。
get_contacts(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        {Page, Size} = page_size(Args),
        Offset = (Page - 1) * Size,
        List = friend_ds:page_by_uid(Caller, Size, Offset),
        {structured, #{<<"list">> => List, <<"page">> => Page, <<"size">> => Size}}
    end).

%% @doc 全文搜索：uid 强制为调用者，logic 内建权限过滤。
search_messages(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        Kw = maps:get(<<"keyword">>, Args, <<>>),
        case is_binary(Kw) andalso byte_size(Kw) > 0 of
            false ->
                tool_error(<<"keyword 不能为空"/utf8>>);
            true ->
                {Page, Size} = page_size(Args),
                Type = maps:get(<<"type">>, Args, <<"C2C">>),
                case fts_logic:search_msg(Caller, Page, Size, Kw, Type) of
                    {error, _} -> tool_error(<<"search unavailable">>);
                    Result -> {structured, Result}
                end
        end
    end).

%% @doc 列群成员：仅群成员可调用。
list_group_members(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        Gid = to_int(maps:get(<<"group_id">>, Args, 0)),
        case group_member_ds:is_member(Gid, Caller) of
            true ->
                case group_member_ds:list_members(Gid) of
                    {ok, Members} -> {structured, #{<<"list">> => Members}};
                    {error, _} -> tool_error(<<"获取群成员失败"/utf8>>)
                end;
            false ->
                tool_error(<<"你不是该群成员"/utf8>>)
        end
    end).

%% @doc 会话列表：只取调用者自己的（忽略 Args 自报 uid）。
list_conversations(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        Limit = min(?MAX_CONV_LIMIT, max(1, to_int(maps:get(<<"limit">>, Args, ?DEF_CONV_LIMIT)))),
        {ok, List} = conversation_logic:list(Caller, #{limit => Limit}),
        {structured, #{<<"list">> => List}}
    end).

%% @doc 建群：建群者一律为调用者，配额经 count_by_owner 内建。
create_group(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        Type = to_int(maps:get(<<"type">>, Args, 2)),
        MemberUids =
            case maps:get(<<"member_uids">>, Args, []) of
                L when is_list(L) -> L;
                _ -> []
            end,
        Count = group_logic:count_by_owner(Caller),
        case group_logic:add(Count, Caller, Type, MemberUids) of
            {ok, Gid} -> {structured, #{<<"group_id">> => Gid}};
            {error, Reason} -> tool_error(Reason)
        end
    end).

%% @doc 发消息：发送者一律为调用者（不信 Args 自报 from）；仅明文 text；
%% 关系门控（好友/黑名单）由 msg_c2c_logic:c2c/4 内建。E2EE 会话不经此通道。
send_message(Args, Ctx) ->
    with_caller(Ctx, fun(Caller) ->
        case imboy_rate_limit:check(three_second_once, Caller) of
            {error, unavailable} ->
                tool_error(<<"service_unavailable">>);
            {limit_exceeded, _, _} ->
                tool_error(<<"发送过于频繁，请稍后重试"/utf8>>);
            _ ->
                do_send_message(Caller, Args)
        end
    end).

do_send_message(Caller, Args) ->
    To = to_int(maps:get(<<"to">>, Args, 0)),
    Body = maps:get(<<"body">>, Args, <<>>),
    MsgType = maps:get(<<"msg_type">>, Args, <<"text">>),
    case validate_send(To, Body, MsgType) of
        ok ->
            MsgId = elib_uuid:gen_v7(),
            %% 强制明文 text，不构造 e2ee 字段（E2EE 红线：服务端不解密做 AI）。
            Payload = #{<<"msg_type">> => <<"text">>, <<"body">> => Body},
            case msg_c2c_logic:c2c(MsgId, Caller, integer_to_binary(To), Payload) of
                ok ->
                    {structured, #{<<"msg_id">> => MsgId, <<"status">> => <<"sent">>}};
                {reply, M} ->
                    tool_error(reject_reason(M))
            end;
        {error, Msg} ->
            tool_error(Msg)
    end.

%% 发送参数校验：目标合法、body 非空且不超限、仅 text。
validate_send(To, _Body, _MsgType) when not is_integer(To); To =< 0 ->
    {error, <<"to（接收者 uid）无效"/utf8>>};
validate_send(_To, Body, _MsgType) when not is_binary(Body); Body =:= <<>> ->
    {error, <<"body 不能为空"/utf8>>};
validate_send(_To, Body, _MsgType) when byte_size(Body) > ?MAX_BODY_BYTES ->
    {error, <<"消息内容过长（上限 4096 字节）"/utf8>>};
validate_send(_To, _Body, MsgType) when MsgType =/= <<"text">> ->
    {error, <<"仅支持 text 明文消息"/utf8>>};
validate_send(_To, _Body, _MsgType) ->
    ok.

%% 把 c2c 的 {reply, S2C} 拒绝原因转成友好文案。
reject_reason(M) ->
    case maps:get(<<"action">>, M, <<>>) of
        <<"not_a_friend">> -> <<"对方不是你的好友，无法发送"/utf8>>;
        <<"in_denylist">> -> <<"因黑名单关系，消息未送达"/utf8>>;
        _ -> <<"消息发送被拒"/utf8>>
    end.

%%====================================================================
%% tool 内部辅助
%%====================================================================

%% 调用者身份只取认证后 principal；旧整数 uid 与 Args 自报身份均拒绝。
with_caller(Ctx, Fun) ->
    case maps:get(auth_info, Ctx, 0) of
        #{owner_uid := Caller} when is_integer(Caller), Caller > 0 -> Fun(Caller);
        _ -> tool_error(<<"未认证或身份无效"/utf8>>)
    end.

tool_error(Msg) ->
    {tool_error, [#{<<"type">> => <<"text">>, <<"text">> => Msg}]}.

to_int(V) when is_integer(V) -> V;
to_int(V) -> elib_cnv:safe_to_integer(V).

%% 规整分页：page>=1，1=<size=<MAX_PAGE_SIZE。
page_size(Args) ->
    Page = max(1, to_int(maps:get(<<"page">>, Args, 1))),
    Size0 = to_int(maps:get(<<"size">>, Args, ?DEF_PAGE_SIZE)),
    Size = min(?MAX_PAGE_SIZE, max(1, Size0)),
    {Page, Size}.

%%====================================================================
%% input_schema（binary-key JSON Schema，直接进 tools/list）
%%====================================================================

profile_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => #{
            <<"uid">> => #{
                <<"type">> => <<"integer">>,
                <<"description">> => <<"目标用户 uid，缺省为本人"/utf8>>
            }
        }
    }.

contacts_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => page_props()
    }.

search_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => maps:merge(
            #{
                <<"keyword">> => #{
                    <<"type">> => <<"string">>,
                    <<"description">> => <<"搜索关键词"/utf8>>
                },
                <<"type">> => #{
                    <<"type">> => <<"string">>,
                    <<"enum">> => [<<"C2C">>, <<"C2G">>],
                    <<"description">> => <<"会话类型，默认 C2C"/utf8>>
                }
            },
            page_props()
        ),
        <<"required">> => [<<"keyword">>]
    }.

members_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => #{
            <<"group_id">> => #{
                <<"type">> => <<"integer">>,
                <<"description">> => <<"群 ID"/utf8>>
            }
        },
        <<"required">> => [<<"group_id">>]
    }.

page_props() ->
    #{
        <<"page">> => #{<<"type">> => <<"integer">>, <<"description">> => <<"页码，从 1 起"/utf8>>},
        <<"size">> => #{<<"type">> => <<"integer">>, <<"description">> => <<"每页数量，上限 100"/utf8>>}
    }.

conversations_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => #{
            <<"limit">> => #{
                <<"type">> => <<"integer">>,
                <<"description">> => <<"最多返回条数，默认 100，上限 500"/utf8>>
            }
        }
    }.

create_group_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => #{
            <<"type">> => #{
                <<"type">> => <<"integer">>,
                <<"enum">> => [1, 2],
                <<"description">> => <<"群类型：1 公开，2 私有（默认）"/utf8>>
            },
            <<"member_uids">> => #{
                <<"type">> => <<"array">>,
                <<"items">> => #{<<"type">> => <<"integer">>},
                <<"description">> => <<"初始成员 uid 列表（不含建群者）"/utf8>>
            }
        }
    }.

send_message_schema() ->
    #{
        <<"type">> => <<"object">>,
        <<"properties">> => #{
            <<"to">> => #{
                <<"type">> => <<"integer">>,
                <<"description">> => <<"接收者 uid（须为调用者的好友）"/utf8>>
            },
            <<"body">> => #{
                <<"type">> => <<"string">>,
                <<"description">> => <<"明文文本内容，上限 4096 字节"/utf8>>
            }
        },
        <<"required">> => [<<"to">>, <<"body">>]
    }.

%%====================================================================
%% gen_server：常驻注册 + registry 重启后重注册
%%====================================================================

init([]) ->
    %% 不在 init 阻塞 sup 启动，延到 continue 里等 registry 就绪。
    {ok, #{mon => undefined}, {continue, register}}.

handle_continue(register, State) ->
    {noreply, do_register(State)}.

handle_call(_Req, _From, State) ->
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

%% registry 异常退出 → 待其重启就绪后重注册（reg_all 幂等）。
handle_info({'DOWN', Ref, process, _Pid, _Reason}, #{mon := Ref} = State) ->
    {noreply, do_register(State)};
handle_info(retry_register, State) ->
    {noreply, do_register(State)};
handle_info(_Info, State) ->
    {noreply, State}.

%% 等 registry 就绪 → reg_all → monitor 其 pid；未就绪则定时重试。
do_register(State) ->
    case barrel_mcp_registry:wait_for_ready(?WAIT_TIMEOUT) of
        ok ->
            ok = reg_all(),
            case whereis(barrel_mcp_registry) of
                undefined ->
                    erlang:send_after(?RETRY_MS, self(), retry_register),
                    State#{mon => undefined};
                Pid ->
                    State#{mon => erlang:monitor(process, Pid)}
            end;
        {error, _R} ->
            erlang:send_after(?RETRY_MS, self(), retry_register),
            State#{mon => undefined}
    end.

%%====================================================================
%% WH/MCP-02：Agent Task tools（身份取 Ctx Principal；Args 仅业务目标）
%%====================================================================

%% @doc 创建任务：幂等键 = client 维度（mcp:<client_key>:<Args key>）。
%% 重复 create 返回原任务 + 原 correlation_id（A03）。
create_agent_task(Args, Ctx) ->
    with_principal(Ctx, fun(#{client_key := ClientKey, owner_uid := OwnerUid} = _P) ->
        Idem = idem_of(ClientKey, Args),
        TaskId = task_id_for(Idem),
        GroupId = to_int(maps:get(<<"group_id">>, Args, 0)),
        Event = #{
            task_id => TaskId,
            %% 任务归属 = 凭证 owner（服务端派生，不从 Args 取）
            agent_uid => OwnerUid,
            group_id => GroupId,
            tool => elib_cnv:safe_to_binary(maps:get(<<"tool">>, Args, <<>>)),
            params_digest => elib_cnv:safe_to_binary(
                maps:get(<<"params_digest">>, Args, <<>>)
            ),
            idempotency_key => Idem
        },
        case agent_task_ds:is_group_member(OwnerUid, GroupId) of
            false ->
                tool_error(<<"群不存在或无权创建任务"/utf8>>);
            true ->
                case agent_task_logic:ensure_task(Event) of
                    {ok, Row, _Created} ->
                        {structured, #{
                            <<"task_id">> => maps:get(<<"id">>, Row),
                            <<"status">> => maps:get(<<"status">>, Row),
                            <<"correlation_id">> => maps:get(<<"correlation_id">>, Row),
                            <<"created">> => _Created
                        }};
                    {error, invalid_task_id} ->
                        tool_error(<<"group_id/参数无效"/utf8>>);
                    {error, _Reason} ->
                        tool_error(<<"创建任务失败"/utf8>>)
                end
        end
    end).

%% @doc 上报状态动作（working/complete/fail/cancel/progress）。
update_agent_task(Args, Ctx) ->
    with_principal(Ctx, fun(#{owner_uid := OwnerUid}) ->
        TaskId = elib_cnv:safe_to_binary(maps:get(<<"task_id">>, Args, <<>>)),
        Action = action_bin(maps:get(<<"action">>, Args, <<>>)),
        with_owned_task(TaskId, OwnerUid, fun() ->
            %% agent_uid/group_id 以任务行权威值为准（Args 不提供）
            case
                agent_task_logic:record_event(#{
                    task_id => TaskId,
                    status => Action,
                    e2ee => false
                })
            of
                skip ->
                    tool_error(<<"非法迁移或未知状态"/utf8>>);
                {deliver, Status} ->
                    {structured, #{<<"task_id">> => TaskId, <<"status">> => Status}};
                {deliver_with_meta, Status, _Meta} ->
                    {structured, #{<<"task_id">> => TaskId, <<"status">> => Status}}
            end
        end)
    end).

%% @doc 请求人工审批（working → awaiting_approval，卡片投递到任务群）。
request_task_approval(Args, Ctx) ->
    with_principal(Ctx, fun(#{owner_uid := OwnerUid}) ->
        TaskId = elib_cnv:safe_to_binary(maps:get(<<"task_id">>, Args, <<>>)),
        with_owned_task(TaskId, OwnerUid, fun() ->
            case
                agent_task_logic:record_event(#{
                    task_id => TaskId,
                    status => awaiting_approval,
                    text => elib_cnv:safe_to_binary(
                        maps:get(<<"reason">>, Args, <<>>)
                    ),
                    e2ee => false
                })
            of
                {deliver_with_meta, <<"awaiting_approval">>, _Meta} ->
                    {structured, #{
                        <<"task_id">> => TaskId,
                        <<"status">> => <<"awaiting_approval">>,
                        <<"poll">> => <<"get_agent_task">>
                    }};
                _ ->
                    tool_error(<<"当前状态不可请求审批"/utf8>>)
            end
        end)
    end).

%% @doc 轮询任务状态与审批结果（权威兜底，A01 poll 路径）。
get_agent_task(Args, Ctx) ->
    with_principal(Ctx, fun(#{owner_uid := OwnerUid}) ->
        TaskId = elib_cnv:safe_to_binary(maps:get(<<"task_id">>, Args, <<>>)),
        with_owned_task(TaskId, OwnerUid, fun() ->
            case agent_task_logic:lookup(TaskId) of
                undefined ->
                    tool_error(<<"任务不存在或无权访问"/utf8>>);
                {pending, Gid, Agent} ->
                    {structured, #{
                        <<"task_id">> => TaskId,
                        <<"status">> => <<"awaiting_approval">>,
                        <<"group_id">> => Gid,
                        <<"agent_uid">> => Agent
                    }};
                {live_status, Status} ->
                    %% submitted/working 等活跃态回读（A01 progress 路径）
                    {structured, #{<<"task_id">> => TaskId, <<"status">> => Status}};
                {Decision, Approver} ->
                    {structured, #{
                        <<"task_id">> => TaskId,
                        <<"status">> => atom_to_binary(Decision, utf8),
                        <<"decided_by">> => Approver
                    }}
            end
        end)
    end).

%% Principal 提取（MCP-01 认证产物；Args 不允许自报身份）
with_principal(Ctx, Fun) ->
    case maps:get(auth_info, Ctx, undefined) of
        #{owner_uid := _Uid, client_id := _Cid, client_key := Key} = P when Key =/= <<>> ->
            Fun(P#{client_key => Key});
        _ ->
            tool_error(<<"未认证或身份无效"/utf8>>)
    end.

with_owned_task(TaskId, OwnerUid, Fun) ->
    case agent_task_logic:authorize_owner(TaskId, OwnerUid) of
        ok -> Fun();
        {error, not_authorized} -> tool_error(<<"任务不存在或无权访问"/utf8>>)
    end.

idem_of(ClientKey, Args) ->
    Raw = elib_cnv:safe_to_binary(maps:get(<<"idempotency_key">>, Args, <<>>)),
    <<"mcp:", ClientKey/binary, ":", Raw/binary>>.

%% task_id 由幂等键确定性派生：同 key 重放必得同任务（A03）
task_id_for(Idem) ->
    %% sha256 前 16 字节 hex（32 字符）：总长 37，落在契约 16..64 区间
    Hex = binary:encode_hex(crypto:hash(sha256, Idem), lowercase),
    <<"task-", (binary:part(Hex, 0, 32))/binary>>.

action_bin(<<"start">>) -> <<"working">>;
action_bin(start) -> <<"working">>;
action_bin(<<"progress">>) -> <<"working">>;
action_bin(progress) -> <<"working">>;
action_bin(<<"complete">>) -> <<"completed">>;
action_bin(complete) -> <<"completed">>;
action_bin(<<"fail">>) -> <<"failed">>;
action_bin(fail) -> <<"failed">>;
action_bin(<<"cancel">>) -> <<"cancelled">>;
action_bin(cancel) -> <<"cancelled">>;
action_bin(Other) when is_binary(Other) -> Other;
action_bin(Other) when is_atom(Other) -> atom_to_binary(Other, utf8);
action_bin(_) -> <<>>.

create_agent_task_schema() ->
    #{
        type => object,
        required => [group_id, idempotency_key],
        properties => #{
            group_id => #{type => integer},
            tool => #{type => string},
            params_digest => #{type => string},
            idempotency_key => #{type => string},
            agent_uid => #{type => integer}
        }
    }.

update_agent_task_schema() ->
    #{
        type => object,
        required => [task_id, action],
        properties => #{
            task_id => #{type => string},
            action => #{
                type => string,
                enum => [
                    <<"start">>,
                    <<"progress">>,
                    <<"complete">>,
                    <<"fail">>,
                    <<"cancel">>
                ]
            },
            result_digest => #{type => string}
        }
    }.

request_approval_schema() ->
    #{
        type => object,
        required => [task_id],
        properties => #{task_id => #{type => string}, reason => #{type => string}}
    }.

get_agent_task_schema() ->
    #{
        type => object,
        required => [task_id],
        properties => #{task_id => #{type => string}}
    }.
