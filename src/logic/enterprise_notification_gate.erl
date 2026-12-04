-module(enterprise_notification_gate).

-moduledoc "BE14 System 自动通知 CS 会话强制门（FROZEN ADR-07——本 RUN 最强\n"
"不变量：门=System 投递入 CS 域**唯一**合法路径）。\n"
"\n"
"纯只读谓词：同事务首条语句、任何写之前执行（PREP-18 §E 事务边界论证——\n"
"拒绝路径事务内零已执行写语句 → 天然零插入，无需补偿）。谓词与\n"
"uq_csss_org_conv_open 开放定义逐字一致（`status <> 'closed'`——R1 §7\n"
"语义裂缝防护：queued/active 均算开放）。\n"
"\n"
"零认证逻辑：org/contact 身份全部消费 BE03 认证 Ctx；零旁路：widget 建会话\n"
"链（cs_widget_support:eb_open_conversation / cs_widget_session_app /\n"
"cs_session_app:open_session）禁入调用图（T05 三守点）——门以「存在开放\n"
"会话行」为唯一放行条件，不隐式重开、不建链。\n"
"\n"
"SD-04 落点：O-02(b) enterprise lane 只读 repo 直查（不走 CS facade）；\n"
"O-07 conversation 不存在/跨 org 同码 resource_not_found（防存在性泄露）；\n"
"O-10 拒绝零审计（仅结构化日志由调用面负责）。".

-export([assert_tx/3]).

%% @doc 门谓词（同事务首条 SELECT、任何写之前）。
%% 返回 ok（放行）| {error, cs_session_required}（无开放会话）
%% | {error, resource_not_found}（conversation 不存在/跨 org——O-07 同码）
%% | {error, Reason}（internal）。
-spec assert_tx(any(), integer(), integer()) ->
    ok | {error, cs_session_required | resource_not_found | term()}.
assert_tx(Conn, OrgId, ConversationId) when
    is_integer(OrgId), is_integer(ConversationId)
->
    %% O-07 先判 conversation 归属存在性（org 不匹配与不存在同码同档）；
    %% 门谓词其次（逐字 `status <> 'closed'`）。
    case enterprise_notification_gate_repo:conversation_exists_tx(Conn, OrgId, ConversationId) of
        true ->
            case
                enterprise_notification_gate_repo:open_session_exists_tx(
                    Conn, OrgId, ConversationId
                )
            of
                true -> ok;
                false -> {error, cs_session_required};
                {error, Reason} -> {error, Reason}
            end;
        false ->
            {error, resource_not_found};
        {error, Reason} ->
            {error, Reason}
    end;
assert_tx(_, _, _) ->
    {error, invalid_request}.
