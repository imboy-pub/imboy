-module(enterprise_notification_gate_repo).

-moduledoc "BE14 System 自动通知 CS 会话门——只读 repo（O-02(b) enterprise\n"
"lane 直查裁定）。\n"
"\n"
"唯一放行条件=存在开放 CS 会话行，谓词与 uq_csss_org_conv_open 开放定义\n"
"**逐字一致**（`status <> 'closed'`，00000125:209-211；R1 §7/T14:118/\n"
"PREP-04 收据三处同文）——防 `status='active'` 语义裂缝（queued/active 均\n"
"算开放）。不借道 uq_csss_org_conv_open 索引或\n"
"cs_pg_session:fetch_conversation_session/3（无 status 过滤且多 workspace\n"
"维——PREP-18 §0 #7，均不构成放行，ACC-07）。纯只读：本模块零 INSERT/\n"
"UPDATE/DELETE。".

-export([
    open_session_exists_tx/3,
    conversation_exists_tx/3
]).

-include_lib("epgsql/include/epgsql.hrl").

%% 谓词逐字（ADR-07 最强不变量；R1 §7 语义裂缝防护）。
-define(OPEN_SESSION_SQL, <<
    "SELECT 1 FROM customer_service_session"
    " WHERE organization_id = $1 AND conversation_id = $2"
    "   AND status <> 'closed' LIMIT 1"
>>).

-define(CONVERSATION_SQL, <<
    "SELECT 1 FROM enterprise_conversation"
    " WHERE organization_id = $1 AND id = $2 LIMIT 1"
>>).

%% @doc 开放会话存在性（同语句 org 裁决；true=放行 / false=cs_session_required）。
-spec open_session_exists_tx(any(), integer(), integer()) ->
    boolean() | {error, term()}.
open_session_exists_tx(Conn, OrgId, ConversationId) when
    is_integer(OrgId), is_integer(ConversationId)
->
    exists_tx(Conn, ?OPEN_SESSION_SQL, [OrgId, ConversationId]);
open_session_exists_tx(_, _, _) ->
    {error, invalid_request}.

%% @doc conversation 归属存在性（O-07：org 不匹配与不存在同判 →
%% resource_not_found 404 同码同档，防存在性泄露）。
-spec conversation_exists_tx(any(), integer(), integer()) ->
    boolean() | {error, term()}.
conversation_exists_tx(Conn, OrgId, ConversationId) when
    is_integer(OrgId), is_integer(ConversationId)
->
    exists_tx(Conn, ?CONVERSATION_SQL, [OrgId, ConversationId]);
conversation_exists_tx(_, _, _) ->
    {error, invalid_request}.

%% Both gates use the same epgsql result contract. Keep row/no-row and driver
%% error handling in one place so the two read-only predicates cannot drift.
exists_tx(Conn, Sql, Params) ->
    case epgsql:equery(Conn, Sql, Params) of
        {ok, _, [_ | _]} -> true;
        {ok, _, []} -> false;
        {ok, _Count} when is_integer(_Count) -> false;
        {error, Reason} -> {error, Reason}
    end.
