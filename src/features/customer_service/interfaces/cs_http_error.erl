%%% @doc 客服 HTTP 的错误映射（纯函数）：错误项 → HTTP 状态 / 对外标签。从 cs_http 归位；
%%% cs_http:status/1 与 cs_http:tag/1 仍是 handlers 与测试的入口。默认 500 fail-closed；
%%% 服务端自身不可用 / 配置缺失绝不伪装成 4xx。
-module(cs_http_error).
-moduledoc "Error term to HTTP status and public tag mapping of the customer service HTTP surface.".

-export([status/1, tag/1]).

-include("error_code.hrl").

-spec status(term()) -> pos_integer().
status(Reason) ->
    case classify(Reason) of
        Status when is_integer(Status) -> Status;
        unknown -> ?ERR_INTERNAL_SERVER_ERROR
    end.

%% --- 400：请求形状错误 ---
%% CSD-BE-01R（hosted-widget-contract S3）：客户端申报服务端派生键 = 400
%% `server_derived_key_rejected`（原名 forbidden_client_key，按合同对齐）。
classify({server_derived_key_rejected, _}) ->
    ?ERR_BAD_REQUEST;
classify({invalid_param, _}) ->
    ?ERR_BAD_REQUEST;
classify(invalid_tsid) ->
    ?ERR_BAD_REQUEST;
classify(invalid_org_id) ->
    ?ERR_BAD_REQUEST;
classify(missing_org_id) ->
    ?ERR_BAD_REQUEST;
classify({missing_path_param, _}) ->
    ?ERR_BAD_REQUEST;
classify(malformed_json) ->
    ?ERR_BAD_REQUEST;
classify(body_not_object) ->
    ?ERR_BAD_REQUEST;
%% CSB-03：widget 面凭证只准走专用头——查询串携带凭证样式键即 400（值不读）。
classify(credential_in_query_string) ->
    ?ERR_BAD_REQUEST;
%% CSD-BE-01：/w/:public_widget_id 路径绑定形状非法（空/越界字符集）——
%% 与旧 frame 的 invalid_tsid 同为 400 形状面（无枚举，不区分形状错与不存在
%% ——不存在的 installation 走 404 installation_unavailable）。
classify(invalid_public_widget_id) ->
    ?ERR_BAD_REQUEST;
%% seat-console-embed SC-BE：/seat/:public_seat_console_id 路径绑定形状非法
%% （空/越界字符集）——与 invalid_public_widget_id 同为 400 形状面（无枚举，
%% 不区分形状错与不存在——不存在的控制台走 404 seat_console_unavailable）。
classify(invalid_public_seat_console_id) ->
    ?ERR_BAD_REQUEST;
%% CSB-03：Origin 头形状非法（含 path/userinfo/非法端口等）——fail-closed 400。
classify({invalid_origin, _}) ->
    ?ERR_BAD_REQUEST;
%% DF-2：坏 upload_ref（附件 confirm 的唯一凭证）是客户端凭证错误——篡改/
%% 跨租户重放/垃圾串都进不了解密门。未显式登记时落 server_side 兜底恒 500，
%% 客户端会把自身凭证问题当服务端故障重试；显式登记为 400（EB 面同因
%% `{invalid_recipient_ref, _}` ⇒ 400 的显式登记先例：凭证形状是请求错误，
%% 不是域值不成立）。
classify(invalid_upload_ref) ->
    ?ERR_BAD_REQUEST;
classify(method_not_allowed) ->
    ?ERR_METHOD_NOT_ALLOWED;
%% BE-S01a：坐席 SSE 占位（seat_events 路由族已注册、流式实现在 BE-S01b）。
%% 501 语义：路由存在但能力未交付——客户端探测能力，不误判路由缺失（404）。
classify(not_implemented) ->
    ?ERR_NOT_IMPLEMENTED;
%% --- 401：凭证缺失/无效（访客与门店凭证也是凭证）---
classify(credential_missing) ->
    ?ERR_UNAUTHORIZED;
classify({principal_mismatch, _, _}) ->
    ?ERR_UNAUTHORIZED;
classify(route_metadata_missing_auth_context) ->
    ?ERR_UNAUTHORIZED;
classify({unknown_auth_context, _}) ->
    ?ERR_UNAUTHORIZED;
classify({invalid_secret, _}) ->
    ?ERR_UNAUTHORIZED;
classify(credential_invalid) ->
    ?ERR_UNAUTHORIZED;
%% CP-SEC-05（DEC-VISIT-TOKEN=FIX_401_VISIT_TOKEN_INVALID）：伪造/跨租户
%% 重放的 visit token（digest 无命中行）——凭证无效 401。application 层
%% （cs_widget_support fetch/derive + cs_widget_app replay）统一翻译此原子。
classify(visit_token_invalid) ->
    ?ERR_UNAUTHORIZED;
%% F-LAY-03：CS 域真原子（cs_session:assert_visitor_scope 产出）；下列 EB 侧
%% 词汇（visit_token_revoked/visit_token_expired/shop_key_revoked/cross_contact）
%% 是从 eb_auth_app 抄来的死条目，CS 链路永不产出，已删除。
classify(contact_mismatch) ->
    ?ERR_UNAUTHORIZED;
classify(token_expired) ->
    ?ERR_UNAUTHORIZED;
classify(revoked) ->
    ?ERR_UNAUTHORIZED;
classify(token_revoked) ->
    ?ERR_UNAUTHORIZED;
%% CSB-03：widget 签名身份断言 / 令牌重放面的 401 词汇（claims 值不符、
%% subject 不符、identity key 过期——凭证语义，不是资源错误）。
classify({invalid_claim, _}) ->
    ?ERR_UNAUTHORIZED;
classify(assertion_aud_mismatch) ->
    ?ERR_UNAUTHORIZED;
classify(assertion_widget_mismatch) ->
    ?ERR_UNAUTHORIZED;
classify(assertion_expired) ->
    ?ERR_UNAUTHORIZED;
classify(assertion_iat_in_future) ->
    ?ERR_UNAUTHORIZED;
classify(subject_mismatch) ->
    ?ERR_UNAUTHORIZED;
classify(identity_key_expired) ->
    ?ERR_UNAUTHORIZED;
%% CSB-02R：签名断言 HMAC 复核失败（凭证语义）。
classify(assertion_signature_mismatch) ->
    ?ERR_UNAUTHORIZED;
classify({unknown_action, _}) ->
    ?ERR_UNAUTHORIZED;
%% --- 403：授权不足 / 状态性拒绝（含 A04：suspended seat actor 即时拒绝）---
classify(seat_disabled) ->
    ?ERR_FORBIDDEN;
classify({seat_not_found, _}) ->
    ?ERR_FORBIDDEN;
classify({member_not_active, _}) ->
    ?ERR_FORBIDDEN;
classify(member_not_found) ->
    ?ERR_FORBIDDEN;
classify(no_member) ->
    ?ERR_FORBIDDEN;
classify(identity_assignment_missing) ->
    ?ERR_FORBIDDEN;
classify({multiple_active_assignment, _}) ->
    ?ERR_FORBIDDEN;
classify({permission_missing, _}) ->
    ?ERR_FORBIDDEN;
%% F-SEC-05：路由元数据缺权限声明 = 配置错误，fail-closed（403 而非静默放行）。
classify({missing_required_permission, _}) ->
    ?ERR_FORBIDDEN;
classify({governance_insufficient, _}) ->
    ?ERR_FORBIDDEN;
classify(platform_identity_mismatch) ->
    ?ERR_FORBIDDEN;
classify(cross_org) ->
    ?ERR_FORBIDDEN;
%% BE13（PREP-08 §A.4 新码——409/403 族；零副作用断言见 BE13SBX 套件）。
classify(contact_archived) ->
    409;
classify(contact_already_bound) ->
    409;
classify(human_contact_slot_conflict) ->
    409;
classify(contact_human_binding_retired) ->
    409;
classify(human_not_active) ->
    403;
%% CS-BE-03：客户上下文的 session ownership 门——请求坐席不是该会话当前
%% 经办（含 queued 无经办 undefined）：授权面拒绝（403），不是资源不存在
%% （会话存在性已由坐席工作台可见，404 反而制造枚举歧义）。
classify({not_session_owner, _, _}) ->
    ?ERR_FORBIDDEN;
classify({function_mismatch, _, _}) ->
    ?ERR_FORBIDDEN;
%% CSB-03：widget 接入面的 403 词汇——Origin 不在 installation allowlist、
%% installation 已吊销（kill switch）、identity key 已吊销。
classify(origin_not_allowed) ->
    ?ERR_FORBIDDEN;
classify(installation_revoked) ->
    ?ERR_FORBIDDEN;
classify(identity_key_revoked) ->
    ?ERR_FORBIDDEN;
%% seat-console-embed SC-BE：控制台管理面的 403 词汇——已吊销行拒绝编辑。
classify(seat_console_revoked) ->
    ?ERR_FORBIDDEN;
%% CSB-02S D6：访客附件作用域——令牌 contact 与会话 contact 不符（403 面）。
classify({forbidden, contact_scope_mismatch}) ->
    ?ERR_FORBIDDEN;
%% BE-W01 A06：identity/exchange 第一阶段能力未开放（默认关闭；明确状态，
%% 非客户端过错集合，但按冻结合同归入拒绝面）。
classify({capability_disabled, _}) ->
    ?ERR_FORBIDDEN;
%% --- 404：资源不在本租户作用域（不区分不存在与跨 Org，避免枚举）---
classify(visitor_read_storage_failure) ->
    ?ERR_INTERNAL_SERVER_ERROR;
classify({visitor_read_hint_failed, _}) ->
    ?ERR_INTERNAL_SERVER_ERROR;
classify(not_found) ->
    ?ERR_NOT_FOUND;
classify({not_found, _}) ->
    ?ERR_NOT_FOUND;
classify({session_not_found, _}) ->
    ?ERR_NOT_FOUND;
%% CSD-BE-01（hosted-widget-contract S3）：public_widget_id 反查面（/w/ 与
%% bootstrap）的统一 404——不存在 / disabled / revoked(kill switch) 三态归一
%% `installation_unavailable`，不泄漏 installation 存在性差异。旧 frame 面的
%% `installation_revoked`=403 分类保留（兼容窗口，见下方 403 段）。
classify(installation_unavailable) ->
    ?ERR_NOT_FOUND;
%% seat-console-embed SC-BE：public_seat_console_id 反查面（/seat/:id）的统一
%% 404——不存在 / revoked(kill switch) 三态归一 `seat_console_unavailable`，
%% 不泄漏控制台存在性差异。
classify(seat_console_unavailable) ->
    ?ERR_NOT_FOUND;
%% F-LAY-01：seat 绑定不存在的业务身份 → 与 EB 面 404 同口径（此前 500）。
classify({identity_not_found, _}) ->
    ?ERR_NOT_FOUND;
%% --- 409：并发/状态竞争 + offboarding 降级（双通道：状态码 + envelope 标签）---
classify(session_expired) ->
    ?ERR_GONE;
classify(direct_attempt_rejected) ->
    ?ERR_CONFLICT;
classify(proof_pending) ->
    ?ERR_CONFLICT;
classify(session_not_renewable) ->
    ?ERR_CONFLICT;
classify(conflict) ->
    ?ERR_CONFLICT;
classify(duplicate_occupation) ->
    ?ERR_CONFLICT;
classify({stale_version, _}) ->
    ?ERR_CONFLICT;
classify({cas_mismatch, _}) ->
    ?ERR_CONFLICT;
classify({invalid_transition, _, _}) ->
    ?ERR_CONFLICT;
classify({invalid_transition, _}) ->
    ?ERR_CONFLICT;
classify({not_claimable, _}) ->
    ?ERR_CONFLICT;
classify(session_already_closed) ->
    ?ERR_CONFLICT;
%% CSB-03：widget 会话侧幂等（同一 contact 已有未关闭会话）与 nonce 重放。
classify({session_already_open, _}) ->
    ?ERR_CONFLICT;
classify(replay) ->
    ?ERR_CONFLICT;
classify(already_rated) ->
    ?ERR_CONFLICT;
%% DF-2：过期 upload_ref 与 EB 面同口径（eb_enterprise_http F-LAY-02：上传
%% 引用过期是客户端可重试的冲突语义，此前 widget 面未登记恒 500）。
classify(expired_upload_ref) ->
    ?ERR_CONFLICT;
%% F-LAY-02 同族：换体 PUT 的 hash 裁决失败（eb_asset_app put_verify
%% {hash_mismatch, _, _}，PUT 链路复用 eb_asset_app:put_object）与 EB 面
%% 同口径 409，此前未登记恒 500。
classify({hash_mismatch, _, _}) ->
    ?ERR_CONFLICT;
classify({rating_requires_closed, _}) ->
    ?ERR_CONFLICT;
classify(no_seat_available) ->
    ?ERR_CONFLICT;
classify(seat_at_capacity) ->
    ?ERR_CONFLICT;
classify({assignee_change_requires_offboarding, _}) ->
    ?ERR_CONFLICT;
classify({conversation_exists, _}) ->
    ?ERR_CONFLICT;
%% --- 422：形状合法但取值不成立（缺必填/域值错）---
classify(missing_workspace_id) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify(invalid_workspace_id) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({missing_param, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_param_value, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_argument, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({unexpected_argument, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_session_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_identity_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% F-LAY-01：身份存在但职能不是 customer_service → 形状合法取值不成立（此前 500）。
classify({identity_not_customer_service, _, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_contact_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_rating, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_organization_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({not_session_contact, _, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% CSB-02S D6 补全：访客附件桥接（eb_asset_content 域校验）的取值不成立
%% ——此前未登记被当 500（eb 面有 invalid_* 形状兜底，widget 面无兜底故
%% 显式登记）。缺参在动作表层已是 422 missing_param，此处覆盖值不合法。
classify({invalid_object_hash, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_mime, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_size_bytes, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% C1~C4（contracts-w2）：列表查询参数的取值不成立——显式登记，无兜底。
classify({invalid_before_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_message_order, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify(invalid_message_cursors) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_after_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% CS-BE-07：统计窗口参数的取值不成立（date 非日历日 / tz_offset 越界）。
classify({invalid_date, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_tz_offset, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% D03（IMBOY-TIMEZONE-DECISIONS-V1）：zone 与 tz_offset 同现 = 参数形状
%% 冲突（两个窗口语义不可同真）→ 400 显式报错，不静默择一。
classify(zone_tz_offset_conflict) ->
    ?ERR_BAD_REQUEST;
%% D03：非法 IANA zone（pg_timezone_names 名单外）→ 422 invalid_zone。
classify({invalid_zone, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_limit, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({invalid_status, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({not_session_seat, _, _}) ->
    ?ERR_FORBIDDEN;
%% CS-BE-04：ACK 候选游标非负整数取值不成立（形状由动作表 tsid 裁决，
%% 这里覆盖负值等域值错误——显式登记，无兜底）。
classify({invalid_message_id, _}) ->
    ?ERR_UNPROCESSABLE_ENTITY;
%% CSB-03：installation 未配置 identity key（形状合法但取值不成立——
%% 租户未启用签名身份换绑）。
classify(identity_key_not_configured) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify({cs_journal_projection_lag, _, _}) ->
    ?ERR_SERVICE_UNAVAILABLE;
classify({cs_journal_projection_unavailable, _}) ->
    ?ERR_SERVICE_UNAVAILABLE;
classify({cs_journal_authority_unavailable, _}) ->
    ?ERR_SERVICE_UNAVAILABLE;
classify(Reason) when
    Reason =:= cs_journal_unavailable;
    Reason =:= cs_journal_timeout;
    Reason =:= cs_pg_history_unavailable;
    Reason =:= cs_pg_history_projection_lag;
    Reason =:= cs_send_authority_unavailable;
    Reason =:= cs_response_state_unavailable;
    Reason =:= unsupported_command;
    Reason =:= widget_default_workspace_unavailable;
    Reason =:= revision_precondition_failed;
    Reason =:= partition_sequence_mismatch
->
    ?ERR_SERVICE_UNAVAILABLE;
classify(invalid_page_cursor) ->
    ?ERR_BAD_REQUEST;
classify(invalid_cs_history_range) ->
    ?ERR_UNPROCESSABLE_ENTITY;
classify(cs_history_gap_unverified) ->
    ?ERR_CONFLICT;
classify(Reason) when Reason =:= idempotency_conflict; Reason =:= legacy_idempotency_conflict ->
    ?ERR_CONFLICT;
classify(feature_disabled) ->
    ?ERR_FORBIDDEN;
classify(Reason) when
    Reason =:= invalid_cs_widget_payload; Reason =:= cs_journal_asset_reservation_unavailable
->
    ?ERR_UNPROCESSABLE_ENTITY;
%% --- 500：服务端自身不可用/配置缺失（绝不伪装成 4xx）---
classify(Reason) ->
    case server_side(Reason) of
        true -> ?ERR_INTERNAL_SERVER_ERROR;
        false -> unknown
    end.

%% 服务端侧失败面（审计失败、ID 生成失败、事实源不可用、端口未装配等）。
server_side({forbidden, Inner}) -> server_side(Inner);
server_side({audit_append_failed, _}) -> true;
server_side({id_generation_failed, _}) -> true;
server_side({id_generation_failed, _, _}) -> true;
server_side({facts_unavailable, _}) -> true;
server_side({member_fact_query_failed, _}) -> true;
server_side(auth_assembly_missing) -> true;
%% CSB-03：widget 用例的服务端注入事实缺失（HMAC 材料 / 默认 Workspace /
%% 接待 identity / 断言验证器）与默认 Workspace 解析失败——配置问题，
%% 绝不伪装成 4xx。
server_side({missing_injection, _}) -> true;
server_side(default_workspace_unresolved) -> true;
%% CSB-02R：provisioned 验签材料与 DB 行 digest 不符 = 服务端配置漂移。
server_side(identity_key_digest_mismatch) -> true;
server_side({unimplemented_port, _}) -> true;
server_side({unknown_port, _}) -> true;
server_side({missing_config, _}) -> true;
server_side(clock_unavailable) -> true;
server_side({enterprise_business_feature_not_selected, _}) -> true;
server_side(_Other) -> false.

%% ===================================================================
%% 原因标签（对外可见的稳定文本；丢弃整数与二进制取值）
%% ===================================================================

%% @doc 把错误项编成点分原子路径。**两个特例**（对外契约冻结标签，不回显
%%% 取值/键名）：offboarding 降级对外是 `offboarding_required`；
%%% 客户端申报服务端派生键对外是合同 S3 的 `server_derived_key_rejected`
%%% ——不回显命中键名，避免把服务端派生键集合变成客户端的枚举面。
-spec tag(term()) -> binary().
tag({cs_journal_projection_lag, _, _}) ->
    <<"cs_journal_projection_lag">>;
tag({cs_journal_projection_unavailable, _}) ->
    <<"cs_journal_projection_unavailable">>;
tag({cs_journal_authority_unavailable, _}) ->
    <<"cs_journal_authority_unavailable">>;
tag({assignee_change_requires_offboarding, _}) ->
    <<"offboarding_required">>;
%% CSD-BE-01R（hosted-widget-contract S3 冻结码）：键名不出线（枚举面收口）。
tag({server_derived_key_rejected, _Key}) ->
    <<"server_derived_key_rejected">>;
tag(Reason) ->
    Parts = path(Reason, []),
    case Parts of
        [] -> <<"internal_error">>;
        _ -> iolist_to_binary(lists:join(<<".">>, lists:reverse(Parts)))
    end.

path(Atom, Acc) when is_atom(Atom) -> [atom_to_binary(Atom, utf8) | Acc];
path({Tag, Rest}, Acc) when is_atom(Tag) -> path(Rest, [atom_to_binary(Tag, utf8) | Acc]);
path({Tag, _, _}, Acc) when is_atom(Tag) -> [atom_to_binary(Tag, utf8) | Acc];
path({Tag, _, _, _}, Acc) when is_atom(Tag) -> [atom_to_binary(Tag, utf8) | Acc];
path(_Other, Acc) -> Acc.
