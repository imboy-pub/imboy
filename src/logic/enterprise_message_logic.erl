-module(enterprise_message_logic).

-moduledoc "企业 OA 代发消息业务逻辑（EPGZ-04 INT-09/10）—— 企业托管非 E2EE：direct / Workspace 企业群。".

-export([direct_tx/3, prepare_direct_tx/3, group_tx/4, prepare_group_tx/4]).
-export([push_after_commit/2]).
-export([with_principal_tx/2, fetch_row_id_tx/3]).
%% V3-23 企业频道通道（INT-50）复用判定链：sender 解析 / payload 构造 /
%% 受理收尾（origin + 审计 + webhook 事件同事务）。
%% BE08：build_payload/6 与 finish_accept/8 为 source-aware 形态（Extra 携带
%% system 态 integration_system_id/display_name 快照）；/5、/7 为 App/human
%% 兼容薄壳（Extra=undefined，行为逐字不变）。
-export([
    resolve_sender/3,
    direct_resource_scope/1,
    build_payload/5, build_payload/6,
    finish_accept/7, finish_accept/8
]).

-include("log.hrl").

-define(MAX_CONTENT_BYTES, 4000).
-define(MAX_URL_LEN, 2048).
-define(ORIGIN_KIND, <<"enterprise_application">>).

%%%===================================================================
%%% INT-09 direct
%%%===================================================================

%% @doc OA 代发企业个人消息。
%% Input（atom 键）：
%%   sender_mode        必填 application | human
%%   sender_user_id     human 必填 binary（external 语义）
%%   recipient_user_id  必填 binary（external 语义，同 org 已映射 active Human）
%%   msg_type           必填 text | file
%%   content            msg_type=text 必填 binary 1..4000
%%   object_key         msg_type=file 必填 binary（本 org/app 已 confirm 附件）
%%   as_user_id / actor_user_id —— 出现即拒（INV-5）
%% 返回 {ok, #{msg_id, sender_kind, sender_user_id, origin_kind,
%% origin_application_id, accepted_at}}；失败 {error, {Code, Detail}}。
-spec direct_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
direct_tx(Conn, Ctx, Input) ->
    case prepare_direct_tx(Conn, Ctx, Input) of
        {ok, #{
            sender_kind := SenderKind,
            sender_uid := SenderUid,
            recipient_uid := RecipientUid,
            msg_type := MsgType,
            payload := Payload,
            origin_extra := Extra
        }} ->
            MsgId = next_msg_id(),
            case
                enterprise_message_repo:insert_direct_tx(
                    Conn, MsgId, SenderUid, RecipientUid, MsgType, Payload
                )
            of
                {ok, RowId} ->
                    finish_accept(
                        Conn, Ctx, SenderKind, SenderUid, <<"msg_c2c">>, RowId, MsgId, Extra
                    )
            end;
        {error, _} = Error ->
            Error
    end.

%% Resolve the same PG-authoritative sender, payload and recipient for both
%% the existing transaction and pre-admission before a WAL send.
-spec prepare_direct_tx(any(), map(), map()) -> {ok, map()} | {error, {binary(), term()}}.
prepare_direct_tx(Conn, Ctx, Input) when is_map(Input) ->
    case resolve_sender(Conn, Ctx, Input) of
        {ok, SenderKind, SenderUid, Extra} ->
            case build_payload(Conn, Ctx, Input, SenderKind, SenderUid, Extra) of
                {ok, MsgType, Payload} ->
                    case
                        resolve_active_identity(
                            Conn, Ctx, maps:get(recipient_user_id, Input, undefined)
                        )
                    of
                        {ok, RecipientUid} ->
                            {ok, #{
                                sender_kind => SenderKind,
                                sender_uid => SenderUid,
                                recipient_uid => RecipientUid,
                                msg_type => MsgType,
                                payload => Payload,
                                origin_extra => Extra
                            }};
                        {error, _} = Error ->
                            Error
                    end;
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end;
prepare_direct_tx(_Conn, _Ctx, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

%%%===================================================================
%%% INT-10 group
%%%===================================================================

%% @doc OA 代发 Workspace 企业群消息。
%% 群定位/边界复用 A3：enterprise_group_repo:find_group_in_org_tx（跨 Org/
%% personal 群/disabled/ws archived 统一 resource_not_found）；human sender
%% 必须是群 active 成员（application 模式经 principal，无群成员要求——
%% manifest sender_constraints 的 application 分支）。
-spec group_tx(any(), map(), integer(), map()) -> {ok, map()} | {error, {binary(), term()}}.
group_tx(Conn, Ctx, GroupId, Input) ->
    case prepare_group_tx(Conn, Ctx, GroupId, Input) of
        {ok, #{
            sender_kind := Kind,
            sender_uid := Sender,
            msg_type := Type,
            payload := Payload,
            origin_extra := Extra
        }} ->
            MsgId = next_msg_id(),
            case
                enterprise_message_repo:insert_group_tx(Conn, MsgId, Sender, GroupId, Type, Payload)
            of
                {ok, RowId} ->
                    finish_accept(Conn, Ctx, Kind, Sender, <<"msg_c2g">>, RowId, MsgId, Extra);
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        Error ->
            Error
    end.

%% Resolve enterprise policy and payload before the caller selects the write path.
-spec prepare_group_tx(any(), map(), integer(), map()) ->
    {ok, map()} | {error, {binary(), term()}}.
prepare_group_tx(Conn, Ctx, GroupId, Input) when is_map(Input), is_integer(GroupId), GroupId > 0 ->
    OrgId = maps:get(organization_id, Ctx),
    case resolve_sender(Conn, Ctx, Input) of
        {ok, SenderKind, SenderUid, Extra} ->
            case enterprise_group_repo:find_group_in_org_tx(Conn, OrgId, GroupId) of
                {ok, Group} ->
                    WsId = maps:get(<<"workspace_id">>, Group),
                    %% 群在 archived Workspace 上不可发（与 A3 INT-05/06 的
                    %% ws archived -> resource_not_found 口径一致——
                    %% find_group_in_org_tx 不过滤 ws.status，须单独复核）。
                    case enterprise_group_repo:find_workspace_in_org_tx(Conn, OrgId, WsId) of
                        {ok, #{<<"status">> := <<"active">>}} ->
                            case
                                sender_group_authorized(Conn, SenderKind, SenderUid, WsId, GroupId)
                            of
                                ok ->
                                    prepare_group_payload(
                                        Conn,
                                        Ctx,
                                        Input,
                                        SenderKind,
                                        SenderUid,
                                        GroupId,
                                        WsId,
                                        Extra
                                    );
                                {error, _} = E ->
                                    E
                            end;
                        _ ->
                            {error, {<<"resource_not_found">>, workspace_not_active}}
                    end;
                {error, not_found} ->
                    {error, {<<"resource_not_found">>, group_not_found}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, _} = E ->
            E
    end;
prepare_group_tx(_Conn, _Ctx, _GroupId, _Input) ->
    {error, {<<"invalid_request">>, input_not_map}}.

prepare_group_payload(Conn, Ctx, Input, SenderKind, SenderUid, GroupId, WsId, Extra) ->
    case build_payload(Conn, Ctx, Input, SenderKind, SenderUid, Extra) of
        {ok, MsgType, Payload} ->
            {ok, #{
                sender_kind => SenderKind,
                sender_uid => SenderUid,
                group_id => GroupId,
                workspace_id => WsId,
                msg_type => MsgType,
                payload => Payload,
                origin_extra => Extra
            }};
        Error ->
            Error
    end.

%%%===================================================================
%%% 判定链
%%%===================================================================

%% @doc 触库前静态校验 + scope + sender 解析（application=principal /
%% human=external -> active 内部 uid / system=认证来源系统 + 影子 from_id）。
%% 返回 {ok, Kind, Uid, Extra}：Extra 仅 system 态非 undefined
%% （#{integration_system_id, display_name 快照}）；App/human 恒 undefined。
resolve_sender(Conn, Ctx, Input) ->
    %% BE08（E 表 #4/#5）：detail 原子按 alias 族区分——display 五别名一族
    %% （display_name_aliases）；as_user_id/actor_user_id（INV-5 现行）一族。
    case forbidden_alias(Input) of
        false ->
            resolve_sender_mode(Conn, Ctx, Input);
        display_name_aliases ->
            {error, {<<"invalid_request">>, {forbidden_field, display_name_aliases}}};
        sender_user_id_aliases ->
            {error, {<<"invalid_request">>, {forbidden_field, sender_field_is_sender_user_id_only}}}
    end.

%% INV-5：actor_user_id / as_user_id 一律拒绝（负例钉死）。
%% BE08（R1-b-A 五别名 + A.3 拒绝裁定）：sender_display_name / sender_name /
%% system_name / display_name / system_display_name 三态一视同仁——出现即拒
%% （伪造面关闭；字段不存在强于字段被忽略，R1 §5）。detail 原子
%% display_name_aliases 与 sender_user_id 族区分（E 表 #4/#5）。
%% 返回 alias 分类：display 五别名一族（display_name_aliases）；
%% as_user_id/actor_user_id 一族（sender_user_id_aliases）；false=无禁字段。
forbidden_alias(Input) ->
    case display_alias_present(Input) of
        true ->
            display_name_aliases;
        false ->
            case maps:is_key(as_user_id, Input) orelse maps:is_key(actor_user_id, Input) of
                true -> sender_user_id_aliases;
                false -> false
            end
    end.

display_alias_present(Input) ->
    maps:is_key(sender_display_name, Input) orelse
        maps:is_key(sender_name, Input) orelse
        maps:is_key(system_name, Input) orelse
        maps:is_key(display_name, Input) orelse
        maps:is_key(system_display_name, Input).

%% The resource grant excludes message content and the idempotency key.
%% Keep the same sender-field restrictions for online and cached dispatch.
-spec direct_resource_scope(map()) -> {ok, tuple()} | {error, invalid_request}.
direct_resource_scope(
    #{sender_mode := Mode, recipient_user_id := Recipient, msg_type := Type} = Input
) when
    is_binary(Recipient), byte_size(Recipient) > 0
->
    case {forbidden_alias(Input), maps:find(sender_user_id, Input), payload_scope(Type, Input)} of
        {false, {ok, Sender}, {ok, Scope}} when
            Mode =:= <<"human">>,
            is_binary(Sender),
            byte_size(Sender) > 0
        ->
            {ok, {Mode, Sender, Recipient, Scope}};
        {false, error, {ok, Scope}} when Mode =:= <<"application">>; Mode =:= <<"system">> ->
            {ok, {Mode, undefined, Recipient, Scope}};
        _ ->
            {error, invalid_request}
    end;
direct_resource_scope(_) ->
    {error, invalid_request}.

payload_scope(Type, _) when
    Type =:= <<"text">>; Type =:= <<"link_card">>; Type =:= <<"business_action_card">>
->
    {ok, inline};
payload_scope(Type, #{object_key := ObjectKey}) when
    (Type =:= <<"image">> orelse Type =:= <<"file">>),
    is_binary(ObjectKey),
    byte_size(ObjectKey) > 0
->
    {ok, {asset, ObjectKey}};
payload_scope(_, _) ->
    {error, invalid_request}.

resolve_sender_mode(Conn, Ctx, Input) ->
    case maps:get(sender_mode, Input, undefined) of
        <<"application">> ->
            %% BE08（R1-b-B 合同变更点）：application 态 sender_user_id 由
            %% 「忽略」收紧为「拒绝」（现行 application 分支无任何读取点，
            %% 收紧零回归——既有 App 回归腿验证）。
            case maps:is_key(sender_user_id, Input) of
                true ->
                    {error,
                        {<<"invalid_request">>,
                            {forbidden_field, sender_field_is_sender_user_id_only}}};
                false ->
                    case application_sender(Conn, Ctx) of
                        {ok, Kind, Uid} -> {ok, Kind, Uid, undefined};
                        {error, _} = Error -> Error
                    end
            end;
        <<"human">> ->
            case maps:get(sender_user_id, Input, undefined) of
                SenderExt when is_binary(SenderExt), SenderExt =/= <<>> ->
                    %% BE07：human 代发解析按认证来源作用域（BE08
                    %% resolve_active_identity 同款分派——App (org, app) 逐字
                    %% 不变；ibs_ (org, integration_system_id) 本系统映射；
                    %% resolve_active_human+active_human_fact 四重校验逐字
                    %% 保持——离职/停用/解绑/非成员一律 identity_not_mapped
                    %% 或 boundary 拒绝，NEG-14/15/16）。
                    case resolve_active_identity(Conn, Ctx, SenderExt) of
                        {ok, Uid} -> {ok, <<"human">>, Uid, undefined};
                        {error, _} = Error -> Error
                    end;
                _ ->
                    {error, {<<"invalid_request">>, sender_user_id_required}}
            end;
        <<"system">> ->
            system_sender(Conn, Ctx, Input);
        _ ->
            {error, {<<"invalid_request">>, invalid_sender_mode}}
    end.

%% application 模式：principal 由 handler 预取放入 Ctx（无绑定时
%% invalid_request fail-closed——以 Application 名义发消息必须有可展示
%% 的内部主体；plan-gz §4.3「内部可绑定可信 service-principal user」）。
application_sender(Conn, Ctx) ->
    Principal = maps:get(principal_user_id, Ctx, undefined),
    case is_integer(Principal) andalso Principal > 0 of
        true ->
            case enterprise_message_repo:find_active_principal_tx(Conn, Principal) of
                {ok, Principal} ->
                    {ok, <<"application">>, Principal};
                {error, not_found} ->
                    {error, {<<"invalid_request">>, application_principal_inactive}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        false ->
            {error, {<<"invalid_request">>, application_principal_required}}
    end.

%% BE08 system 模式（ADR-05：发送者=认证后的来源系统，展示名恒取系统注册
%% 受控配置，请求体永不采信）：
%%   1. 身份 fail-closed：Ctx 必须是 BE03 认证层解析的 ibs_ 来源系统
%%      （source_kind=integration_system + source_id）。ib_int_ 凭证误用
%%      system 态 / 缺系统身份 → system_source_required（route domain 翻转后
%%      App 凭证可进路由，由本判定收口——route_domain_allows 是服务端产物
%%      纪律，请求字段永不影响该门）。
%%   2. sender_user_id 禁止（system 态零 Human 字段，出现即拒）。
%%   3. 发送事务内复核 status='active'（禁用系统即拒 system_not_active，镜像
%%      application_principal_inactive；谓词措辞以 DDL 枚举 'active' 为准），
%%      展示名取注册 display_name（NOT NULL CHECK 1..256，「未配置」不可达）。
%%   4. from_id = 影子服务账号 uid（OPEN-1 案 a：BE02 注册链铸造
%%      account_type=3 不可登录 service account；此处幂等 ensure，零消息表
%%      schema 改动）。
-spec system_sender(any(), map(), map()) ->
    {ok, binary(), integer(), #{integration_system_id := integer(), display_name := binary()}}
    | {error, {binary(), term()}}.
system_sender(Conn, Ctx, Input) ->
    case
        maps:get(source_kind, Ctx, application) =:= integration_system andalso
            is_integer(maps:get(source_id, Ctx, undefined))
    of
        false ->
            {error, {<<"invalid_request">>, system_source_required}};
        true ->
            case maps:is_key(sender_user_id, Input) of
                true ->
                    {error,
                        {<<"invalid_request">>,
                            {forbidden_field, sender_field_is_sender_user_id_only}}};
                false ->
                    SystemId = maps:get(source_id, Ctx),
                    case enterprise_integration_system_repo:find_by_id_tx(Conn, SystemId) of
                        {ok, #{<<"status">> := <<"active">>, <<"display_name">> := DisplayName}} ->
                            case
                                enterprise_integration_ops:ensure_shadow_account_tx(
                                    Conn, SystemId
                                )
                            of
                                {ok, ShadowUid} ->
                                    {ok, <<"system">>, ShadowUid, #{
                                        integration_system_id => SystemId,
                                        display_name => DisplayName
                                    }};
                                {error, Reason} ->
                                    {error, {<<"internal_error">>, Reason}}
                            end;
                        {ok, _Inactive} ->
                            {error, {<<"invalid_request">>, system_not_active}};
                        {error, not_found} ->
                            {error, {<<"invalid_request">>, system_source_required}};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end
            end
    end.

%%%===================================================================
%%% 解析与边界
%%%===================================================================

%% @doc active Human 运行时校验（mapping active + member active + Human +
%% user 正常）。判定字段与 trg_enterprise_external_identity_member_guard
%% 同源；跨 org 的 external 不在本 (org, app) mapping 内 -> identity_not_mapped。
-spec resolve_active_human(any(), map(), binary()) ->
    {ok, integer()} | {error, {binary(), term()}}.
resolve_active_human(Conn, Ctx, ExternalUserId) when
    is_binary(ExternalUserId), ExternalUserId =/= <<>>
->
    OrgId = maps:get(organization_id, Ctx),
    AppId = maps:get(application_id, Ctx),
    case enterprise_external_identity_repo:resolve_tx(Conn, OrgId, AppId, [ExternalUserId]) of
        {ok, [#{<<"user_id">> := Uid} | _]} ->
            case active_human_fact(Conn, OrgId, Uid) of
                ok -> {ok, Uid};
                {error, Detail} -> {error, {<<"identity_not_mapped">>, Detail}}
            end;
        {ok, []} ->
            {error, {<<"identity_not_mapped">>, {unmapped, ExternalUserId}}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end;
resolve_active_human(_Conn, _Ctx, _ExternalUserId) ->
    {error, {<<"invalid_request">>, invalid_external_user_id}}.

%% BE08（surgery A.2 :207 改法 + OPEN-8 推荐案）：收件人解析按认证来源作用域。
%% system 态 =（org, integration_system_id）本系统映射（伪造他来源员工不可达，
%% ADR-04 键含 source 维）；application/human 态 =（org, application_id）现行
%% 逐字。active Human 判定（active_human_fact：member active + account_type=0
%% + user 正常）两侧共用——影子服务账号（account_type=3）据此天然不可作收件人。
-spec resolve_active_identity(any(), map(), binary()) ->
    {ok, integer()} | {error, {binary(), term()}}.
resolve_active_identity(Conn, Ctx, ExternalUserId) ->
    case maps:get(source_kind, Ctx, application) of
        integration_system ->
            OrgId = maps:get(organization_id, Ctx),
            SystemId = maps:get(source_id, Ctx),
            case
                enterprise_external_identity_repo:resolve_system_tx(
                    Conn, OrgId, SystemId, [ExternalUserId]
                )
            of
                {ok, [#{<<"user_id">> := Uid} | _]} ->
                    case active_human_fact(Conn, OrgId, Uid) of
                        ok -> {ok, Uid};
                        {error, Detail} -> {error, {<<"identity_not_mapped">>, Detail}}
                    end;
                {ok, []} ->
                    {error, {<<"identity_not_mapped">>, {unmapped, ExternalUserId}}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        _ ->
            resolve_active_human(Conn, Ctx, ExternalUserId)
    end.

active_human_fact(Conn, OrgId, Uid) ->
    case enterprise_org_member_repo:find_membership_with_user_tx(Conn, OrgId, Uid) of
        {ok, #{
            <<"member_status">> := <<"active">>,
            <<"account_type">> := 0,
            <<"user_status">> := 1
        }} ->
            ok;
        {ok, Facts} ->
            {error, {not_active_human, Facts}};
        {error, not_found} ->
            {error, {not_org_member, Uid}};
        {error, Reason} ->
            {error, Reason}
    end.

%% human sender：群消息还须是目标 Workspace 权限下的群 active 成员
%% （群成员 ⊆ Workspace 成员，A3 选型 4）。
sender_group_authorized(_Conn, <<"application">>, _SenderUid, _WsId, _GroupId) ->
    ok;
%% BE08（BE08-OPEN-2 缺省语义 = fail-closed）：system 态群/频道目标范围白名单
%% 的配置面（存放位置/配置端点）仍为 INT01 开放点（int01-freeze-checklist b2
%% OPEN-2 行，建议值「白名单空=拒 + 挂系统级 + GI 族只读投影」）。配置面未落
%% 地前等价于白名单恒空集——按该缺省语义显式拒绝，码走既有稳定码
%% organization_boundary_violation + detail 原子 system_group_scope_denied
%% （「既有稳定码 + detail 表达」纪律，E 表 #8 的最小膨胀形态；INT01 定名
%% 独立稳定码时仅需改本 detail）。拒绝路径不产生任何写行。
sender_group_authorized(_Conn, <<"system">>, _SenderUid, _WsId, _GroupId) ->
    {error, {<<"organization_boundary_violation">>, system_group_scope_denied}};
sender_group_authorized(Conn, <<"human">>, SenderUid, WsId, GroupId) ->
    case enterprise_group_repo:non_ws_member_uids_tx(Conn, WsId, [SenderUid]) of
        {ok, []} ->
            case enterprise_group_repo:group_member_status_tx(Conn, GroupId, SenderUid) of
                {ok, #{<<"status">> := 1}} ->
                    ok;
                {ok, _} ->
                    {error, {<<"organization_boundary_violation">>, sender_not_group_member}};
                {error, not_found} ->
                    {error, {<<"organization_boundary_violation">>, sender_not_group_member}}
            end;
        {ok, [_]} ->
            {error,
                {<<"organization_boundary_violation">>, {sender_not_workspace_member, SenderUid}}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%%%===================================================================
%%% payload / 落库 / 审计 / 事件
%%%===================================================================

%% @doc 构造 payload 子对象（msg_c2c/msg_c2g/msg_channel payload 列形态）。
%% text：content/text + origin；file：file{object_key,name,size,mime_type}
%% + origin（附件字段来自服务端 attachment 行——confirm 后的 file 才能引用，
%% 未 confirm / 跨 org/app 的一律 resource_not_found，不泄露存在性）。
%% V3-23 白名单扩展（SPEC §5 A1/A2，wire 值与 flutter B5
%% message_type_constants.dart 对齐）：
%%   image               —— 复用 file 分支的已 confirm 附件元数据；
%%   link_card           —— title/url 必填（url 带 host ≤2048），description/thumb 可选；
%%   business_action_card —— title/action_type 必填，url/description/thumb/
%%                           action_params 可选（action_params 须 object）。
%% App/human 兼容薄壳（Extra=undefined；既有调用方与本模块内部链零语义变化）。
build_payload(Conn, Ctx, Input, SenderKind, SenderUid) ->
    build_payload(Conn, Ctx, Input, SenderKind, SenderUid, undefined).

build_payload(Conn, Ctx, Input, SenderKind, SenderUid, Extra) ->
    case maps:get(msg_type, Input, undefined) of
        <<"text">> ->
            Content = maps:get(content, Input, undefined),
            case
                is_binary(Content) andalso byte_size(Content) > 0 andalso
                    byte_size(Content) =< ?MAX_CONTENT_BYTES
            of
                true ->
                    Payload = #{
                        <<"content">> => Content,
                        <<"text">> => Content,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, <<"text">>, Payload};
                false ->
                    {error, {<<"invalid_request">>, invalid_content}}
            end;
        <<"file">> ->
            with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, <<"file">>, Extra);
        <<"image">> ->
            with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, <<"image">>, Extra);
        <<"link_card">> ->
            build_link_card(Ctx, Input, SenderKind, SenderUid, Extra);
        <<"business_action_card">> ->
            build_business_action_card(Ctx, Input, SenderKind, SenderUid, Extra);
        _ ->
            {error, {<<"invalid_request">>, invalid_msg_type}}
    end.

%% BE08（surgery A.2 :309 改法，F-6）：附件定位按认证来源作用域分支。
%% system 模式附件必须由**同一来源系统** confirm（防跨来源资源引用）；
%% 失败语义两分支同形（not_found → resource_not_found，不泄露存在性）。
-spec find_confirmed_source_tx(any(), map(), integer(), integer(), binary()) ->
    {ok, map()} | {error, not_found}.
find_confirmed_source_tx(Conn, Ctx, OrgId, AppId, ObjectKey) ->
    case maps:get(source_kind, Ctx, application) of
        integration_system ->
            enterprise_asset_repo:find_confirmed_system_tx(
                Conn, OrgId, maps:get(source_id, Ctx), ObjectKey
            );
        _ ->
            enterprise_asset_repo:find_confirmed_tx(Conn, OrgId, AppId, ObjectKey)
    end.

with_confirmed_attachment(Conn, Ctx, Input, SenderKind, SenderUid, Key, Extra) ->
    ObjectKey = maps:get(object_key, Input, undefined),
    case is_binary(ObjectKey) andalso ObjectKey =/= <<>> of
        true ->
            OrgId = maps:get(organization_id, Ctx),
            AppId = maps:get(application_id, Ctx),
            %% RUN01-CI-SYNC B1-W18：来源作用域分支在本模块本地包装
            %% find_confirmed_source_tx/5（BE08 A.2；上接 repo 的
            %% find_confirmed_system_tx/4 与 find_confirmed_tx/4）。
            %% 误写远程模块限定导致 xref undefined call +
            %% dialyzer missing-or-unexported-function 告警
            %% （CI run 47486313824），改回本地包装调用。
            case find_confirmed_source_tx(Conn, Ctx, OrgId, AppId, ObjectKey) of
                {ok, Att} ->
                    Att0 = #{
                        <<"file_id">> => maps:get(<<"id">>, Att),
                        <<"object_key">> => ObjectKey,
                        <<"name">> => maps:get(<<"name">>, Att, <<>>),
                        <<"size">> => maps:get(<<"size">>, Att, 0),
                        <<"mime_type">> => maps:get(<<"mime_type">>, Att, <<>>)
                    },
                    %% image 的宽高可选透传（整数>0 才携带；不回显非法值）
                    Att1 =
                        case Key of
                            <<"image">> ->
                                maps:merge(
                                    Att0,
                                    maps:from_list(
                                        [
                                            {K, V}
                                         || {K, V} <-
                                                [
                                                    {<<"width">>,
                                                        maps:get(width, Input, undefined)},
                                                    {<<"height">>,
                                                        maps:get(height, Input, undefined)}
                                                ],
                                            is_integer(V),
                                            V > 0
                                        ]
                                    )
                                );
                            _ ->
                                Att0
                        end,
                    Payload = #{
                        Key => Att1,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, Key, Payload};
                {error, not_found} ->
                    {error, {<<"resource_not_found">>, file_not_confirmed}}
            end;
        false ->
            {error, {<<"invalid_request">>, object_key_required}}
    end.

%% 链接卡片：title 1..200；url 必填带 host ≤2048；description/thumb 可选。
build_link_card(Ctx, Input, SenderKind, SenderUid, Extra) ->
    case card_text(Input, title, <<"title">>, 200) of
        {ok, Title} ->
            case required_url(Input, url) of
                {ok, Url} ->
                    Card0 = #{<<"title">> => Title, <<"url">> => Url},
                    Card1 = optional_text(Card0, description, Input, <<"description">>, 2000),
                    Card2 = optional_url(Card1, thumb, Input, <<"thumb">>),
                    Payload = #{
                        <<"link_card">> => Card2,
                        <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
                    },
                    {ok, <<"link_card">>, Payload};
                {error, _} = E ->
                    E
            end;
        {error, _} = E ->
            E
    end.

%% 业务操作卡片：title/action_type 必填；url/description/thumb 可选；
%% action_params 可选 object（序列化 ≤ MAX_CONTENT_BYTES）。
build_business_action_card(Ctx, Input, SenderKind, SenderUid, Extra) ->
    case card_text(Input, title, <<"title">>, 200) of
        {ok, Title} ->
            case card_text(Input, action_type, <<"action_type">>, 100) of
                {ok, ActionType} ->
                    Card0 = #{
                        <<"title">> => Title,
                        <<"action_type">> => ActionType
                    },
                    case optional_url(Input, url) of
                        {ok, Url} ->
                            finish_business_action_card(
                                Ctx, Input, SenderKind, SenderUid, Card0#{<<"url">> => Url}, Extra
                            );
                        undefined ->
                            finish_business_action_card(
                                Ctx, Input, SenderKind, SenderUid, Card0, Extra
                            );
                        {error, _} = E ->
                            E
                    end;
                {error, _} = E ->
                    E
            end;
        {error, _} = E ->
            E
    end.

finish_business_action_card(Ctx, Input, SenderKind, SenderUid, Card1, Extra) ->
    Card2 = optional_text(Card1, description, Input, <<"description">>, 2000),
    Card3 = optional_url(Card2, thumb, Input, <<"thumb">>),
    case action_params(Input) of
        {ok, undefined} ->
            Payload = #{
                <<"business_action_card">> => Card3,
                <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
            },
            {ok, <<"business_action_card">>, Payload};
        {ok, Params} ->
            Payload = #{
                <<"business_action_card">> => Card3#{<<"action_params">> => Params},
                <<"origin">> => origin(Ctx, SenderKind, SenderUid, Extra)
            },
            {ok, <<"business_action_card">>, Payload};
        {error, Detail} ->
            {error, {<<"invalid_request">>, Detail}}
    end.

card_text(Input, Key, Bin, MaxLen) ->
    V = maps:get(Key, Input, undefined),
    case is_binary(V) andalso byte_size(V) > 0 andalso byte_size(V) =< MaxLen of
        true -> {ok, V};
        false -> {error, {<<"invalid_request">>, {invalid_field, Bin}}}
    end.

optional_text(Card, Key, Input, Bin, MaxLen) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< MaxLen ->
            Card#{Bin => V};
        _ ->
            %% 可选键：缺省或形状非法一律「不带」（不写垃圾值进 payload；
            %% 必填键才走硬失败）
            Card
    end.

required_url(Input, Key) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V) ->
            case valid_url(V) of
                ok -> {ok, V};
                {error, _} = E -> E
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

optional_url(Card, Key, Input, Bin) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< ?MAX_URL_LEN ->
            case valid_url(V) of
                ok -> Card#{Bin => V};
                _ -> Card
            end;
        _ ->
            Card
    end.

optional_url(Input, Key) ->
    case maps:get(Key, Input, undefined) of
        undefined ->
            undefined;
        V when is_binary(V), byte_size(V) > 0, byte_size(V) =< ?MAX_URL_LEN ->
            case valid_url(V) of
                ok -> {ok, V};
                {error, _} = E -> E
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

action_params(Input) ->
    case maps:get(action_params, Input, undefined) of
        undefined ->
            {ok, undefined};
        V when is_map(V) ->
            try
                Encoded = jsone:encode(V),
                case byte_size(Encoded) =< ?MAX_CONTENT_BYTES of
                    true -> {ok, V};
                    false -> {error, action_params_too_large}
                end
            catch
                _:_ -> {error, invalid_action_params}
            end;
        _ ->
            {error, invalid_action_params}
    end.

%% url 校验（SPEC §5 A2：带 host ≤2048，上限口径同 project_channel_logic
%% ?MAX_URL_LEN=2048）：scheme ∈ http|https 且 host 非空。
valid_url(Url) ->
    case binary:split(Url, <<"://">>) of
        [Scheme, Rest] when Scheme =:= <<"http">>; Scheme =:= <<"https">> ->
            case host_of(Rest) =/= <<>> of
                true -> ok;
                false -> {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
            end;
        _ ->
            {error, {<<"invalid_request">>, {invalid_field, <<"url">>}}}
    end.

host_of(Rest) ->
    case binary:split(Rest, <<"/">>) of
        [HostOnly] -> HostOnly;
        [Host, _Path] -> Host;
        _ -> <<>>
    end.

%% App/human 兼容薄壳（Extra=undefined；App wire 逐字节不变）。
origin(Ctx, SenderKind, SenderUid) ->
    origin(Ctx, SenderKind, SenderUid, undefined).

%% BE08 wire origin（contract draft §C.1，FL04 对齐）：
%%   system 态 = {kind=integration_system, integration_system_id,
%%                sender_kind=system, system_display_name=注册值快照}
%%   —— 无 application_id 键、无 sender_user_id 键（键不存在强于键为 null，
%%   与 A.3 拒绝纪律同构；FL04 SystemMessageOrigin.isWellFormed 同义）。
%%   application/human 态逐字节不变（kind=enterprise_application）。
%% system_display_name 是服务端发送事务内取的注册受控值快照（system_sender
%% 读取），调用方不可逐请求伪造（ADR-05 纪律）。
%% BE07：ibs_ 域 Human 代发 wire origin（ADR-05 human 语义 + 来源归属——
%% 消息行 from_id=该 Human；origin 行 sender_kind=human + integration_system_id；
%% 无 application_id 键。FL04 对该组合现渲染 fail-closed（合同 §C.2 前向
%% 防御解析保留），扩展归 FL04 收尾卡。
origin(#{source_kind := integration_system, source_id := SysId}, <<"human">>, SenderUid, _Extra) ->
    #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => SysId,
        <<"sender_kind">> => <<"human">>,
        <<"sender_user_id">> => SenderUid
    };
origin(_Ctx, <<"system">>, _SenderUid, Extra) when is_map(Extra) ->
    #{
        <<"kind">> => <<"integration_system">>,
        <<"integration_system_id">> => maps:get(integration_system_id, Extra),
        <<"sender_kind">> => <<"system">>,
        <<"system_display_name">> => maps:get(display_name, Extra)
    };
origin(Ctx, SenderKind, SenderUid, _Extra) ->
    AppId = maps:get(application_id, Ctx),
    Base = #{
        <<"kind">> => ?ORIGIN_KIND,
        <<"application_id">> => AppId,
        <<"sender_kind">> => SenderKind
    },
    case SenderKind of
        <<"human">> when is_integer(SenderUid) ->
            Base#{<<"sender_user_id">> => SenderUid};
        _ ->
            Base
    end.

%% App/human 兼容薄壳（Extra=undefined；既有调用方零语义变化）。
finish_accept(Conn, Ctx, SenderKind, SenderUid, ResourceType, RowId, MsgId) ->
    finish_accept(Conn, Ctx, SenderKind, SenderUid, ResourceType, RowId, MsgId, undefined).

%% BE08 source-aware 受理收尾：
%%   * application/human 路径逐字不变（insert_tx/8 + 审计七字段 + bump）；
%%   * system 路径走 insert_system_tx（origin_kind='integration_system'，
%%     application_id NULL，sender_user_id 恒 NULL——ck_emo_origin_identity /
%%     ck_emo_system_no_uid 双钉）；审计 Detail 增 integration_system_id 与
%%     display_name（发送时刻注册值快照，PRD §6.5「哪个系统」口径），App 键
%%     origin_application_id 置 null；usage bump_tx 显式跳过（App 作用域计数，
%%     system 态 AppId 参数不得取自 system Ctx——F-5；来源级用量归 BE11/BE12）；
%%     webhook accepted 事件 emit 本卡对 system 态不触发（emit 侧泛化归
%%     BE09/BE11——finish_audit 共同编辑区时序约束，卡面边界）。
finish_accept(Conn, Ctx, SenderKind, SenderUid, ResourceType, RowId, MsgId, Extra) ->
    OrgId = maps:get(organization_id, Ctx),
    Kind = conversation_kind(ResourceType),
    %% 来源维度（BE07）：human 分支按认证域分派（App human 走现行 App 腿
    %% 逐字节不变；ibs_ human 走 integration_system origin 腿）。
    SourceKind = maps:get(source_kind, Ctx, application),
    case {SenderKind, SourceKind} of
        {<<"human">>, integration_system} ->
            %% BE07：ibs_ 域 Human 代发受理收尾——origin 行 human+integration_
            %% system（sender_user_id=解析 Human）；审计 Detail 双键+resolved
            %% human_user_id+actor=该 Human；usage bump 跳过（FP-05-4 App
            %% 专属计量表裁定，与 system 同）；emit 侧仍归 BE09/BE11。
            SystemId = maps:get(source_id, Ctx),
            case
                enterprise_message_origin_repo:insert_human_system_tx(
                    Conn,
                    Kind,
                    OrgId,
                    SystemId,
                    human,
                    SenderUid,
                    RowId,
                    MsgId
                )
            of
                {ok, _OriginRow} ->
                    finish_audit_human_system(
                        Conn, Ctx, SenderUid, ResourceType, RowId, MsgId, OrgId, SystemId
                    );
                {error, Reason} ->
                    {error, {<<"internal_error">>, {message_origin, Reason}}}
            end;
        {<<"system">>, _} when is_map(Extra) ->
            SystemId = maps:get(integration_system_id, Extra),
            case
                enterprise_message_origin_repo:insert_system_tx(
                    Conn,
                    Kind,
                    OrgId,
                    SystemId,
                    system,
                    undefined,
                    RowId,
                    MsgId
                )
            of
                {ok, _OriginRow} ->
                    finish_system_audit(
                        Conn, Ctx, ResourceType, RowId, MsgId, OrgId, SystemId, Extra
                    );
                {error, Reason} ->
                    {error, {<<"internal_error">>, {message_origin, Reason}}}
            end;
        _ ->
            AppId = maps:get(application_id, Ctx),
            Principal = maps:get(principal_user_id, Ctx, null),
            %% FULL-02：origin 一等账本与消息行**同事务**写入（消息主体与 origin 原子；
            %% application_id 恒非空、human sender 必带 sender_user_id、non_e2ee 恒真——
            %% 三者由 migration 00000140 的 CHECK 声明式强制）。
            case
                enterprise_message_origin_repo:insert_tx(
                    Conn,
                    Kind,
                    OrgId,
                    AppId,
                    sender_kind_atom(SenderKind),
                    origin_sender_uid(SenderKind, SenderUid),
                    RowId,
                    MsgId
                )
            of
                {ok, _OriginRow} ->
                    finish_audit(
                        Conn,
                        Ctx,
                        SenderKind,
                        SenderUid,
                        ResourceType,
                        RowId,
                        MsgId,
                        OrgId,
                        AppId,
                        Principal
                    );
                {error, Reason} ->
                    {error, {<<"internal_error">>, {message_origin, Reason}}}
            end
    end.

%% BE08 system 态审计与受理回执（contract draft §B.2/§B.3）：
%% Detail 七字段口径的 system 形态 + integration_system_id + display_name 快照；
%% actor_user_id=>null（system 无 principal）；bump 跳过；响应新增
%% integration_system_id 键（OPEN-4 推荐案：对称 origin_application_id，
%% HTTP 面自证来源；display 名永不进响应——R1 §5）。
finish_system_audit(Conn, Ctx, ResourceType, RowId, MsgId, OrgId, SystemId, Extra) ->
    DisplayName = maps:get(display_name, Extra),
    Detail = #{
        <<"msg_id">> => MsgId,
        <<"origin_kind">> => <<"integration_system">>,
        <<"origin_application_id">> => null,
        <<"integration_system_id">> => SystemId,
        <<"display_name">> => DisplayName,
        <<"sender_kind">> => <<"system">>,
        <<"sender_user_id">> => null,
        <<"resource_type">> => ResourceType,
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_message_repo:insert_audit_tx(
            Conn,
            OrgId,
            #{
                resource_type => ResourceType,
                resource_id => RowId,
                action => <<"message.enterprise.accepted">>,
                actor_user_id => null
            },
            Detail
        )
    of
        {ok, _AuditId} ->
            %% emit 侧（message.enterprise.accepted webhook）system 轨归
            %% BE09/BE11（finish_audit 共同编辑区时序：BE08 只落 origin/source）。
            {ok, #{
                <<"msg_id">> => MsgId,
                <<"webhook_resource_id">> => RowId,
                <<"sender_kind">> => <<"system">>,
                <<"sender_user_id">> => null,
                <<"origin_kind">> => <<"integration_system">>,
                <<"origin_application_id">> => null,
                <<"integration_system_id">> => SystemId,
                <<"accepted_at">> => erlang:system_time(millisecond)
            }};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

-spec conversation_kind(binary()) -> direct | group | channel.
conversation_kind(<<"msg_c2c">>) -> direct;
conversation_kind(<<"msg_c2g">>) -> group;
%% V3-23 企业频道（INT-50）：origin 账本 conversation_kind 扩 'channel'
%% （migration 00000241 前向扩展 ck_emo_conversation 取值）。
conversation_kind(<<"msg_channel">>) -> channel;
conversation_kind(_Other) -> direct.

-spec sender_kind_atom(binary()) -> application | human | system.
sender_kind_atom(<<"human">>) -> human;
sender_kind_atom(<<"system">>) -> system;
sender_kind_atom(_Other) -> application.

%% origin 账本的 sender_user_id 只在 human 模式写入（application 模式的
%% from_id 是 principal，但那是消息主体字段，不是 Human sender 痕迹；
%% DB CHECK `(sender_kind='human') = (sender_user_id IS NOT NULL)` 强制二者一致）。
-spec origin_sender_uid(binary(), term()) -> undefined | integer().
origin_sender_uid(<<"human">>, Uid) when is_integer(Uid) -> Uid;
%% system 行 sender_user_id 恒 NULL（ck_emo_human_sender + ck_emo_system_no_uid）。
origin_sender_uid(<<"system">>, _Uid) -> undefined;
origin_sender_uid(_Kind, _Uid) -> undefined.

-spec finish_audit(
    any(),
    map(),
    binary(),
    integer(),
    binary(),
    integer(),
    binary(),
    integer(),
    integer(),
    term()
) ->
    {ok, map()} | {error, {binary(), term()}}.
finish_audit(
    Conn, Ctx, SenderKind, SenderUid, ResourceType, RowId, MsgId, OrgId, AppId, Principal
) ->
    Detail = #{
        <<"msg_id">> => MsgId,
        <<"origin_kind">> => ?ORIGIN_KIND,
        <<"origin_application_id">> => AppId,
        <<"sender_kind">> => SenderKind,
        <<"sender_user_id">> => SenderUid,
        <<"resource_type">> => ResourceType,
        %% INT-BE-03 七字段口径补齐：correlation（Idempotency-Key 或请求级
        %% 随机串，middleware 注入 ctx；直调 logic 的测试无该键 → null）。
        <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
    },
    case
        enterprise_message_repo:insert_audit_tx(
            Conn,
            OrgId,
            #{
                resource_type => ResourceType,
                resource_id => RowId,
                action => <<"message.enterprise.accepted">>,
                actor_user_id => Principal
            },
            Detail
        )
    of
        {ok, _AuditId} ->
            %% message.enterprise.accepted 事件与消息同事务原子。
            _ = enterprise_webhook_logic:emit_event_tx(
                Conn,
                Ctx,
                <<"message.enterprise.accepted">>,
                #{resource_type => ResourceType, resource_id => RowId}
            ),
            _ = enterprise_application_usage_repo:bump_tx(
                Conn, OrgId, AppId, <<"message.accepted">>
            ),
            {ok, #{
                <<"msg_id">> => MsgId,
                %% v1.1.1 纯追加：webhook 关联键＝message.enterprise.accepted/failed
                %% 事件 resource.id 的同源值（消息表行 ID，与 msg_id 是两个标识符），
                %% 集成方以此把回调关联回发起响应（信封无 correlation_id 的补位）。
                <<"webhook_resource_id">> => RowId,
                <<"sender_kind">> => SenderKind,
                <<"sender_user_id">> => SenderUid,
                <<"origin_kind">> => ?ORIGIN_KIND,
                <<"origin_application_id">> => AppId,
                <<"accepted_at">> => erlang:system_time(millisecond)
            }};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%% BE07 ibs_ Human 代发审计与受理回执（PREP-11 §B.2/§B.3 human 列 + 来源
%% 归因）：Detail 七字段口径的 ibs_ human 形态 + BE12 source 双键 + integration_
%% system_id + resolved human_user_id；actor_user_id=该 Human（代发主体即
%% 解析后的内部 Human，非 principal）；usage bump 跳过（FP-05-4 usage 行
%% 裁定：App 专属计量表，ibs_ 以审计事件为准——与 BE08 system 同裁定）；
%% webhook emit 侧归 BE09/BE11（共同编辑区时序）。
finish_audit_human_system(Conn, Ctx, HumanUid, ResourceType, RowId, MsgId, OrgId, SystemId) ->
    Detail =
        #{
            <<"msg_id">> => MsgId,
            <<"origin_kind">> => <<"integration_system">>,
            <<"origin_application_id">> => null,
            <<"integration_system_id">> => SystemId,
            <<"sender_kind">> => <<"human">>,
            <<"sender_user_id">> => HumanUid,
            <<"resolved_human_user_id">> => HumanUid,
            <<"resource_type">> => ResourceType,
            <<"correlation_id">> => maps:get(correlation_id, Ctx, null)
        },
    case
        enterprise_message_repo:insert_audit_tx(
            Conn,
            OrgId,
            #{
                resource_type => ResourceType,
                resource_id => RowId,
                action => <<"message.enterprise.accepted">>,
                actor_user_id => HumanUid
            },
            maps:merge(Detail, enterprise_internal_auth:audit_detail(Ctx))
        )
    of
        {ok, _AuditId} ->
            {ok, #{
                <<"msg_id">> => MsgId,
                <<"webhook_resource_id">> => RowId,
                <<"sender_kind">> => <<"human">>,
                <<"sender_user_id">> => HumanUid,
                <<"origin_kind">> => <<"integration_system">>,
                <<"origin_application_id">> => null,
                <<"integration_system_id">> => SystemId,
                <<"accepted_at">> => erlang:system_time(millisecond)
            }};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

%%%===================================================================
%%% 提交后离线推送（FULL-07）
%%%===================================================================
%%
%% 增量根因（A0 已核实）：本模块此前**没有任何 push 调用**——`msg_c2c_logic`
%% 与 `msg_c2g_logic` 都有离线推送入口，企业托管消息（INT-09/10）没有。后果是
%% OA 代发消息发给离线用户时完全不推送，企业内部平台的核心通知链是断的。
%%
%% 位置约束（**必须在消息事务 COMMIT 之后**）：
%%   * 推送是不可撤销的外部副作用（FCM/APNs/JPush 第三方通道），事务内触发
%%     会在 rollback 时产生「消息不存在但已推送」的幽灵通知；
%%   * 幂等 replay 分支（`{ok, replay, ...}`）**不**经过本函数，因此同一条
%%     消息不会因客户端重放而二次推送；
%%   * 与 `enterprise_friend_request_handler:notify_after_commit/3` 同款先例
%%     （提交后独立事务 + 失败只记日志，不影响已提交的消息结果）。
%%
%% 收件人真源 = **已提交的消息行**（不重新解析 external id）：
%%   direct: msg_c2c.to_id
%%   group : msg_c2g.to_id 的 active(status=1) 成员（`active_member_uids_tx`）
%% 这样即使 mapping 在提交后被停用，推送目标仍与已落库的收件人一致。
%%
%% 硬边界：企业托管消息固定非 E2EE；推送文案由 `push_notification_logic` 的
%% 常量单点给出，本模块**不传** msg_type/正文/payload（没有入参通道）。
-type push_table() :: binary().

%% @doc 消息提交后离线推送（Table 为 msg_c2c | msg_c2g，MsgId 为不透明业务消息 ID binary）。
%% 恒返回 ok：推送故障不影响已提交的消息（fail-safe，与 C2C/C2G 推送同口径）。
-spec push_after_commit(push_table(), binary()) -> ok.
push_after_commit(Table, MsgId) when is_binary(MsgId) ->
    try
        _ = elib_pg:with_tx(fun(Conn) -> push_after_commit_tx(Conn, Table, MsgId) end),
        ok
    catch
        Class:Reason ->
            ?ERROR_LOG([
                "enterprise_message push_after_commit failed", Table, MsgId, Class, Reason
            ]),
            ok
    end;
push_after_commit(_Table, _MsgId) ->
    ok.

push_after_commit_tx(Conn, <<"msg_c2c">>, MsgId) ->
    case enterprise_message_repo:find_direct_tx(Conn, MsgId) of
        {ok, #{<<"from_id">> := FromId, <<"to_id">> := ToId}} ->
            push_notification_logic:maybe_push_for_enterprise_c2c(FromId, ToId);
        _ ->
            ok
    end;
push_after_commit_tx(Conn, <<"msg_c2g">>, MsgId) ->
    case enterprise_message_repo:find_group_tx(Conn, MsgId) of
        {ok, #{<<"from_id">> := FromId, <<"to_id">> := GroupId}} ->
            case enterprise_group_repo:active_member_uids_tx(Conn, GroupId) of
                {ok, MemberUids} ->
                    %% 发送者剔除与离线判定在 push_notification_logic 内单点实现
                    %% （c2g 的发送者永不自收）。
                    push_notification_logic:maybe_push_for_enterprise_c2g(
                        FromId, GroupId, MemberUids
                    );
                _ ->
                    ok
            end;
        _ ->
            ok
    end;
push_after_commit_tx(_Conn, _Table, _MsgId) ->
    ok.

%% principal 预取（application 发送主体；human 模式不依赖，缺省即拒）。
%% find_tx/3 以 (organization_id, id) 定位（Org 边界在 SQL 内强制，F2 修复：
%% 原 arity-2 调用运行时 undef → INT-09/10 真实 500）。
%% 须在事务连接上调用（Conn 由调用方传入，不自建连接不开新事务）。
-spec with_principal_tx(any(), map()) -> map().
%% BE08（F-2 硬约束）：system Ctx 禁直调本函数——函数体硬取 application_id，
%% system Ctx 缺该键即 badarg。system 发送无 principal 语义，原样返回 Ctx
%% （BE11 webhook origin_ctx system 分支同样不得复用本函数）。
with_principal_tx(_Conn, #{source_kind := integration_system} = Ctx) ->
    Ctx;
with_principal_tx(Conn, Ctx) ->
    AppId = maps:get(application_id, Ctx),
    OrgId = maps:get(organization_id, Ctx),
    case enterprise_application_repo:find_tx(Conn, OrgId, AppId) of
        {ok, App} ->
            case maps:get(<<"principal_user_id">>, App, null) of
                P when is_integer(P), P > 0 -> Ctx#{principal_user_id => P};
                _ -> Ctx
            end;
        _ ->
            Ctx
    end.

%% @doc 事务内按 msg_id 反查主键行 id（幂等登记 must_complete_tx 用；查不到
%% 返回 null 不致命）。须在事务连接上调用（Conn 由调用方传入）。
-spec fetch_row_id_tx(any(), binary(), binary()) -> integer() | null.
fetch_row_id_tx(Conn, <<"msg_c2c">>, MsgId) ->
    case enterprise_message_repo:find_direct_tx(Conn, MsgId) of
        {ok, #{<<"id">> := Id}} -> Id;
        _ -> null
    end;
fetch_row_id_tx(Conn, <<"msg_c2g">>, MsgId) ->
    case enterprise_message_repo:find_group_tx(Conn, MsgId) of
        {ok, #{<<"id">> := Id}} -> Id;
        _ -> null
    end;
%% V3-23 企业频道（INT-50）幂等登记行 id。
fetch_row_id_tx(Conn, <<"msg_channel">>, MsgId) ->
    case enterprise_channel_message_repo:find_tx(Conn, MsgId) of
        {ok, #{<<"id">> := Id}} -> Id;
        _ -> null
    end;
fetch_row_id_tx(_Conn, _Table, _MsgId) ->
    null.

%%%===================================================================
%%% Internal
%%%===================================================================

next_msg_id() ->
    elib_uuid:gen_v7().
