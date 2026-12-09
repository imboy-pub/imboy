-module(enterprise_integration_admin_logic).

%%%
% enterprise_integration_admin_logic 是 **Admin（Human/Admin 会话）** 第三方系统
% 接入治理面的业务层（BE01, RUN IMBOY_APP_DECOUPLING_20261203_RUN01；
% ADR-01 / PRD §3.2/§5.1/§6.1；镜像 enterprise_admin_governance_logic）。
%
% 它服务的端点族是 `/api/adm/enterprise/integration/systems/**`（GI-01..GI-08；
% 绑定族 GI-09..13 归 BE02）。
%
% 硬边界（逐字继承 enterprise_admin_governance_logic 头注三边界，不可协商）：
%   1. 本模块**只**服务 Admin Cookie 会话。它不接收、不识别、不签发
%      Application Credential，也不做 /api/internal/v1/* 的 HMAC 验证；
%      系统域接入密钥的**使用**在 enterprise_internal_auth 链（BE03 接线）。
%      两者鉴权不可互换。
%   2. 读面**永不**投影 secret / digest / AEAD 列。access key 只给元数据；
%      明文 secret 只在创建/签发/轮换三个写响应中以 `secret_once` 出现一次
%      （一次性合同）。前端对 secret 键族有熔断守卫，后端是第二道闸。
%   3. 所有 ID 走 TSID。64-bit ID 在 JSON 里以字符串下发（防 JS 精度丢失）。
%   4. 写面一律 CAS（expected_version）＋ 审计留痕。审计落在 append-only 的
%      enterprise_audit_event（organization_id = null：集成系统是平台级实体，
%      ck_eae_identity_requires_org 允许 business_identity_id 为空的行），
%      执行者记 **平台管理员**（actor_role = platform_admin，admin 账号记在
%      detail.actor_account）。
%
% 依赖方向：handler(adm) → logic(本模块) → ops/repo。本模块不碰 HTTP、
% 不碰鉴权判定（那是 handler + adm_acl 的事）。
%%%

-export([
    list_systems/3,
    system_detail/1,
    create_system/2,
    set_system_status/4,
    list_keys/1,
    issue_key/3,
    rotate_key/4,
    revoke_key/3,
    set_display_name/4
]).

%% 审计资源类型：Admin 治理面统一按 integration system 维度留痕。
-define(AUDIT_RESOURCE_TYPE, <<"enterprise_integration_system">>).
-define(ACTOR_ROLE, <<"platform_admin">>).

%% ===================================================================
%% 读面
%% ===================================================================

%% @doc GI-01 分页浏览接入系统。Opts 键均可缺省：status / q。
%% 返回 {ok, #{items, total, page, size}}——items 每行是冻结键集的投影。
-spec list_systems(pos_integer(), pos_integer(), map()) -> {ok, map()} | {error, term()}.
list_systems(Page, Size, Opts) ->
    tx(fun(Conn) ->
        case enterprise_integration_system_repo:list_page_tx(Conn, Page, Size, Opts) of
            {ok, #{items := Items, total := Total}} ->
                {ok, #{
                    <<"items">> => [system_summary(I) || I <- Items],
                    <<"total">> => Total,
                    <<"page">> => Page,
                    <<"size">> => Size
                }};
            {error, Reason} ->
                throw({rollback, Reason})
        end
    end).

%% @doc GI-03 系统详情（顶层即 system；含密钥元数据数组——无 secret/digest）。
-spec system_detail(integer()) -> {ok, map()} | {error, not_found | term()}.
system_detail(SystemId) ->
    tx(fun(Conn) ->
        case enterprise_integration_system_repo:find_tx(Conn, SystemId) of
            {ok, Row} ->
                KeyRows =
                    case enterprise_integration_ops:list_keys_tx(Conn, SystemId) of
                        {ok, Metas} -> Metas;
                        {error, Reason} -> throw({rollback, Reason})
                    end,
                {ok, (system_summary(Row))#{<<"keys">> => [key_meta(M) || M <- KeyRows]}};
            {error, Reason} ->
                throw({rollback, Reason})
        end
    end).

%% @doc GI-05 密钥元数据列表（无 secret / 无 digest / 无 AEAD 列）。
-spec list_keys(integer()) -> {ok, [map()]} | {error, term()}.
list_keys(SystemId) ->
    tx(fun(Conn) ->
        _ = must(enterprise_integration_system_repo:lock_tx(Conn, SystemId)),
        case enterprise_integration_ops:list_keys_tx(Conn, SystemId) of
            {ok, Metas} -> {ok, [key_meta(M) || M <- Metas]};
            {error, Reason} -> throw({rollback, Reason})
        end
    end).

%% ===================================================================
%% 写面（CAS + 审计；secret-once 只在 GI-02/GI-06/GI-07）
%% ===================================================================

%% @doc GI-02 创建系统并签发首把密钥（PRD §5.1 步骤 1-3 的唯一入口）。
%% Input：#{name => binary(), display_name => binary(), expires_at => binary() | undefined}。
%% 返回 {ok, #{<<"system">> => Summary, <<"secret_once">> => Once}}；
%% Once 形如 #{key_id, credential_prefix, credential, expires_at, mode,
%% rotated_from_prefix}（BE01 合同 §0.1 冻结六字段）——
%% `secret_once.credential`（ibs_<id>.<secret> 完整串）是明文 API Secret 的唯一载体。
%% 校验先于 DB（invalid_name / invalid_display_name）；同事务追加两条审计：
%% integration_system_created + integration_key_issued。
-spec create_system(map(), map()) ->
    {ok, map()}
    | {error,
        invalid_name
        | invalid_display_name
        | name_conflict
        | invalid_request
        | term()}.
create_system(Input, Actor) when is_map(Input) ->
    Name = input_bin(Input, name),
    DisplayName = input_bin(Input, display_name),
    ExpiresAt = input_opt_bin(Input, expires_at),
    case valid_name(Name) of
        false ->
            {error, invalid_name};
        true ->
            case valid_display_name(DisplayName) of
                false ->
                    {error, invalid_display_name};
                true ->
                    ActorAdmUserId = adm_user_id_of(Actor),
                    tx(fun(C) ->
                        System = must(
                            enterprise_integration_ops:create_system_tx(
                                C, Name, DisplayName, ActorAdmUserId
                            )
                        ),
                        SystemId = maps:get(<<"id">>, System),
                        append_audit(
                            C,
                            SystemId,
                            <<"integration_system_created">>,
                            #{},
                            system_diff(System),
                            Actor
                        ),
                        Issued = must(
                            enterprise_integration_ops:issue_key_tx(
                                C, SystemId, ExpiresAt, ActorAdmUserId
                            )
                        ),
                        append_audit(
                            C,
                            SystemId,
                            <<"integration_key_issued">>,
                            #{},
                            key_diff(Issued),
                            Actor
                        ),
                        {ok, #{
                            <<"system">> => system_summary(System),
                            <<"secret_once">> => once_view(Issued)
                        }}
                    end)
            end
    end;
create_system(_Input, _Actor) ->
    {error, invalid_request}.

%% @doc GI-04 系统生命周期迁移（POST，CAS expected_version 必填）。
-spec set_system_status(integer(), pos_integer(), binary(), map()) ->
    ok | {error, invalid_status | not_found | version_conflict | term()}.
set_system_status(SystemId, Version, Status, Actor) ->
    audited(SystemId, Actor, fun(C) ->
        Before = must(enterprise_integration_system_repo:find_tx(C, SystemId)),
        ok =
            must(
                enterprise_integration_ops:set_system_status_cas_tx(
                    C, SystemId, Version, Status
                )
            ),
        After = must(enterprise_integration_system_repo:find_tx(C, SystemId)),
        %% D-05：「来源停用=撤本源 grant」。系统被停用/归档时，该系统此前
        %% 授出的 admin 在所有已绑定组织立即失效（同一事务）。
        ok = revoke_source_roles_if_inactive(C, SystemId, Status),
        {<<"integration_system_status_changed">>, system_diff(Before), system_diff(After), ok}
    end).

revoke_source_roles_if_inactive(C, SystemId, Status) when
    Status =:= <<"disabled">>; Status =:= <<"archived">>
->
    OrgIds = must(enterprise_integration_org_binding_repo:bound_org_ids_tx(C, SystemId)),
    lists:foreach(
        fun(OrgId) ->
            _ = must(
                organization_member_role_repo:revoke_source_tx(
                    C, OrgId, <<"integration_system">>, SystemId, <<"system_disabled">>
                )
            )
        end,
        OrgIds
    ),
    ok;
revoke_source_roles_if_inactive(_C, _SystemId, _Status) ->
    ok.

%% BE08 GI-15：display_name 受控配置修改（POST，CAS expected_version 必填；
%% 「仅 adm 可改、调用方请求面零配置字段」——display_name 无任何 internal
%% HMAC 写路径）。审计 action=integration_system_display_name_changed，
%% diff 仅 display_name（configuration_version 一并列出供调用方核对）。
%% 创建登记即有 display_name（GI-02 必填），本端点是唯一的修改通道；
%% 已落库 wire 快照与审计历史不追溯改写（快照语义）。
-spec set_display_name(integer(), pos_integer(), binary(), map()) ->
    {ok, pos_integer()} | {error, invalid_request | not_found | version_conflict | term()}.
set_display_name(SystemId, Version, DisplayName, Actor) ->
    audited(SystemId, Actor, fun(C) ->
        Before = must(enterprise_integration_system_repo:find_tx(C, SystemId)),
        NewVersion =
            must(
                enterprise_integration_ops:set_display_name_cas_tx(
                    C, SystemId, Version, DisplayName
                )
            ),
        After = must(enterprise_integration_system_repo:find_tx(C, SystemId)),
        {
            <<"integration_system_display_name_changed">>,
            system_diff(Before),
            system_diff(After),
            {ok, #{configuration_version => NewVersion}}
        }
    end).

%% @doc GI-06 追加签发密钥（secret-once；同 system 允许多把 active 并存——
%% 轮换窗口重叠由旧 key 撤销时机控制）。
-spec issue_key(integer(), undefined | binary(), map()) -> {ok, map()} | {error, term()}.
issue_key(SystemId, ExpiresAt, Actor) ->
    audited(SystemId, Actor, fun(C) ->
        Issued = must(
            enterprise_integration_ops:issue_key_tx(C, SystemId, ExpiresAt, adm_user_id_of(Actor))
        ),
        {<<"integration_key_issued">>, #{}, key_diff(Issued), {ok, issued_once_body(Issued)}}
    end).

%% @doc GI-07 轮换密钥（旧 key 原子 revoked + 新 key active；secret-once；
%% 审计含 rotated_from_prefix——镜像 governance rotate）。
-spec rotate_key(integer(), integer(), undefined | binary(), map()) ->
    {ok, map()} | {error, term()}.
rotate_key(SystemId, KeyId, ExpiresAt, Actor) ->
    audited(SystemId, Actor, fun(C) ->
        Old = key_in(C, SystemId, KeyId),
        Issued = must(
            enterprise_integration_ops:rotate_key_tx(
                C, SystemId, KeyId, ExpiresAt, adm_user_id_of(Actor)
            )
        ),
        {<<"integration_key_rotated">>, key_meta_before(Old), key_diff(Issued),
            {ok, issued_once_body(Issued)}}
    end).

%% @doc GI-08 撤销密钥（幂等：非 active → not_active 错误码）。
-spec revoke_key(integer(), integer(), map()) ->
    ok | {error, not_found | not_active | term()}.
revoke_key(SystemId, KeyId, Actor) ->
    audited(SystemId, Actor, fun(C) ->
        Old = key_in(C, SystemId, KeyId),
        _ = must(enterprise_integration_ops:revoke_key_tx(C, SystemId, KeyId)),
        {<<"integration_key_revoked">>, key_meta_before(Old),
            #{status => <<"revoked">>, credential_prefix => maps:get(<<"credential_prefix">>, Old)},
            ok}
    end).

%% ===================================================================
%% 校验（先于 DB；镜像 governance_logic valid_* 口径）
%% ===================================================================

%% name：1..128 字节、[a-z0-9][a-z0-9_-]*（机器名形态；DB CHECK 同口径兜底）。
-spec valid_name(binary()) -> boolean().
valid_name(Name) when is_binary(Name) ->
    Size = byte_size(Name),
    Size >= 1 andalso Size =< 128 andalso
        re:run(Name, <<"^[a-z0-9][a-z0-9_-]*$">>, [{capture, none}]) =:= match.

%% display_name：1..256 字节且非全空白。
-spec valid_display_name(binary()) -> boolean().
valid_display_name(Name) when is_binary(Name) ->
    Size = byte_size(Name),
    Size >= 1 andalso Size =< 256 andalso string:trim(Name) =/= <<>>;
valid_display_name(_) ->
    false.

input_bin(Input, Key) when is_map(Input) ->
    case maps:get(Key, Input, <<>>) of
        V when is_binary(V) -> V;
        _ -> <<>>
    end;
input_bin(_Input, _Key) ->
    <<>>.

input_opt_bin(Input, Key) when is_map(Input) ->
    case maps:get(Key, Input, undefined) of
        V when is_binary(V), V =/= <<>> -> V;
        _ -> undefined
    end;
input_opt_bin(_Input, _Key) ->
    undefined.

%% ===================================================================
%% 审计（append-only；org=null 平台级事件）
%% ===================================================================

audited(SystemId, Actor, Fun) ->
    tx(fun(C) ->
        _ = must(enterprise_integration_system_repo:lock_tx(C, SystemId)),
        {Action, Before, After, Reply} = Fun(C),
        append_audit(C, SystemId, Action, Before, After, Actor),
        Reply
    end).

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> throw({rollback, Reason}).

key_in(C, SystemId, KeyId) ->
    Row = must(enterprise_integration_access_key_repo:find_tx(C, KeyId)),
    case maps:get(<<"integration_system_id">>, Row) of
        SystemId -> Row;
        _ -> throw({rollback, not_found})
    end.

append_audit(Conn, SystemId, Action, Before, After, Actor) ->
    Event = #{
        resource_type => ?AUDIT_RESOURCE_TYPE,
        resource_id => SystemId,
        action => Action,
        %% 平台管理员**不是**租户 user：actor_user_id 恒为 null，归因靠
        %% actor_role + detail.actor_account（见本模块头硬边界 §4）。
        actor_user_id => undefined,
        actor_role => ?ACTOR_ROLE,
        detail => #{
            <<"actor_account">> => account_of(Actor),
            <<"actor_kind">> => ?ACTOR_ROLE,
            <<"before">> => stringify_diff(Before),
            <<"after">> => stringify_diff(After)
        }
    },
    case enterprise_audit_event_repo:append_tx(Conn, null, Event) of
        {ok, _AuditId} -> ok;
        {error, Reason} -> throw({rollback, {audit_failed, Reason}})
    end.

-spec account_of(map()) -> binary().
account_of(Actor) ->
    case maps:get(account, Actor, undefined) of
        A when is_binary(A), A =/= <<>> -> A;
        _ -> <<"unknown">>
    end.

-spec adm_user_id_of(map()) -> integer() | null.
adm_user_id_of(Actor) when is_map(Actor) ->
    case maps:get(adm_user_id, Actor, 0) of
        N when is_integer(N), N > 0 -> N;
        _ -> null
    end;
adm_user_id_of(_) ->
    null.

%% diff 里的值统一成 JSON 可编码形态（整数 ID → 字符串；atom → binary）。
-spec stringify_diff(map()) -> map().
stringify_diff(Diff) when is_map(Diff) ->
    maps:fold(
        fun
            (K, V, Acc) when is_binary(K) ->
                Acc#{K => stringify_value(V)};
            (K, V, Acc) ->
                Acc#{atom_to_binary(K, utf8) => stringify_value(V)}
        end,
        #{},
        Diff
    );
stringify_diff(_) ->
    #{}.

stringify_value(V) when is_integer(V) -> integer_to_binary(V);
stringify_value(V) when is_binary(V) -> V;
stringify_value(V) when is_atom(V) -> atom_to_binary(V, utf8);
stringify_value(V) when is_list(V) -> [stringify_value(X) || X <- V];
stringify_value(_) -> null.

%% ===================================================================
%% 投影（后端是第二道闸：只输出冻结键集；绝无 secret/digest/AEAD 键）
%% ===================================================================

-spec system_summary(map()) -> map().
system_summary(Row) ->
    #{
        <<"id">> => id_bin(maps:get(<<"id">>, Row, 0)),
        <<"name">> => maps:get(<<"name">>, Row, <<>>),
        <<"display_name">> => maps:get(<<"display_name">>, Row, <<>>),
        <<"status">> => maps:get(<<"status">>, Row, <<>>),
        <<"version">> => maps:get(<<"configuration_version">>, Row, 1),
        <<"created_at">> => maps:get(<<"created_at">>, Row, null),
        <<"updated_at">> => maps:get(<<"updated_at">>, Row, null)
    }.

-spec key_meta(map()) -> map().
key_meta(Row) ->
    #{
        <<"id">> => id_bin(maps:get(<<"id">>, Row, 0)),
        <<"credential_prefix">> => maps:get(<<"credential_prefix">>, Row, <<>>),
        <<"status">> => maps:get(<<"status">>, Row, <<>>),
        <<"created_at">> => maps:get(<<"created_at">>, Row, null),
        <<"expires_at">> => maps:get(<<"expires_at">>, Row, null),
        <<"last_used_at">> => maps:get(<<"last_used_at">>, Row, null),
        <<"revoked_at">> => maps:get(<<"revoked_at">>, Row, null)
    }.

%% GI-06/GI-07 响应体（BE01 合同 §0.1：{key, secret_once} 顶层信封，
%% 明文只存在于 secret_once.credential 值内，响应体不另设重复 secret 键）。
-spec issued_once_body(map()) -> map().
issued_once_body(Issued) when is_map(Issued) ->
    #{
        <<"key">> => issued_key_meta(Issued),
        <<"secret_once">> => once_view(Issued)
    }.

%% GI-06/GI-07 响应的 "key" 投影（GI-05 单行形；新 key 必为 active）。
-spec issued_key_meta(map()) -> map().
issued_key_meta(Issued) when is_map(Issued) ->
    #{
        <<"id">> => id_bin(maps:get(key_id, Issued, 0)),
        <<"credential_prefix">> => maps:get(prefix, Issued, <<>>),
        <<"status">> => <<"active">>,
        <<"created_at">> => null,
        <<"expires_at">> =>
            case maps:get(expires_at, Issued, undefined) of
                undefined -> null;
                E -> E
            end,
        <<"last_used_at">> => null,
        <<"revoked_at">> => null
    }.

%% 一次性合同视图（BE01 合同 §0.1 冻结六字段）：明文只存在于
%% `credential` 值内（ibs_<id>.<secret> 完整串，调用方直接配置用），
%% 不另设重复 secret 明文键（明文单份纪律）。
-spec once_view(map()) -> map().
once_view(Issued) when is_map(Issued) ->
    RotatedFrom =
        case maps:get(rotated_from_prefix, Issued, undefined) of
            undefined -> null;
            RF -> RF
        end,
    #{
        <<"key_id">> => id_bin(maps:get(key_id, Issued, 0)),
        <<"credential_prefix">> => maps:get(prefix, Issued, <<>>),
        <<"credential">> => maps:get(credential, Issued, <<>>),
        <<"expires_at">> =>
            case maps:get(expires_at, Issued, undefined) of
                undefined -> null;
                E -> E
            end,
        <<"mode">> =>
            case RotatedFrom of
                null -> <<"issue">>;
                _ -> <<"rotate">>
            end,
        <<"rotated_from_prefix">> => RotatedFrom
    }.

system_diff(Row) ->
    #{
        name => maps:get(<<"name">>, Row, <<>>),
        status => maps:get(<<"status">>, Row, <<>>),
        configuration_version => maps:get(<<"configuration_version">>, Row, 1)
    }.

key_diff(Issued) ->
    #{
        key_id => id_bin(maps:get(key_id, Issued, 0)),
        credential_prefix => maps:get(prefix, Issued, <<>>),
        status => <<"active">>,
        expires_at =>
            case maps:get(expires_at, Issued, undefined) of
                undefined -> null;
                E -> E
            end
    }.

key_meta_before(Row) ->
    #{
        key_id => id_bin(maps:get(<<"id">>, Row, 0)),
        credential_prefix => maps:get(<<"credential_prefix">>, Row, <<>>),
        status => maps:get(<<"status">>, Row, <<>>)
    }.

%% ===================================================================
%% 内部：值归一化 / 事务
%% ===================================================================

-spec tx(fun()) -> term().
tx(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

-spec id_bin(integer() | binary()) -> binary().
id_bin(V) when is_integer(V) -> integer_to_binary(V);
id_bin(V) when is_binary(V) -> V;
id_bin(_) -> <<"0">>.
