%% @doc 产品策略管理模块（核心层）
%%
%% 已完成四模块拆分（2026-06）：
%%   - imboy_policy_codec.erl    : 纯编解码（normalize_map, public_term 等）
%%   - imboy_policy_catalog.erl  : 静态 catalog/metadata + dependencies/1
%%   - imboy_policy_normalize.erl: 纯规范化/验证函数（normalize_*, payload_*, merge_* 等）
%%   - imboy_policy.erl          : 公开 API + 业务逻辑（当前 ~1270 行）
%%
%% 依赖方向（单向）：imboy_policy → imboy_policy_normalize → imboy_policy_codec, imboy_policy_catalog
%%
%% 章节：
%%   §1 Public API                  line ~31
%%   §2 Effective policy (read)     line ~270
%%   §3 Feature / capability names  line ~960
%%   §4 Save / persist              line ~1060

-module(imboy_policy).

-moduledoc "产品策略管理模块（核心层）/ product policy core。".
-include("generated/imboy_product_features.hrl").

-export([
    current_profile/0,
    effective/0,
    effective_view/0,
    admin_config_view/0,
    meta_view/0,
    saved_view/0,
    effective_capabilities/0,
    effective_features/0,
    cached_effective_features/0,
    preview_admin_config/1,
    save_admin_config/1,
    message_search_enabled/0,
    message_export_enabled/0,
    message_audit_mode/0,
    message_audit_enabled/0,
    message_body_visible/0,
    message_encryption_required/0,
    configured_message_encryption_required/0,
    cached_configured_encryption_required/0,
    validated_snapshot_encryption_required/1,
    validate_e2ee_frame/3,
    lease_encryption_modes/2,
    lease_rtc_enabled/3,
    lease_allows_plaintext/1,
    frozen_group_lease_allows_plaintext/1,
    frozen_c2c_lease_allows_plaintext/2,
    e2ee_enabled/0,
    e2ee_disabled/0,
    validate_message_write/5,
    content_bearing_action/1,
    encrypted_message_body/3,
    maybe_put_saved_section/3,
    capability_adjustments/2,
    effective_view_from_configs/3,
    feature_adjustments/4,
    normalize_preview_capability_overrides/1,
    normalize_preview_feature_overrides/1,
    plugin_adjustments/3,
    saved_view_from_values/3
]).

-define(PRODUCT_PROFILE_CONFIG_KEY, <<"product_profile">>).
-define(CAPABILITIES_CONFIG_KEY, <<"capabilities">>).
-define(FEATURES_CONFIG_KEY, <<"features">>).
-define(DELETE_VALUE, '$delete').

-spec current_profile() ->
    standard | audited | overseas_baseline | phase1_delivery.
current_profile() ->
    case normalize_profile_input(load_profile_config()) of
        {ok, Profile} ->
            Profile;
        error ->
            imboy_profile_preset:current()
    end.

-spec effective() -> map().
effective() ->
    effective_from_configs(load_profile_config(), load_capability_config(), load_feature_config()).

-spec effective_view() -> map().
effective_view() ->
    effective_view_from_configs(
        load_profile_config(), load_capability_config(), load_feature_config()
    ).

-spec saved_view() -> map().
saved_view() ->
    SavedFeatures0 = saved_feature_overrides(),
    {SavedPlugins, SavedFeatures} = compact_saved_plugin_overrides(SavedFeatures0),
    Sections0 = maybe_put_saved_section(#{}, profile, saved_profile_override()),
    Sections1 = maybe_put_saved_section(Sections0, capabilities, saved_capability_overrides()),
    Sections2 = maybe_put_saved_section(Sections1, plugins, SavedPlugins),
    imboy_policy_codec:public_map(maybe_put_saved_section(Sections2, features, SavedFeatures)).

-spec admin_config_view() -> map().
admin_config_view() ->
    Saved = saved_view(),
    Effective = effective_view(),
    #{
        <<"meta">> => meta_view(),
        <<"saved">> => Saved,
        <<"effective">> => Effective,
        <<"adjustments">> => preview_adjustments_view(Saved, Effective),
        <<"origins">> => origins_view(Saved)
    }.

-spec meta_view() -> map().
meta_view() ->
    imboy_policy_codec:public_map(#{
        profiles => #{
            supported => imboy_profile_preset:supported_profiles(),
            defaults => imboy_policy_catalog:profile_defaults_catalog()
        },
        origins => imboy_policy_catalog:origin_meta_catalog(),
        capabilities => imboy_policy_catalog:capability_meta_catalog(),
        features => imboy_policy_catalog:feature_meta_catalog(),
        plugins => imboy_policy_catalog:plugin_meta_catalog(),
        editor_order => imboy_policy_catalog:editor_order_catalog(),
        write_contract => #{
            plugins_translate_to_features => true,
            feature_overrides_take_precedence => true,
            null_clears_overrides => true,
            request_shape => imboy_policy_catalog:request_shape_meta_catalog(),
            preview_available => true,
            preview_returns => [saved, effective, adjustments, origins],
            bootstrap_available => true,
            bootstrap_returns => [meta, saved, effective, adjustments, origins],
            save_returns => [effective, saved, adjustments, origins],
            validation_error_details => true,
            validation_error_fields => [section, field, reason],
            editable_sections => [profile, capabilities, plugins, features]
        }
    }).

-spec effective_capabilities() -> map().
effective_capabilities() ->
    Profile = current_profile(),
    Base = apply_capability_env_override(
        effective_capabilities_for_profile(Profile, load_capability_config())
    ),
    %% E2EE 位门必须落在环境覆写之后：IMBOY_E2EE_MODE 不得在 E2EE 不可用的
    %% 部署里把加密要求抬回来。构建期就不可用的部署走快路径，不再计算特性集。
    case e2ee_compiled_for(Profile) of
        false -> e2ee_off_capabilities(Base);
        true -> apply_e2ee_gate(Base, effective_features())
    end.

%% @doc 叠加 IMBOY_* 运行时环境变量覆盖（imboy_env:override_e2ee_mode 在启动时
%% set_env 的 application env capabilities）。优先级：env override > DB 持久化 > preset。
%% 不设 IMBOY_E2EE_MODE 时 application env 为 undefined，不覆盖，保留 DB/preset。
%% 修复点：此前 override_e2ee_mode 设的 application env 不被 effective_capabilities
%% 读取，导致 IMBOY_E2EE_MODE 无法覆盖 DB 里的 e2ee_mode（生产 DB 存 required 但
%% 现网明文为主，强制 required 会拒收明文 C2C）。
-spec apply_capability_env_override(map()) -> map().
apply_capability_env_override(Base) ->
    case application:get_env(imboy, capabilities, undefined) of
        Override when is_map(Override), map_size(Override) > 0 ->
            maps:merge(Base, Override);
        _ ->
            Base
    end.

-spec message_search_enabled() -> boolean().
message_search_enabled() ->
    maps:get(message_search, effective_capabilities(), false).

-spec message_export_enabled() -> boolean().
message_export_enabled() ->
    maps:get(message_export, effective_capabilities(), false).

-spec message_audit_mode() -> none | metadata | full.
message_audit_mode() ->
    maps:get(audit_mode, effective_capabilities(), none).

-spec message_audit_enabled() -> boolean().
message_audit_enabled() ->
    message_audit_mode() =/= none.

-spec message_body_visible() -> boolean().
message_body_visible() ->
    message_audit_mode() =:= full.

-spec message_encryption_required() -> boolean().
message_encryption_required() ->
    configured_message_encryption_required().

%% Availability is not authorization to downgrade a previously required policy.
%% A deployment may deliberately disable E2EE while retaining a declaration
%% that plaintext is forbidden. In that case content writes fail closed.
-spec configured_message_encryption_required() -> boolean().
configured_message_encryption_required() ->
    Raw = configured_capabilities_for_profile(current_profile(), load_capability_config()),
    declared_encryption_required(Raw) orelse
        declared_encryption_required(apply_capability_env_override(Raw)).


%% Owned Journal paths must not synchronously read PostgreSQL. A missing
%% authoritative snapshot is an error, not a reason to infer plaintext.
-spec cached_configured_encryption_required() -> {ok, boolean()} | {error, term()}.
cached_configured_encryption_required() ->
    case config_ds:cached_policy_values() of
        {ok, Values} -> validated_snapshot_encryption_required(Values);
        {error, _} = Error -> Error
    end.

%% Only the declared requirement bit, not confidential configuration, is
%% retained by the config cache's last successful warm fence.
-spec validated_snapshot_encryption_required(map()) -> {ok, boolean()} | {error, term()}.
validated_snapshot_encryption_required(Values) ->
    case strict_cached_policy_inputs(Values) of
        {ok, Profile, Saved} ->
            Raw = configured_capabilities_for_profile(Profile, Saved),
            case strict_runtime_capabilities() of
                {ok, Runtime} ->
                    {ok, declared_encryption_required(Raw) orelse
                        declared_encryption_required(maps:merge(Raw, Runtime))};
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

%% An absent persisted row may use the deployment default. A present null,
%% invalid enum or non-object is corrupt policy, never a plaintext grant.
strict_cached_policy_inputs(Values) when is_map(Values) ->
    Profile = maps:get(<<"product_profile">>, Values, config_ds:env(product_profile, standard)),
    Saved = maps:get(<<"capabilities">>, Values, config_ds:env(capabilities, #{})),
    try
        {ok, NormalProfile} = normalize_profile_input(Profile),
        true = is_map(Saved),
        ok = validate_all_mode_aliases(Saved),
        ok = validate_lease_modes(normalize_capability_map(Saved), stored),
        {ok, NormalProfile, Saved}
    catch
        _:_ -> {error, invalid_policy_snapshot}
    end;
strict_cached_policy_inputs(_) ->
    {error, invalid_policy_snapshot}.

validate_all_mode_aliases(Caps) ->
    lists:foreach(
        fun({Key, Normalize}) ->
            Values = [
                Normalize(Value, invalid)
             || Alias <- imboy_policy_normalize:candidate_keys(Key),
                {ok, Value} <- [maps:find(Alias, Caps)]
            ],
            true = not lists:member(invalid, Values) andalso length(lists:usort(Values)) =< 1
        end,
        [
            {storage_mode, fun imboy_policy_normalize:normalize_storage_mode/2},
            {e2ee_mode, fun imboy_policy_normalize:normalize_e2ee_mode/2}
        ]
    ),
    ok.

strict_runtime_capabilities() ->
    case application:get_env(imboy, capabilities, #{}) of
        undefined -> {ok, #{}};
        Runtime when is_map(Runtime) ->
            try
                ok = validate_all_mode_aliases(Runtime),
                ok = validate_lease_modes(Runtime, runtime),
                %% Runtime overrides are an atom-keyed typed map.
                [] = [K || K <- maps:keys(Runtime), not is_atom(K)],
                {ok, Runtime}
            catch
                _:_ -> {error, invalid_runtime_policy}
            end;
        _ -> {error, invalid_runtime_policy}
    end.

%% An authorization issuer must distinguish an absent row from a failed read.
%% The caller supplies decoded settings from the same fresh snapshot as its facts.
-spec lease_encryption_modes(term(), map()) -> map().
lease_encryption_modes(ProfileConfig, CapabilityConfig) when is_map(CapabilityConfig) ->
    {ok, Profile} = normalize_profile_input(ProfileConfig),
    ok = validate_all_mode_aliases(CapabilityConfig),
    Raw = normalize_capability_map(CapabilityConfig),
    ok = validate_lease_modes(Raw, stored),
    maps:with(
        [storage_mode, e2ee_mode], configured_capabilities_for_profile(Profile, CapabilityConfig)
    ).

-spec lease_allows_plaintext(map()) -> boolean().
lease_allows_plaintext(Base) ->
    case strict_runtime_capabilities() of
        {ok, Runtime} ->
            not (declared_encryption_required(Base) orelse
                declared_encryption_required(maps:merge(Base, Runtime)) orelse
                cached_policy_forbids_plaintext());
        {error, _} -> false
    end.

%% This is exclusively the verified ordinary-group lease path. Its signed
%% frozen bit comes from the same primary-PG statement as encryption modes;
%% migration 317 prevents persisted profile/capabilities from changing once
%% cutover begins. It is not a general override for C2C, organizations, or
%% arbitrary cached policy, and group membership/mode checks remain in Ra.
-spec frozen_group_lease_allows_plaintext(map()) -> boolean().
frozen_group_lease_allows_plaintext(#{group_policy_frozen := true, frozen_policy_binding := Binding} = Base) ->
    bound_frozen_lease_allows_plaintext(Base, Binding);
frozen_group_lease_allows_plaintext(#{group_policy_frozen := true} = Base) ->
    %% Old leases lacking the explicit bound authority retain their original
    %% strict cache behavior. Missing evidence never authorizes a dirty cache.
    lease_allows_plaintext(Base);
frozen_group_lease_allows_plaintext(_) -> false.

%% Independent personal C2C authorization: its own primary-PG facts include
%% the global frozen policy row *and* the peer/device/epoch/friend/denylist
%% checks. Its signed marker contains the exact peer; a group lease never
%% supplies this marker or the c2c_send relationship fence.
-spec frozen_c2c_lease_allows_plaintext(map(), pos_integer()) -> boolean().
frozen_c2c_lease_allows_plaintext(#{c2c_policy_frozen := Peer, frozen_policy_binding := Binding} = Base, Peer)
        when is_integer(Peer), Peer > 0 ->
    bound_frozen_lease_allows_plaintext(Base, Binding);
frozen_c2c_lease_allows_plaintext(#{c2c_policy_frozen := Peer} = Base, Peer)
        when is_integer(Peer), Peer > 0 ->
    lease_allows_plaintext(Base);
frozen_c2c_lease_allows_plaintext(_, _) -> false.

bound_frozen_lease_allows_plaintext(Base, Binding) ->
    case strict_runtime_capabilities() of
        {ok, Runtime} ->
            not (declared_encryption_required(Base) orelse
                declared_encryption_required(maps:merge(Base, Runtime))) andalso
                config_ds:frozen_policy_binding_current(Binding) andalso
                frozen_policy_cache_compatible() andalso
                config_ds:frozen_policy_binding_current(Binding);
        {error, _} -> false
    end.

frozen_policy_cache_compatible() ->
    case cached_configured_encryption_required() of
        {ok, false} -> true;
        {error, policy_snapshot_unavailable} -> true;
        %% Partial peer coverage denies a general cache hit by design. Only a
        %% proven immutable authority for this signed purpose can recover from that condition;
        %% the binding above rejects actual local token/authority changes.
        {error, policy_snapshot_dirty} -> true;
        _ -> false
    end.

%% The lease is already signed and bounded. A known newer declaration or an
%% invalid snapshot cannot be ignored. Ordinary cold/missing cache preserves
%% the existing offline lease contract (the config invalidation fence handles
%% an explicitly observed hot policy change).
cached_policy_forbids_plaintext() ->
    case cached_configured_encryption_required() of
        {ok, Required} -> Required;
        {error, policy_snapshot_unavailable} -> false;
        {error, _} -> true
    end.


validate_lease_modes(Caps, Source) when is_map(Caps) ->
    Modes = [
        {storage_mode, fun imboy_policy_normalize:normalize_storage_mode/2},
        {e2ee_mode, fun imboy_policy_normalize:normalize_e2ee_mode/2}
    ],
    lists:foreach(
        fun({K, Normalize}) ->
            case maps:find(K, Caps) of
                error ->
                    ok;
                {ok, V} ->
                    Mode = Normalize(V, invalid),
                    true = Mode =/= invalid andalso (Source =:= stored orelse V =:= Mode)
            end
        end,
        Modes
    ).

%% An explicit requirement is authoritative even if contradictory to a
%% disabled availability switch. Do not grant new plaintext leases.
declared_encryption_required(Capabilities) ->
    StorageMode = maps:get(storage_mode, Capabilities, archived),
    E2eeMode = maps:get(e2ee_mode, Capabilities, disabled),
    StorageMode =:= secure_e2ee orelse
        StorageMode =:= compliance_e2ee orelse
        E2eeMode =:= required orelse
        E2eeMode =:= compliance.

-spec e2ee_disabled() -> boolean().
%% @doc storage_mode=disabled is an availability hard-off, not authority to
%% downgrade an explicitly encrypted group or a declared global policy.
%% e2ee_enabled/0 reports actual availability; separate configured policy
%% helpers preserve declared requirements for writes and leases.
e2ee_disabled() ->
    hard_off_storage_mode(maps:get(storage_mode, effective_capabilities(), archived)).

%% @private 硬闸判定（保持单点，便于 greps 与后续扩档）。
-spec hard_off_storage_mode(term()) -> boolean().
hard_off_storage_mode(disabled) -> true;
hard_off_storage_mode(_) -> false.

-spec e2ee_enabled() -> boolean().
%% Availability is independent of the declared encryption requirement.
%% If E2EE is unavailable, all new ciphertext/key ingress is blocked; a
%% configured required/compliance policy remains authoritative for plaintext.
e2ee_enabled() ->
    Capabilities = effective_capabilities(),
    StorageMode = maps:get(storage_mode, Capabilities, archived),
    E2eeMode = maps:get(e2ee_mode, Capabilities, disabled),
    not hard_off_storage_mode(StorageMode) andalso
        (StorageMode =:= secure_e2ee orelse
            StorageMode =:= compliance_e2ee orelse
            E2eeMode =/= disabled).

%% New encrypted content and key-distribution frames cannot enter durable
%% routes when the global feature is unavailable. No synchronous PG query:
%% plaintext frames bypass this check, and encrypted ones fail closed if the
%% feature snapshot cannot be proven. Metadata-only ordinary actions remain valid.
-spec validate_e2ee_frame(binary(), binary(), term()) -> ok | {error, binary()}.
validate_e2ee_frame(MsgType, Action, E2EE) ->
    case encrypted_frame(MsgType, Action, E2EE) of
        false -> ok;
        true ->
            case imboy_feature:compiled(e2ee) andalso cached_e2ee_enabled() of
                true -> ok;
                false -> {error, <<"e2ee_disabled">>}
            end
    end.

encrypted_frame(MsgType, Action, E2EE) ->
    MsgType =:= <<"e2ee">> orelse
        MsgType =:= <<"e2ee_room_key">> orelse
        Action =:= <<"e2ee_room_key">> orelse
        E2EE =/= null.

cached_e2ee_enabled() ->
    case cached_effective_policy() of
        {ok, #{features := Features, capabilities := Caps}} ->
            Storage = maps:get(storage_mode, Caps, archived),
            Mode = maps:get(e2ee_mode, Caps, disabled),
            maps:get(e2ee, Features, false) andalso
                not hard_off_storage_mode(Storage) andalso
                (Storage =:= secure_e2ee orelse Storage =:= compliance_e2ee orelse Mode =/= disabled);
        {error, _} -> false
    end.

-spec validate_message_write(binary(), binary(), binary(), term(), term()) ->
    ok | {error, binary()}.
validate_message_write(Type, MsgType, Action, E2EE, Payload) ->
    TextCheck =
        case policy_managed_content_write(Type, Action) of
            true ->
                message_policy:validate_text_size(
                    MsgType,
                    Action,
                    Payload,
                    encrypted_message_body(MsgType, E2EE, Payload)
                );
            false ->
                ok
        end,
    % 先检查正文，避免 AI 明文豁免绕过限额 / Check before the AI plaintext exemption.
    case TextCheck of
        {error, _} = TextError ->
            TextError;
        ok ->
            case encrypted_frame(MsgType, Action, E2EE) andalso not e2ee_enabled() of
                true -> {error, <<"e2ee_disabled">>};
                false -> validate_declared_encryption(Type, MsgType, Action, E2EE, Payload)
            end
    end.

validate_declared_encryption(Type, MsgType, Action, E2EE, Payload) ->
    case policy_managed_content_write(Type, Action) andalso message_encryption_required() of
        false -> ok;
        true ->
            case encrypted_message_body(MsgType, E2EE, Payload) of
                true -> ok;
                false -> {error, <<"encrypted_message_required">>}
            end
    end.

-spec policy_managed_content_write(binary(), binary()) -> boolean().
policy_managed_content_write(<<"C2C">>, Action) ->
    content_bearing_action(Action);
policy_managed_content_write(<<"C2G">>, Action) ->
    content_bearing_action(Action);
policy_managed_content_write(_, _) ->
    false.

-spec content_bearing_action(binary()) -> boolean().
content_bearing_action(<<>>) ->
    true;
content_bearing_action(<<"message_edit">>) ->
    true;
content_bearing_action(_) ->
    false.

-spec encrypted_message_body(binary(), term(), term()) -> boolean().
%% v2.0 契约：是否加密以顶层 e2ee 字段为准，msg_type 保留原始类型（text/image…）
%% 供接收方渲染（见 imboyapp chat_network_service.dart:360）。只要 e2ee 是非空 map
%% 且 payload 非空即视为已加密，不再要求 msg_type=<<"e2ee">>——旧契约与客户端
%% 实际发送行为冲突，会导致 required 模式下加密消息被误判为明文而拒收。
encrypted_message_body(_MsgType, E2EE, Payload) when is_map(E2EE), is_binary(Payload) ->
    %% PFv3 Olm per-device fan-out 密文全在 e2ee.devices 信封、payload 恒为空串
    %% （客户端 _encryptC2COlmFanOut 返回 'payload': ''）。2026-08-11 生产实证：
    %% 旧判定要求 payload 非空，strict 模式把每条合法 Olm 密文误判成明文拒收
    %% （encrypted_message_required）。空 devices 空信封+空 payload 仍拒收（防空壳）。
    map_size(E2EE) > 0 andalso (Payload =/= <<>> orelse has_device_envelopes(E2EE));
encrypted_message_body(_, _, _) ->
    false.

%% @private PFv3 fan-out 信封判定：e2ee.devices 为非空 map 即存在逐设备密文。
-spec has_device_envelopes(map()) -> boolean().
has_device_envelopes(E2EE) when is_map(E2EE) ->
    case maps:get(<<"devices">>, E2EE, undefined) of
        Devices when is_map(Devices) -> map_size(Devices) > 0;
        _ -> false
    end.

%% §4 委托至 imboy_policy_persistence（持久化层）
-spec save_admin_config(map()) -> {ok, map()} | {error, binary()} | {error, binary(), map()}.
save_admin_config(P) -> imboy_policy_persistence:save_admin_config(P).

-spec preview_admin_config(map()) -> {ok, map()} | {error, binary()} | {error, binary(), map()}.
preview_admin_config(P) -> imboy_policy_persistence:preview_admin_config(P).

load_profile_config() -> imboy_policy_persistence:load_profile_config().
load_capability_config() -> imboy_policy_persistence:load_capability_config().
load_feature_config() -> imboy_policy_persistence:load_feature_config().
saved_profile_override() -> imboy_policy_persistence:saved_profile_override().
saved_capability_overrides() -> imboy_policy_persistence:saved_capability_overrides().
saved_feature_overrides() -> imboy_policy_persistence:saved_feature_overrides().
flatten_saved_feature_config(C) -> imboy_policy_persistence:flatten_saved_feature_config(C).
compact_saved_plugin_overrides(F) -> imboy_policy_persistence:compact_saved_plugin_overrides(F).
maybe_put_saved_section(S, K, V) -> imboy_policy_persistence:maybe_put_saved_section(S, K, V).
-spec effective_features() -> map().
effective_features() ->
    Profile = current_profile(),
    {_, Features, _} = effective_policy_components(
        Profile,
        load_capability_config(),
        load_feature_config()
    ),
    Features.

%% Owned Journal ingress has no synchronous PostgreSQL read.
-spec cached_effective_features() -> {ok, map()} | {error, term()}.
cached_effective_features() ->
    case cached_effective_policy() of
        {ok, #{features := Features}} -> {ok, Features};
        {error, _} = Error -> Error
    end.

cached_effective_policy() ->
    case config_ds:cached_policy_values() of
        {ok, Values} ->
            case strict_cached_policy_inputs(Values) of
                {ok, Profile, Saved} ->
                    {ok, effective_from_configs(
                        Profile,
                        Saved,
                        snapshot_value(Values, <<"features">>, config_ds:env(features, undefined))
                    )};
                {error, _} = Error -> Error
            end;
        {error, _} = Error -> Error
    end.

snapshot_value(Values, Key, Default) ->
    case maps:get(Key, Values, null) of
        null -> Default;
        undefined -> Default;
        Value -> Value
    end.

-spec effective_plugins(map()) -> map().
effective_plugins(Features) ->
    maps:map(
        fun(_Name, Manifest) ->
            Enabled = lists:any(
                fun(FeatureKey) ->
                    maps:get(FeatureKey, Features, false)
                end,
                maps:get(feature_keys, Manifest, [])
            ),
            Manifest#{enabled => Enabled}
        end,
        imboy_plugin_registry:manifests()
    ).

-spec lease_rtc_enabled(term(), term(), term()) -> boolean().
lease_rtc_enabled(ProfileConfig, CapabilityConfig, FeatureConfig) ->
    #{features := Features} = effective_from_configs(
        ProfileConfig, CapabilityConfig, FeatureConfig
    ),
    maps:find(rtc, Features) =:= {ok, true}.

-spec effective_from_configs(term(), term(), term()) -> map().
effective_from_configs(ProfileConfig, CapabilityConfig, FeatureConfig) ->
    Profile = resolve_profile(ProfileConfig),
    {Capabilities, Features, Plugins} = effective_policy_components(
        Profile,
        CapabilityConfig,
        FeatureConfig
    ),
    #{
        profile => Profile,
        capabilities => Capabilities,
        features => Features,
        plugins => Plugins
    }.

-spec effective_view_from_configs(term(), term(), term()) -> map().
effective_view_from_configs(ProfileConfig, CapabilityConfig, FeatureConfig) ->
    Policy0 = effective_from_configs(ProfileConfig, CapabilityConfig, FeatureConfig),
    %% env override（IMBOY_E2EE_MODE 等）同样要作用到 view：/api/v1/app/policy
    %% 读这里，客户端据此决定是否加密（PolicyGate.requireReadyForSend）。
    %% 漏掉会让 disabled 部署下客户端仍拿到 DB 的 required，对端无设备密钥时
    %% E2EE 加密失败 fail-closed 拒发，C2C 文本消息发不出。与
    %% effective_capabilities/0 的 a7e78ace 修复保持同一 override 来源。
    Cap0 = maps:get(capabilities, Policy0, #{}),
    Features = maps:get(features, Policy0, #{}),
    %% E2EE 位门在环境覆写之后复判，客户端拿到的档位与服务端判定同源。
    Policy = Policy0#{
        capabilities => apply_e2ee_gate(apply_capability_env_override(Cap0), Features)
    },
    public_effective_policy(Policy).

-spec public_effective_policy(map()) -> map().
public_effective_policy(Policy) ->
    Plugins0 = maps:get(plugins, Policy, #{}),
    Plugins = maps:map(
        fun(_Name, Manifest) ->
            imboy_policy_codec:public_plugin_manifest(Manifest)
        end,
        Plugins0
    ),
    imboy_policy_codec:public_map(Policy#{plugins => Plugins}).

-spec capability_adjustments(map(), map()) -> map().
capability_adjustments(SavedCapabilities, EffectiveCapabilities) ->
    imboy_policy_adjustments:capability_adjustments(SavedCapabilities, EffectiveCapabilities).

-spec plugin_adjustments(map(), map(), map()) -> map().
plugin_adjustments(SavedPlugins, EffectivePlugins, EffectiveCapabilities) ->
    maps:fold(
        fun(Key, SavedValue, Acc) ->
            case plugin_adjustment(Key, SavedValue, EffectivePlugins, EffectiveCapabilities) of
                {ok, Adjustment} ->
                    Acc#{Key => Adjustment};
                error ->
                    Acc
            end
        end,
        #{},
        SavedPlugins
    ).

-spec plugin_adjustment(binary(), term(), map(), map()) -> {ok, map()} | error.
plugin_adjustment(Key, SavedValue, EffectivePlugins, EffectiveCapabilities) ->
    EffectiveEnabled = plugin_enabled_in_public_map(Key, EffectivePlugins),
    case SavedValue =:= true andalso EffectiveEnabled =:= false of
        true ->
            case plugin_constraint_adjustment(Key, EffectivePlugins, EffectiveCapabilities) of
                {ok, Constraint} ->
                    {ok, Constraint#{
                        saved => SavedValue,
                        effective => EffectiveEnabled
                    }};
                error ->
                    error
            end;
        false ->
            error
    end.

-spec feature_adjustments(map(), map(), map(), map()) -> map().
feature_adjustments(SavedFeatures, EffectiveFeatures, EffectivePlugins, EffectiveCapabilities) ->
    maps:fold(
        fun(Key, SavedValue, Acc) ->
            case
                feature_adjustment(
                    Key,
                    SavedValue,
                    EffectiveFeatures,
                    EffectivePlugins,
                    EffectiveCapabilities
                )
            of
                {ok, Adjustment} ->
                    Acc#{Key => Adjustment};
                error ->
                    Acc
            end
        end,
        #{},
        SavedFeatures
    ).

-spec feature_adjustment(binary(), term(), map(), map(), map()) -> {ok, map()} | error.
feature_adjustment(Key, SavedValue, EffectiveFeatures, EffectivePlugins, EffectiveCapabilities) ->
    Dependencies = feature_dependencies_for_key(Key),
    EffectiveValue = maps:get(Key, EffectiveFeatures, SavedValue),
    case
        SavedValue =/= EffectiveValue andalso SavedValue =:= true andalso EffectiveValue =:= false
    of
        true when Dependencies =/= [] ->
            {ok, #{
                saved => SavedValue,
                effective => EffectiveValue,
                reason => dependency,
                depends_on => Dependencies
            }};
        true ->
            case
                feature_plugin_constraint_adjustment(Key, EffectivePlugins, EffectiveCapabilities)
            of
                {ok, Constraint} ->
                    {ok, Constraint#{
                        saved => SavedValue,
                        effective => EffectiveValue
                    }};
                error ->
                    error
            end;
        false ->
            error
    end.

-spec feature_plugin_constraint_adjustment(binary(), map(), map()) -> {ok, map()} | error.
feature_plugin_constraint_adjustment(Key, EffectivePlugins, EffectiveCapabilities) ->
    case feature_name_from_public_key(Key) of
        undefined ->
            error;
        FeatureName ->
            case imboy_policy_catalog:feature_plugin_owner(FeatureName) of
                undefined ->
                    error;
                PluginName ->
                    plugin_constraint_adjustment(
                        PluginName, EffectivePlugins, EffectiveCapabilities
                    )
            end
    end.

-spec feature_dependencies_for_key(binary()) -> [binary()].
feature_dependencies_for_key(Key) ->
    try
        [
            atom_to_binary(Name, utf8)
         || Name <- imboy_policy_catalog:dependencies(binary_to_existing_atom(Key, utf8))
        ]
    catch
        error:badarg ->
            []
    end.

-spec saved_view_from_values(term(), map(), map()) -> map().
saved_view_from_values(Profile0, CapabilityOverrides, FeatureOverrides0) ->
    {SavedPlugins, SavedFeatures} = compact_saved_plugin_overrides(FeatureOverrides0),
    Profile = normalize_saved_profile_value(Profile0),
    Sections0 = maybe_put_saved_section(#{}, profile, Profile),
    Sections1 = maybe_put_saved_section(Sections0, capabilities, CapabilityOverrides),
    Sections2 = maybe_put_saved_section(Sections1, plugins, SavedPlugins),
    imboy_policy_codec:public_map(maybe_put_saved_section(Sections2, features, SavedFeatures)).

-spec normalize_saved_profile_value(term()) ->
    standard | audited | overseas_baseline | phase1_delivery | undefined.
normalize_saved_profile_value(undefined) ->
    undefined;
normalize_saved_profile_value(Value) ->
    case normalize_profile_input(Value) of
        {ok, Profile} ->
            Profile;
        error ->
            undefined
    end.

-spec resolve_profile(term()) ->
    standard | audited | overseas_baseline | phase1_delivery.
resolve_profile(ProfileConfig) ->
    case normalize_profile_input(ProfileConfig) of
        {ok, Profile} ->
            Profile;
        error ->
            imboy_profile_preset:current()
    end.

-spec effective_capabilities_for_profile(
    standard | audited | overseas_baseline | phase1_delivery, term()
) ->
    map().
effective_capabilities_for_profile(Profile, CapabilityConfig) ->
    Capabilities = normalized_configured_capabilities(Profile, CapabilityConfig),
    %% 构建期位门只依赖编译集与 profile 交付锁这两个静态事实，不读 features 配置：
    %% 无同步库读的租约签发路径（lease_encryption_modes/2）同样拿到归零后的能力位。
    case e2ee_compiled_for(Profile) of
        true -> Capabilities;
        false -> e2ee_off_capabilities(Capabilities)
    end.

normalized_configured_capabilities(Profile, CapabilityConfig) ->
    Defaults = normalize_capability_map(
        maps:get(capabilities, imboy_profile_preset:defaults(Profile), #{})
    ),
    Overrides = normalize_capability_map(CapabilityConfig),
    normalize_capabilities(maps:merge(Defaults, Overrides), Defaults).

configured_capabilities_for_profile(Profile, CapabilityConfig) ->
    Normalized = normalized_configured_capabilities(Profile, CapabilityConfig),
    Overrides = normalize_capability_map(CapabilityConfig),
    %% Normalization of storage=disabled must not erase an explicit
    %% contradictory required/compliance declaration before enforcement.
    Modes = maps:with([storage_mode, e2ee_mode], Overrides),
    maps:fold(
        fun(storage_mode, Value, Acc) ->
            Acc#{storage_mode => imboy_policy_normalize:normalize_storage_mode(
                Value, maps:get(storage_mode, Normalized, archived)
            )};
           (e2ee_mode, Value, Acc) ->
            Acc#{e2ee_mode => imboy_policy_normalize:normalize_e2ee_mode(
                Value, maps:get(e2ee_mode, Normalized, disabled)
            )}
        end,
        Normalized,
        Modes
    ).

-spec effective_policy_components(
    standard | audited | overseas_baseline | phase1_delivery, term(), term()
) ->
    {map(), map(), map()}.
effective_policy_components(Profile, CapabilityConfig, FeatureConfig) ->
    Capabilities = effective_capabilities_for_profile(Profile, CapabilityConfig),
    BaseFeatures = effective_features_for_profile(Profile, CapabilityConfig, FeatureConfig),
    {Features0, Plugins} = resolve_plugin_constraints(BaseFeatures, Capabilities),
    Features1 = apply_hard_off_feature_overrides(Capabilities, Features0),
    Features = apply_delivery_locked_features(Profile, Features1),
    %% 特性位最终为假（硬闸 / 交付锁 / 特性开关 / 插件约束 / 未编译）时能力位
    %% 同步归零：「E2EE 关」在任一派生路径上都是同一个状态。
    {apply_e2ee_gate(Capabilities, Features), Features, Plugins}.

%% @private 一期交付锁（Q02/主计划 §3）：delivery profile 下运行时
%% （DB saved / 远端 / 热重载配置）不得重新开启被锁特性。与 e2ee 硬闸
%% 同一时机（resolve_plugin_constraints 与硬闸之后执行）——旧缓存或
%% 远端全开配置不能把交付关闭面顶开（AC03）。
-spec apply_delivery_locked_features(atom(), map()) -> map().
apply_delivery_locked_features(Profile, Features) ->
    lists:foldl(
        fun(Name, Acc) -> maps:put(Name, false, Acc) end,
        Features,
        imboy_profile_preset:delivery_locked_features(Profile)
    ).

%% @private 白名单 profile 的缺省关闭：未出现在合并结果中的特性键显式
%% 压 false。否则未来新增的 plugin 键（未在 preset 枚举）会经
%% switch_enabled(undefined) -> true 的 fail-open 缺省回到开启态。
-spec apply_fail_closed_defaults(
    standard | audited | overseas_baseline | phase1_delivery, map()
) -> map().
apply_fail_closed_defaults(Profile, Merged) ->
    case imboy_profile_preset:fail_closed(Profile) of
        true ->
            lists:foldl(
                fun(Name, Acc) ->
                    case maps:is_key(Name, Acc) of
                        true ->
                            Acc;
                        false ->
                            maps:put(Name, false, Acc)
                    end
                end,
                Merged,
                feature_names()
            );
        false ->
            Merged
    end.

-spec apply_hard_off_feature_overrides(map(), map()) -> map().
%% @private 硬闸下的功能位强制关闭。
%%  `e2ee` 是客户端唯一可见的"整个功能开关"：/api/v1/app/features 与
%%  /api/v1/app/policy 的 features 都读本函数结果——客户端据此隐藏 E2EE 入口
%%  （设备密钥/密钥管理/合规审计密钥）；路由级 feature 门
%%  （imboy_feature:route_feature/2 把 e2ee_handler 归到 e2ee）也读它，因此
%%  密钥端点会被"端点开关 + 路由功能门"双层拦住。
%%  刻意放在 resolve_plugin_constraints 之后：这是部署级事实，saved 覆盖不得
%%  把它翻回 true（否则备份配置一恢复就把硬闸顶开）。
apply_hard_off_feature_overrides(Capabilities, Features) ->
    case hard_off_storage_mode(maps:get(storage_mode, Capabilities, archived)) of
        true -> maps:put(e2ee, false, Features);
        false -> Features
    end.

%% @private E2EE 位门：特性位为假时把加密能力位归零为明文档。
%%  e2ee_mode 一律 disabled；storage_mode 的两个 E2EE 存储档（secure_e2ee /
%%  compliance_e2ee）以"消息必为密文"为前提，E2EE 不可用时无法兑现，落回
%%  archived——保留会让"要求加密却无密钥面"的死锁复活。search / export /
%%  audit 约束保持 normalize 阶段按声明档位算出的结果，不因归零而放宽。
-spec apply_e2ee_gate(map(), map()) -> map().
apply_e2ee_gate(Capabilities, Features) ->
    case maps:get(e2ee, Features, false) of
        true -> Capabilities;
        false -> e2ee_off_capabilities(Capabilities)
    end.

%% @private 构建期事实：e2ee 已编译进本构建，且未被 profile 交付锁锁死。
-spec e2ee_compiled_for(standard | audited | overseas_baseline | phase1_delivery) -> boolean().
e2ee_compiled_for(Profile) ->
    imboy_feature:compiled(e2ee) andalso
        not lists:member(e2ee, imboy_profile_preset:delivery_locked_features(Profile)).

%% @private E2EE 关闭档的能力位形态。
-spec e2ee_off_capabilities(map()) -> map().
e2ee_off_capabilities(Capabilities) ->
    StorageMode =
        case maps:get(storage_mode, Capabilities, archived) of
            secure_e2ee -> archived;
            compliance_e2ee -> archived;
            Other -> Other
        end,
    Capabilities#{storage_mode => StorageMode, e2ee_mode => disabled}.

-spec effective_features_from_config(term()) -> map().
effective_features_from_config(FeatureConfig) ->
    effective_features_from_switches(normalize_feature_switches(FeatureConfig)).

-spec effective_features_for_profile(
    standard | audited | overseas_baseline | phase1_delivery, term(), term()
) ->
    map().
effective_features_for_profile(Profile, CapabilityConfig, FeatureConfig) ->
    Defaults = normalize_feature_switches(
        maps:get(features, imboy_profile_preset:defaults(Profile), #{})
    ),
    Overrides = normalize_feature_switches(FeatureConfig),
    %% 保留旧部署显式选择的加密策略。显式功能开关优先，缺省 optional 不算启用。
    E2ee =
        case maps:find(e2ee, Overrides) of
            {ok, Switch} -> Switch;
            error -> explicit_e2ee_policy(CapabilityConfig)
        end,
    Merged = (maps:merge(Defaults, Overrides))#{e2ee => E2ee},
    MergedWithMissing = apply_fail_closed_defaults(Profile, Merged),
    effective_features_from_config(MergedWithMissing).

explicit_e2ee_policy(Config) ->
    Caps = apply_capability_env_override(normalize_capability_map(Config)),
    Mode = imboy_policy_normalize:normalize_e2ee_mode(
        maps:get(e2ee_mode, Caps, disabled), disabled
    ),
    Storage = imboy_policy_normalize:normalize_storage_mode(
        maps:get(storage_mode, Caps, archived), archived
    ),
    Mode =/= disabled orelse Storage =:= secure_e2ee orelse Storage =:= compliance_e2ee.

-spec effective_features_from_switches(map()) -> map().
effective_features_from_switches(Features) ->
    maps:from_list([
        {Name, imboy_feature:compiled(Name) andalso feature_enabled(Name, Features)}
     || Name <- feature_names()
    ]).

-spec normalize_feature_switches(term()) -> map().
normalize_feature_switches(Features) ->
    lists:foldl(
        fun(FeatureName, Acc) ->
            case lookup_feature_switch(Features, FeatureName) of
                undefined ->
                    Acc;
                Value ->
                    maps:put(FeatureName, Value, Acc)
            end
        end,
        #{},
        feature_names()
    ).

-spec resolve_plugin_constraints(map(), map()) -> {map(), map()}.
resolve_plugin_constraints(Features, Capabilities) ->
    Plugins = effective_plugins(Features),
    DisabledFeatureKeys = plugin_constrained_feature_keys(Plugins, Capabilities),
    ForcedFeatures = disable_feature_keys(Features, DisabledFeatureKeys),
    case ForcedFeatures =:= Features of
        true ->
            {Features, Plugins};
        false ->
            resolve_plugin_constraints(ForcedFeatures, Capabilities)
    end.

-spec plugin_constrained_feature_keys(map(), map()) -> [atom()].
plugin_constrained_feature_keys(Plugins, Capabilities) ->
    lists:usort(
        lists:append([
            maps:get(feature_keys, Manifest, [])
         || {_PluginName, Manifest} <- maps:to_list(Plugins),
            maps:get(enabled, Manifest, false),
            plugin_constraint_violation_native(Manifest, Plugins, Capabilities) =/= none
        ])
    ).

-spec disable_feature_keys(map(), [atom()]) -> map().
disable_feature_keys(Features, FeatureKeys) ->
    lists:foldl(
        fun(FeatureKey, Acc) ->
            maps:put(FeatureKey, false, Acc)
        end,
        Features,
        FeatureKeys
    ).

-spec plugin_constraint_violation_native(map(), map(), map()) ->
    none | {dependency, [term()]} | {capability_constraint, map()}.
plugin_constraint_violation_native(Manifest, Plugins, Capabilities) ->
    case
        unsatisfied_plugin_dependencies_native(
            maps:get(depends_on_plugins, Manifest, []),
            Plugins
        )
    of
        [] ->
            case
                unmet_capability_requirements_native(
                    maps:get(requires_capabilities, Manifest, []),
                    Capabilities
                )
            of
                Requirements when map_size(Requirements) =:= 0 ->
                    none;
                Requirements ->
                    {capability_constraint, Requirements}
            end;
        Dependencies ->
            {dependency, Dependencies}
    end.

-spec unsatisfied_plugin_dependencies_native(term(), map()) -> [term()].
unsatisfied_plugin_dependencies_native(Dependencies, Plugins) ->
    [
        Dependency
     || Dependency <- normalize_dependency_list(Dependencies),
        not plugin_enabled_in_native_map(Dependency, Plugins)
    ].

-spec unmet_capability_requirements_native(term(), map()) -> map().
unmet_capability_requirements_native(Requirements, Capabilities) ->
    maps:from_list([
        {Key, Expected}
     || {Key, Expected} <- normalize_required_capabilities(Requirements),
        not capability_requirement_met(Expected, native_capability_value(Key, Capabilities))
    ]).

-spec normalize_dependency_list(term()) -> [term()].
normalize_dependency_list(Dependencies) when is_list(Dependencies) ->
    Dependencies;
normalize_dependency_list(_) ->
    [].

-spec normalize_required_capabilities(term()) -> [{term(), term()}].
normalize_required_capabilities(Requirements) when is_map(Requirements) ->
    maps:to_list(Requirements);
normalize_required_capabilities(Requirements) when is_list(Requirements) ->
    lists:foldl(
        fun(Item, Acc) ->
            case Item of
                {Key, Expected} ->
                    [{Key, Expected} | Acc];
                Key ->
                    [{Key, true} | Acc]
            end
        end,
        [],
        Requirements
    );
normalize_required_capabilities(_) ->
    [].

-spec plugin_enabled_in_native_map(term(), map()) -> boolean().
plugin_enabled_in_native_map(PluginRef, Plugins) ->
    case maps:find(normalize_plugin_ref(PluginRef), Plugins) of
        {ok, Manifest} ->
            maps:get(enabled, Manifest, false);
        error ->
            false
    end.

-spec native_capability_value(term(), map()) -> term().
native_capability_value(Key, Capabilities) ->
    maps:get(normalize_capability_ref(Key), Capabilities, undefined).

-spec capability_requirement_met(term(), term()) -> boolean().
capability_requirement_met(Expected, Actual) when is_list(Expected) ->
    case imboy_policy_codec:is_charlist(Expected) of
        true ->
            capability_requirement_met(checked_chars_to_binary(Expected), Actual);
        false ->
            lists:any(fun(Option) -> capability_requirement_met(Option, Actual) end, Expected)
    end;
capability_requirement_met(true, Actual) ->
    capability_truthy(Actual);
capability_requirement_met(false, Actual) ->
    Actual =:= false;
capability_requirement_met(Expected, Actual) ->
    normalize_requirement_value(Expected) =:= normalize_requirement_value(Actual).

-spec capability_truthy(term()) -> boolean().
capability_truthy(undefined) ->
    false;
capability_truthy(null) ->
    false;
capability_truthy(false) ->
    false;
capability_truthy(0) ->
    false;
capability_truthy(<<"false">>) ->
    false;
capability_truthy("false") ->
    false;
capability_truthy(_) ->
    true.

-spec normalize_requirement_value(term()) -> term().
normalize_requirement_value(Value) when is_list(Value) ->
    case imboy_policy_codec:is_charlist(Value) of
        true ->
            checked_chars_to_binary(Value);
        false ->
            [normalize_requirement_value(Item) || Item <- Value]
    end;
normalize_requirement_value(Value) ->
    Value.

%% Callers have already validated this list with is_charlist/1.
checked_chars_to_binary(Value) ->
    unicode:characters_to_binary(checked_chars(Value)).

-spec checked_chars(term()) -> unicode:charlist().
checked_chars([]) ->
    [];
checked_chars([Char | Rest]) when is_integer(Char), Char >= 0, Char =< 16#10FFFF ->
    [Char | checked_chars(Rest)].

-spec normalize_plugin_ref(term()) -> atom() | undefined.
normalize_plugin_ref(Key) when is_atom(Key) ->
    Key;
normalize_plugin_ref(Key) when is_binary(Key) ->
    try
        binary_to_existing_atom(Key, utf8)
    catch
        error:badarg ->
            undefined
    end;
normalize_plugin_ref(Key) when is_list(Key) ->
    case imboy_policy_codec:unicode_binary(Key) of
        {ok, Binary} -> normalize_plugin_ref(Binary);
        invalid_encoding -> undefined
    end;
normalize_plugin_ref(_) ->
    undefined.

-spec normalize_capability_ref(term()) -> atom() | undefined.
normalize_capability_ref(Key) when is_atom(Key) ->
    Key;
normalize_capability_ref(Key) when is_binary(Key) ->
    try
        binary_to_existing_atom(Key, utf8)
    catch
        error:badarg ->
            undefined
    end;
normalize_capability_ref(Key) when is_list(Key) ->
    case imboy_policy_codec:unicode_binary(Key) of
        {ok, Binary} -> normalize_capability_ref(Binary);
        invalid_encoding -> undefined
    end;
normalize_capability_ref(_) ->
    undefined.

-spec plugin_constraint_adjustment(term(), map(), map()) -> {ok, map()} | error.
plugin_constraint_adjustment(PluginRef, EffectivePlugins, EffectiveCapabilities) ->
    case plugin_manifest_by_public_ref(PluginRef) of
        undefined ->
            error;
        Manifest ->
            case
                unsatisfied_plugin_dependencies_public(
                    maps:get(depends_on_plugins, Manifest, []),
                    EffectivePlugins
                )
            of
                [] ->
                    case
                        unmet_capability_requirements_public(
                            maps:get(requires_capabilities, Manifest, []),
                            EffectiveCapabilities
                        )
                    of
                        Requirements when map_size(Requirements) =:= 0 ->
                            error;
                        Requirements ->
                            {ok, #{
                                reason => capability_constraint,
                                requires_capabilities => Requirements
                            }}
                    end;
                Dependencies ->
                    {ok, #{
                        reason => dependency,
                        depends_on_plugins => Dependencies
                    }}
            end
    end.

-spec unsatisfied_plugin_dependencies_public(term(), map()) -> [term()].
unsatisfied_plugin_dependencies_public(Dependencies, EffectivePlugins) ->
    [
        Dependency
     || Dependency <- normalize_dependency_list(Dependencies),
        not plugin_enabled_in_public_map(Dependency, EffectivePlugins)
    ].

-spec unmet_capability_requirements_public(term(), map()) -> map().
unmet_capability_requirements_public(Requirements, EffectiveCapabilities) ->
    maps:from_list([
        {Key, Expected}
     || {Key, Expected} <- normalize_required_capabilities(Requirements),
        not capability_requirement_met(
            Expected, maps:get(imboy_policy_codec:public_key(Key), EffectiveCapabilities, undefined)
        )
    ]).

-spec plugin_enabled_in_public_map(term(), map()) -> boolean().
plugin_enabled_in_public_map(PluginRef, EffectivePlugins) ->
    case maps:find(imboy_policy_codec:public_key(PluginRef), EffectivePlugins) of
        {ok, PluginState} when is_map(PluginState) ->
            to_boolean(
                maps:get(<<"enabled">>, PluginState, maps:get(enabled, PluginState, false)),
                false
            );
        _ ->
            false
    end.

-spec plugin_manifest_by_public_ref(term()) -> map() | undefined.
plugin_manifest_by_public_ref(PluginRef) ->
    case normalize_plugin_ref(PluginRef) of
        undefined ->
            undefined;
        PluginName ->
            imboy_plugin_registry:manifest(PluginName)
    end.

-spec feature_name_from_public_key(binary()) -> atom() | undefined.
feature_name_from_public_key(Key) ->
    case binary_to_atom_or_undefined(Key) of
        undefined ->
            undefined;
        FeatureName ->
            case lists:member(FeatureName, feature_names()) of
                true ->
                    FeatureName;
                false ->
                    undefined
            end
    end.

-spec binary_to_atom_or_undefined(binary()) -> atom() | undefined.
binary_to_atom_or_undefined(Key) ->
    try
        binary_to_existing_atom(Key, utf8)
    catch
        error:badarg ->
            undefined
    end.

-spec normalize_preview_capability_overrides(term()) -> map().
normalize_preview_capability_overrides(Value) ->
    case normalize_capability_payload(Value) of
        {ok, Capabilities} ->
            Capabilities;
        {error, _} ->
            #{}
    end.

-spec normalize_preview_feature_overrides(term()) -> map().
normalize_preview_feature_overrides(Value) ->
    case normalize_feature_payload(Value) of
        {ok, FeatureConfig} ->
            flatten_saved_feature_config(FeatureConfig);
        {error, _} ->
            #{}
    end.

%% @doc 委托至 imboy_feature 单一数据源，避免重复维护。
-spec feature_names() -> [atom()].
feature_names() ->
    imboy_feature:feature_names().

-spec feature_enabled(atom(), term()) -> boolean().
feature_enabled(FeatureName, Features) ->
    CurrentEnabled = switch_enabled(lookup_feature_switch(Features, FeatureName)),
    DependencyEnabled = lists:all(
        fun(Dependency) ->
            switch_enabled(lookup_feature_switch(Features, Dependency))
        end,
        imboy_policy_catalog:dependencies(FeatureName)
    ),
    CurrentEnabled andalso DependencyEnabled.

-spec lookup_feature_switch(term(), atom()) -> term().
lookup_feature_switch(Features, FeatureName) when is_map(Features) ->
    find_in_map(Features, candidate_keys(FeatureName));
lookup_feature_switch(Features, FeatureName) when is_list(Features) ->
    find_in_proplist(Features, candidate_keys(FeatureName));
lookup_feature_switch(_, _) ->
    undefined.

%% 委托至 imboy_policy_normalize（提取于 2026-06）
find_in_map(Features, Keys) -> imboy_policy_normalize:find_in_map(Features, Keys).
find_in_proplist(Features, Keys) -> imboy_policy_normalize:find_in_proplist(Features, Keys).
switch_enabled(Value) -> imboy_policy_normalize:switch_enabled(Value).
candidate_keys(Name) -> imboy_policy_normalize:candidate_keys(Name).
to_boolean(Value, Default) -> imboy_policy_normalize:to_boolean(Value, Default).

normalize_capability_map(V) -> imboy_policy_normalize:normalize_capability_map(V).
normalize_capabilities(C, D) -> imboy_policy_normalize:normalize_capabilities(C, D).
normalize_capability_payload(V) -> imboy_policy_normalize:normalize_capability_payload(V).
normalize_feature_payload(V) -> imboy_policy_normalize:normalize_feature_payload(V).

normalize_profile_input(V) -> imboy_policy_normalize:normalize_profile_input(V).

preview_adjustments_view(S, E) -> imboy_policy_view:preview_adjustments_view(S, E).
origins_view(S) -> imboy_policy_view:origins_view(S).
