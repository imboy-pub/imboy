-module(msg_journal_auth_lease).
-moduledoc """
Internal session, Web C2C receipt and ordinary human C2C-text authorization leases.
Verify authenticates a proof. The consumer must perform its ordered Journal
check (or append) before acting. Issuance never registers or revives a fence.
""".
-export([issue/4, issue/5, issue_heartbeat/3, issue_restricted_offline/3, verify/3, ra_proof/2]).
-on_load(init/0).

-ifdef(TEST).
-export([check_time/3]).
-endif.

-define(MAX_INT, 16#7fffffffffffffff).
-define(MAX_SKEW_MS, 5000).
-define(MAX_GRANT_SECONDS, 36000).
%% Ra proof window: the Journal machine version 59 ceiling (30 min outage +
%% 4 x 60 s client heartbeat interval). Must match imboy_journal_lease's
%% MAX_LEASE_MS_V2 or the journal rejects longer proofs.
-define(RA_PROOF_MS, 2040000).
-define(PURPOSE, <<"imboy/internal/native-chat-lease/v1">>).
-type issue_purpose() ::
    ordinary_session
    | web_c2c_receive
    | {ordinary_c2c_text, pos_integer()}
    | {organization_direct_text, pos_integer(), pos_integer()}
    | {webrtc, pos_integer(), binary()}.
-type purpose() :: issue_purpose() | ordinary_group_text.
-opaque lease() :: {map(), binary()}.
-export_type([lease/0, purpose/0, issue_purpose/0]).

init() ->
    %% A VM restart invalidates local deadlines in Erlang monotonic time.
    Key = {?MODULE, boot},
    case persistent_term:get(Key, undefined) of
        %% This also runs during embedded boot, before the crypto application.
        %% Uniqueness identifies the VM time domain. The HMAC key is separate.
        undefined ->
            persistent_term:put(Key, {erlang:system_time(nanosecond), make_ref()});
        _ ->
            ok
    end,
    ok.

%% Resolve active versions from Ra. Normal issuance never creates a scope.
-spec issue(map(), issue_purpose(), pos_integer(), pos_integer()) ->
    {ok, lease()} | {error, atom()}.
issue(State, Purpose, Ttl, Timeout) ->
    issue(State, Purpose, current, Ttl, Timeout).

-spec issue(map(), issue_purpose(), map() | current, pos_integer(), pos_integer()) ->
    {ok, lease()} | {error, atom()}.
issue(State, Purpose, WantedVersions, Ttl, Timeout) ->
    issue_with_read_budget(State, Purpose, WantedVersions, Ttl, Timeout, Timeout).

-spec issue_heartbeat(map(), pos_integer(), pos_integer()) -> {ok, lease()} | {error, atom()}.
issue_heartbeat(#{surface := web_human} = State, Ttl, Timeout) ->
    issue_with_read_budget(State, web_c2c_receive, current, Ttl, Timeout, min(1000, Timeout));
issue_heartbeat(State, Ttl, Timeout) ->
    issue_with_read_budget(State, ordinary_session, current, Ttl, Timeout, min(1000, Timeout)).

issue_with_read_budget(State, Purpose, WantedVersions, Ttl, Timeout, ReadBudget) when
    Purpose =/= ordinary_group_text,
    is_integer(Ttl),
    Ttl > 0,
    Ttl =< ?MAX_GRANT_SECONDS,
    is_integer(Timeout),
    Timeout > 0
->
    with_lease(Timeout, fun(Clock) ->
        pg_lease_grant(State, Purpose, WantedVersions, Ttl, ReadBudget, Clock)
    end);
issue_with_read_budget(_, _, _, _, _, _) ->
    {error, invalid_request}.

%% PG 事实门路径的签发回执；时间窗以 PG 墙钟纠偏（RefWall = DbWall，交给 sign_lease/3）。
pg_lease_grant(State, Purpose, WantedVersions, Ttl, ReadBudget, Clock) ->
    {Mono, Deadline, Wall} = Clock,
    {Scope, Ep, TkExp, Peer} = identity(State, Purpose),
    #{actor := Uid, device := Did} = Scope,
    %% Obtain authoritative PG facts first. Only after user/device/session/
    %% relation/denylist/policy checks pass may missing Journal fences be
    %% initialized; an existing revoked fence is never revived.
    PolicyContext = frozen_policy_context(Purpose),
    case read_authorization(Purpose, State, Uid, Did, Ep, Peer, Mono + ReadBudget) of
        {ok, #{now_ms := DbWall} = Facts} ->
            require(abs(DbWall - Wall) =< ?MAX_SKEW_MS, clock_uncertain),
            Versions = versions(Scope, WantedVersions, Deadline),
            validate_versions(Scope, Versions),
            ConfirmedFacts = confirm_authorization(
                Purpose, State, Uid, Did, Ep, Peer, Deadline, Facts
            ),
            Modes = bind_frozen_policy(policy(Purpose, ConfirmedFacts), PolicyContext),
            ok = check_policy(Purpose, Modes),
            Base = {Scope, Ep, TkExp, Purpose, State},
            {ok, {Base, Modes, Versions, Ttl, DbWall}};
        {error, unavailable} ->
            {error, lease_storage_unavailable};
        {error, Reason} ->
            {error, Reason}
    end.

%% PG30 W-1 停库冷重连（IMBOY-PG30-RELEASE-REKEY-20261215）：PG 不可读时无法
%% 走 read_authorization 事实门，但「Ra fence 已为该会话记录 active 版本」本身
%% 就是该会话曾在 PG 校验通过并签发过租约的机器状态证明。此时凭
%% current_lease_versions 的当前 fence 版本重签受限会话租约：
%% - 任一 fence 为 {V, revoked} 或缺失（含全新会话）→ read_versions 返回
%%   lease_fence_mismatch → {error, denied}（fail-closed，撤权永不复活）；
%% - c2c 发送面不受此租约影响：c2c_send 租约需要 PG 事实（subject/relation
%%   fence），停库期不可签发，冷会话发送保持拒绝。
%% 目的按 surface 取：native 会话 → ordinary_session；web_human 会话 → web_c2c_receive
%% （两类会话共用 session fences，binding 取各自的 purpose_binding；web 冷重连在
%% auth_ds web_reconnect 路径也调用 reconnect_http → 本函数，不能再用 ordinary_session
%% 造成 invalid_session）。policy 对两者均为 undefined（会话租约不带策略字段）。
-spec issue_restricted_offline(map(), pos_integer(), pos_integer()) ->
    {ok, lease()} | {error, term()}.
issue_restricted_offline(State, Ttl, Timeout) when
    is_integer(Ttl),
    Ttl > 0,
    Ttl =< ?MAX_GRANT_SECONDS,
    is_integer(Timeout),
    Timeout > 0
->
    with_lease(Timeout, fun(Clock) -> offline_lease_grant(State, Ttl, Timeout, Clock) end);
issue_restricted_offline(_, _, _) ->
    {error, invalid_request}.

%% W-1 停库冷重连路径的签发回执；无 PG 墙钟可纠偏，RefWall 取本机墙钟。
offline_lease_grant(State, Ttl, Timeout, Clock) ->
    {_Mono, _Deadline, Wall} = Clock,
    Purpose = restricted_offline_purpose(State),
    {Scope, Ep, TkExp, _Peer} = identity(State, Purpose),
    Base = {Scope, Ep, TkExp, Purpose, State},
    case msg_journal_route_ops:current_lease_versions(session, maps:remove(aud, Scope), Timeout) of
        %% wal_owner_command 形态：{ok, MachineReply, Leader}
        {ok, {ok, Versions}, _Leader} when is_map(Versions), map_size(Versions) > 0 ->
            validate_versions(Scope, Versions),
            {ok, {Base, undefined, Versions, Ttl, Wall}};
        {ok, {error, lease_fence_mismatch}, _Leader} ->
            %% 撤权 fence 或全新会话：一律拒绝（fail-closed）。
            {error, denied};
        {ok, {error, unavailable}, _Leader} ->
            {error, lease_storage_unavailable};
        {ok, {error, Reason}, _Leader} ->
            {error, Reason};
        _Other ->
            %% wal-owner/transport 层失败（选举、超时等）：停库语义不可得。
            {error, lease_storage_unavailable}
    end.

%% 两条签发路径的公共外壳：统一时钟（单调起点、截止、墙钟），Body 产出签发回执
%% Grant 或 {error, Reason}；deny 归一为 {error, Why}，其余异常兜底为 unavailable。
with_lease(Timeout, Body) ->
    try
        Mono = erlang:monotonic_time(millisecond),
        Deadline = Mono + Timeout,
        Wall = erlang:system_time(millisecond),
        Clock = {Mono, Deadline, Wall},
        case Body(Clock) of
            {ok, Grant} -> sign_lease(Grant, Clock, signing_key());
            {error, Reason} -> {error, Reason}
        end
    catch
        error:{deny, Why} -> {error, Why};
        _:_ -> {error, unavailable}
    end.

%% 签发收尾（两条路径的唯一汇合点）：按 Ttl 定时间窗——Iat 取本机与参考墙钟较小者、
%% 到期基准取较大者——随后组 proof 与 claims → 时间校验 → 有界 Ra 激活 proof →
%% 再校验 → 签名。
sign_lease(Grant, Clock, Key) ->
    {Base, Policy, Versions, Ttl, RefWall} = Grant,
    {Scope, Ep, TkExp, Purpose, State} = Base,
    {Mono, Deadline, Wall} = Clock,
    Iat = min(Wall, RefWall),
    Exp = min(Iat + Ttl * 1000, TkExp * 1000),
    Proof = Scope#{versions => Versions, issued_at_ms => Iat, expires_at_ms => Exp},
    Claims = #{
        proof => Proof,
        binding => purpose_binding(Purpose, State),
        policy => Policy,
        session_epoch => Ep,
        access_expires_at => TkExp,
        boot => persistent_term:get({?MODULE, boot}),
        until_mono => Mono + Exp - max(Wall, RefWall)
    },
    ok = check_time(Claims),
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    require(Remaining > 0, unavailable),
    ok = active(ra_proof(Proof, Wall), Remaining),
    require(erlang:monotonic_time(millisecond) < Deadline, unavailable),
    ok = check_time(Claims),
    {ok, {Claims, signature(Claims, Key)}}.

restricted_offline_purpose(#{surface := web_human}) -> web_c2c_receive;
restricted_offline_purpose(_) -> ordinary_session.

read_authorization(web_c2c_receive, #{device_session_id := Row}, Uid, Did, Ep, 0, Deadline) ->
    msg_journal_lease_repo:read_web_session(Uid, Did, Ep, Row, Deadline);
read_authorization(
    {organization_direct_text, Conv, _}, _State, Uid, Did, Ep, Peer, Deadline
) ->
    msg_journal_lease_repo:read_organization_direct(Uid, Did, Ep, Peer, Conv, Deadline);
read_authorization({webrtc, _, _}, _State, Uid, Did, Ep, Peer, Deadline) ->
    msg_journal_lease_repo:read_rtc(Uid, Did, Ep, Peer, Deadline);
read_authorization(_, _State, Uid, Did, Ep, Peer, Deadline) ->
    msg_journal_lease_repo:read(Uid, Did, Ep, Peer, Deadline).

confirm_authorization(Purpose, State, Uid, Did, Ep, Peer, Deadline, _) when
    Purpose =:= web_c2c_receive; element(1, Purpose) =:= webrtc
->
    %% Recheck the device row after Ra resolved the fence versions.
    case read_authorization(Purpose, State, Uid, Did, Ep, Peer, Deadline) of
        {ok, #{now_ms := DbWall} = Facts} ->
            require(abs(DbWall - erlang:system_time(millisecond)) =< ?MAX_SKEW_MS, clock_uncertain),
            Facts;
        {error, unavailable} ->
            error({deny, lease_storage_unavailable});
        {error, Reason} ->
            error({deny, Reason})
    end;
confirm_authorization(_, _, _, _, _, _, _, Facts) ->
    Facts.

-spec verify(lease(), map(), purpose()) -> {ok, map()} | {error, atom()}.
verify(
    {
        #{proof := Proof, session_epoch := Ep, access_expires_at := TkExp, boot := Boot} = Claims,
        Sig
    },
    State,
    Purpose
) when
    is_binary(Sig), byte_size(Sig) =:= 32
->
    try
        {Scope, Ep, TkExp, _} = identity(State, Purpose),
        require(Boot =:= persistent_term:get({?MODULE, boot}), foreign_lease),
        require(crypto:hash_equals(Sig, signature(Claims, signing_key())), invalid_signature),
        Scope = maps:without([versions, issued_at_ms, expires_at_ms], Proof),
        require(maps:get(binding, Claims, chat) =:= purpose_binding(Purpose, State), invalid_scope),
        ok = check_policy(Purpose, maps:get(policy, Claims)),
        Wall = erlang:system_time(millisecond),
        ok = check_time(Claims, Wall, erlang:monotonic_time(millisecond)),
        {ok, ra_proof(Proof, Wall)}
    catch
        error:{deny, Why} -> {error, Why};
        _:_ -> {error, invalid_lease}
    end;
verify(_, _, _) ->
    {error, invalid_lease}.

identity(
    #{
        auth_did := Did,
        current_uid := Uid,
        token_type := <<"tk">>,
        session_epoch := Ep,
        journal_session_id := Sid,
        token_expire_at := TkExp
    } = State,
    Purpose
) ->
    require(
        authorized_surface(State, Purpose) andalso
            is_binary(Did) andalso byte_size(Did) > 0 andalso byte_size(Did) =< 256 andalso
            is_binary(Sid) andalso byte_size(Sid) =:= 64 andalso
            positive(Uid) andalso positive(Ep) andalso positive(TkExp),
        invalid_session
    ),
    Tenant =
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, T}} when is_binary(T), byte_size(T) > 0, byte_size(T) =< 128 -> T;
            _ -> error({deny, tenant_unavailable})
        end,
    Base = #{tenant => Tenant, actor => Uid, device => Did, session => Sid},
    case Purpose of
        Purpose when
            Purpose =:= ordinary_session;
            Purpose =:= ordinary_group_text;
            Purpose =:= web_c2c_receive
        ->
            {Base#{aud => session}, Ep, TkExp, 0};
        {ordinary_c2c_text, Peer} ->
            require(positive(Peer) andalso Peer =/= Uid, invalid_scope),
            {Base#{aud => c2c_send, subject => Peer}, Ep, TkExp, Peer};
        {organization_direct_text, Conv, Peer} ->
            require(
                positive(Conv) andalso positive(Peer) andalso Peer =/= Uid, invalid_scope
            ),
            {Base#{aud => c2c_send, subject => Peer}, Ep, TkExp, Peer};
        {webrtc, Peer, CallId} ->
            require(
                positive(Peer) andalso Peer =/= Uid andalso is_binary(CallId) andalso
                    byte_size(CallId) > 0 andalso byte_size(CallId) =< 128,
                invalid_scope
            ),
            {Base#{aud => c2c_send, subject => Peer}, Ep, TkExp, Peer};
        _ ->
            error({deny, invalid_scope})
    end;
identity(_, _) ->
    error({deny, invalid_session}).

authorized_surface(
    #{
        surface := web_human,
        jwt_purpose := web_human,
        web_auth := AuthMode,
        auth_did := Did,
        current_did := Did,
        device_session_id := Row
    } = State,
    web_c2c_receive
) when
    AuthMode =:= ws;
    AuthMode =:= access,
    (map_get(action, State) =:= offline orelse
        map_get(action, State) =:= offline_ack)
->
    positive(Row);
authorized_surface(_, web_c2c_receive) ->
    false;
authorized_surface(State, _) ->
    maps:get(surface, State, native) =/= web_human.

purpose_binding(web_c2c_receive, #{device_session_id := Row}) -> {web_c2c_receive, Row};
purpose_binding({organization_direct_text, Conv, Peer}, _) -> {organization_direct, Conv, Peer};
purpose_binding({webrtc, _Peer, CallId}, _) -> {webrtc, CallId};
purpose_binding(_, _) -> chat.

versions(#{aud := Aud} = Scope, current, Deadline) ->
    Remaining = Deadline - erlang:monotonic_time(millisecond),
    require(Remaining > 0, unavailable),
    case msg_journal_route_ops:ensure_lease_versions(Aud, maps:remove(aud, Scope), Remaining) of
        {ok, {ok, V}, _} -> V;
        {ok, {error, _}, _} -> error({deny, fence_rejected});
        _ -> error({deny, unavailable})
    end;
versions(_, V, _) ->
    V.

validate_versions(#{aud := Aud}, Versions) when is_map(Versions) ->
    Keys =
        case Aud of
            session -> [actor, device, session];
            c2c_send -> [actor, device, session, subject, forward, reverse]
        end,
    require(
        map_size(Versions) =:= length(Keys) andalso
            lists:all(fun(K) -> positive(maps:get(K, Versions, undefined)) end, Keys),
        invalid_versions
    );
validate_versions(_, _) ->
    error({deny, invalid_versions}).

%% Capture before the actual primary-PG read and bind only an unchanged
%% local context afterwards. This evidence is part of the separately signed
%% group or personal-peer lease; offline issuance and other purposes never invent it.
frozen_policy_context(Purpose) when Purpose =:= ordinary_session; element(1, Purpose) =:= ordinary_c2c_text ->
    try config_ds:frozen_policy_context()
    catch
        Class:_ ->
            logger:warning("Frozen policy lease context read failed class=~p", [Class]),
            undefined
    end;
frozen_policy_context(_) -> undefined.

bind_frozen_policy(#{group_policy_frozen := true} = Modes, Context) when is_map(Context) ->
    bind_frozen_context(Modes, Context, ordinary_session);
bind_frozen_policy(#{c2c_policy_frozen := Peer} = Modes, Context)
        when is_integer(Peer), Peer > 0, is_map(Context) ->
    bind_frozen_context(Modes, Context, {ordinary_c2c_text, Peer});
bind_frozen_policy(Modes, _) -> Modes.

bind_frozen_context(Modes, Context, Purpose) ->
    case frozen_policy_context(Purpose) of
        Context -> Modes#{frozen_policy_binding => Context};
        _ -> Modes
    end.

policy(ordinary_session, #{group_policy_frozen := true} = Facts) ->
    (encryption_modes(Facts))#{group_policy_frozen => true};
policy(web_c2c_receive, _) ->
    undefined;
policy(ordinary_session, _) ->
    undefined;
policy({ordinary_c2c_text, Peer}, #{group_policy_frozen := true} = Facts) ->
    %% The fence name is historical. Its database trigger freezes the global
    %% profile/capabilities, and this specific peer read proved it independently.
    (encryption_modes(Facts))#{c2c_policy_frozen => Peer};
policy({ordinary_c2c_text, _}, Facts) ->
    encryption_modes(Facts);
policy({organization_direct_text, _, _}, Facts) ->
    encryption_modes(Facts);
policy({webrtc, _, _}, #{
    profile := Profile, capabilities := Capabilities, features := Features
}) when is_list(Features) ->
    case setting(Features, features, #{}) of
        FeatureConfig when is_map(FeatureConfig) ->
            #{
                rtc => imboy_policy:lease_rtc_enabled(
                    setting(Profile, product_profile, standard),
                    setting(Capabilities, capabilities, #{}),
                    FeatureConfig
                )
            };
        _ ->
            #{rtc => false}
    end;
policy({webrtc, _, _}, _) ->
    #{rtc => false}.

encryption_modes(#{profile := P, capabilities := C}) ->
    imboy_policy:lease_encryption_modes(
        setting(P, product_profile, standard), setting(C, capabilities, #{})
    ).

check_policy(web_c2c_receive, _) ->
    ok;
check_policy(ordinary_session, _) ->
    ok;
check_policy(ordinary_group_text, #{group_policy_frozen := true} = Modes) ->
    require(imboy_policy:frozen_group_lease_allows_plaintext(Modes), plaintext_forbidden);
check_policy(ordinary_group_text, _) ->
    error({deny, plaintext_policy_unavailable});
check_policy({ordinary_c2c_text, Peer}, #{c2c_policy_frozen := _} = Modes) ->
    require(imboy_policy:frozen_c2c_lease_allows_plaintext(Modes, Peer), plaintext_forbidden);
check_policy({ordinary_c2c_text, _}, Modes) ->
    require(imboy_policy:lease_allows_plaintext(Modes), plaintext_forbidden);
%% Enterprise direct conversations decide plaintext vs ciphertext per message
%% according to the deployment policy at admission; both forms share this lease.
check_policy({organization_direct_text, _, _}, _Modes) ->
    ok;
check_policy({webrtc, _, _}, Modes) ->
    require(Modes =:= #{rtc => true}, rtc_unavailable).

setting([], Key, Default) -> application:get_env(imboy, Key, Default);
setting([Bin], _, _) when is_binary(Bin) -> jsone:decode(Bin, [{object_format, map}]).

check_time(Claims) ->
    check_time(Claims, erlang:system_time(millisecond), erlang:monotonic_time(millisecond)).

check_time(
    #{
        proof := #{issued_at_ms := I, expires_at_ms := E},
        access_expires_at := TkExp,
        until_mono := M
    },
    Wall,
    Mono
) ->
    require(
        I > 0 andalso E > I andalso E - I =< ?MAX_GRANT_SECONDS * 1000 andalso E =< TkExp * 1000 andalso
            Wall >= I andalso Wall < E andalso Mono < M,
        expired
    ).

%% Derive a bounded Ra proof from the already authenticated PG grant.
%% The original grant retains its absolute and monotonic deadlines. The
%% overlap tolerates clock skew without moving issuance before the grant.
ra_proof(#{issued_at_ms := Issued, expires_at_ms := Expires} = Proof, Wall) ->
    case Expires - Issued =< ?RA_PROOF_MS of
        true ->
            Proof;
        false ->
            Start = max(Issued, Wall - ?MAX_SKEW_MS),
            Proof#{issued_at_ms => Start, expires_at_ms => min(Expires, Start + ?RA_PROOF_MS)}
    end.

active(#{aud := Aud} = Proof, Timeout) ->
    Result =
        case Aud of
            session -> msg_journal_route_ops:check_session_lease(Proof, Timeout);
            c2c_send -> msg_journal_route_ops:check_c2c_lease(Proof, Timeout)
        end,
    case Result of
        {ok, ok, _} -> ok;
        {ok, {error, _}, _} -> error({deny, fence_rejected});
        _ -> error({deny, unavailable})
    end.

signing_key() ->
    case config_ds:env(jwt_key, undefined) of
        K when is_binary(K), byte_size(K) >= 32 -> crypto:mac(hmac, sha256, K, ?PURPOSE);
        _ -> error({deny, signing_key_unavailable})
    end.

signature(Claims, Key) ->
    crypto:mac(hmac, sha256, Key, term_to_binary({?PURPOSE, Claims}, [deterministic])).
positive(I) -> is_integer(I) andalso I > 0 andalso I =< ?MAX_INT.
require(true, _) -> ok;
require(false, R) -> error({deny, R}).
