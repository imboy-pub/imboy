-module(eb_asset_upload_session_app).
%% Enterprise upload preparation, resume, renewal and direct confirmation.
%% Data-changing operations retain their caller/subject gates and port boundaries.
-export([request_presign/2, session_status/2, session_renew/2, confirm_direct/2]).

-define(DEFAULT_UPLOAD_TTL_SEC, 900).
-define(MAX_UPLOAD_TTL_SEC, 3600).
%% V5 会话绝对 deadline（02 §143：登记 DB 时间 + 2h，不可延长）。
-define(V5_EB_SESSION_DEADLINE_SEC, 7200).

%% 1b. V5 会话协议（02 §137/§143）：status 只读回查、renew 单调续期

%% @doc 会话回查：Params 需 `workspace_id` + (`asset_id` | `client_upload_id`)
%% + actor/auth/store 端口（与 presign 同门）。只读，响应绝不含能力。
session_status(OrgId, #{object_key := Key} = Params) when is_binary(Key) ->
    direct_action(OrgId, Params, status);
session_status(OrgId, Params) ->
    with_authorized_session(OrgId, Params, fun(_Org, _Ws, AssetId, Row, _Cid) ->
        {ok, v5_status_view(AssetId, Row)}
    end).

%% @doc 续期：min(now+既有TTL, deadline) 冻结后单调提交，COMMIT 后按已
%% 提交绝对值重新 mint upload_ref（不延长 deadline；终态/越期 fail-closed）。
session_renew(OrgId, #{object_key := Key} = Params) when is_binary(Key) ->
    direct_action(OrgId, Params, renew);
session_renew(OrgId, Params) ->
    with_authorized_session(OrgId, Params, fun(Org, Ws, AssetId, Row, _Cid) ->
        case maps:get(<<"protocol">>, registration_map(Row), undefined) of
            <<"direct-v1">> -> {error, {invalid_argument, object_key}};
            _ -> legacy_session_renew(Org, Ws, AssetId, Row, Params)
        end
    end).

legacy_session_renew(Org, Ws, AssetId, Row, Params) ->
    Deadline = eb_deadline_sec(Row),
    Now = (eb_asset_request_context:port(Params, clock)):now(),
    case Now >= Deadline of
        true ->
            {error, session_expired};
        false ->
            NewExpiry = min(Now + upload_ttl_value(Params), Deadline),
            Asset = eb_asset_request_context:port(Params, asset),
            case Asset:renew_session(Org, Ws, AssetId, NewExpiry) of
                {ok, #{committed_expires_at := Committed}} ->
                    case v5_session_mint(Org, Params, AssetId, Row, Now, Committed) of
                        {ok, Token} ->
                            Base = v5_status_view(AssetId, Row),
                            {ok, Base#{
                                upload_ref => Token,
                                upload => #{
                                    method => <<"PUT">>, token => Token, expires_at => Committed
                                },
                                expires_at => Committed,
                                renewed => true,
                                can_resume => true,
                                retry_action => <<"resume_same_asset">>
                            }};
                        {error, _} = Err ->
                            Err
                    end;
                {error, not_renewable} ->
                    {error, session_not_renewable};
                {error, Reason} ->
                    {error, Reason}
            end
    end.

%% 会话定位 + 授权门（复用 presign 同一 scope 门），然后执行回调。
with_authorized_session(OrgId, Params, Fun) ->
    case eb_asset_request_context:actor_scope(Params) of
        {error, _} = Err ->
            Err;
        {ok, Actor} ->
            locate_session(OrgId, Params, fun(Org, Ws, AssetId, Row, Cid) ->
                Registration = registration_map(Row),
                Expected =
                    case maps:get(<<"protocol">>, Registration, undefined) of
                        <<"direct-v1">> -> direct_subject(Org, Actor, Params);
                        _ -> eb_asset_request_context:registration_subject(Org, Actor, Params)
                    end,
                case
                    maps:get(<<"subject">>, Registration, undefined) =:= Expected andalso
                        maps:get(client_upload_id, Params, maps:get(<<"client_upload_id">>, Row)) =:=
                            maps:get(<<"client_upload_id">>, Row)
                of
                    false ->
                        {error, not_found};
                    true ->
                        Args = #{
                            actor => Actor, ws => Ws, conv => maps:get(<<"conversation_id">>, Row)
                        },
                        case
                            presign_scope_check(
                                eb_asset_request_context:port(Params, auth),
                                eb_asset_request_context:port(Params, store),
                                Org,
                                Args
                            )
                        of
                            ok -> Fun(Org, Ws, AssetId, Row, Cid);
                            {error, _} = Err -> Err
                        end
                end
            end)
    end.

%% Resolve by the tenant-qualified logical key, then authorize the current actor
%% against the frozen registration and the current conversation scope.
direct_action(Org, #{workspace_id := Ws, object_key := Key} = Params, Operation) ->
    Prefix =
        <<"enterprise/", (integer_to_binary(Org))/binary, "/", (integer_to_binary(Ws))/binary,
            "/">>,
    Len = byte_size(Prefix),
    case Key of
        <<Prefix:Len/binary, Tail/binary>> when byte_size(Tail) > 0, byte_size(Tail) =< 19 ->
            try binary_to_integer(Tail) of
                Id when Id > 0, Id =< 9223372036854775807 ->
                    with_authorized_session(
                        Org,
                        maps:remove(client_upload_id, Params#{asset_id => Id}),
                        fun(_, _, _, Row, _) ->
                            case
                                {
                                    maps:get(<<"protocol">>, registration_map(Row), undefined),
                                    maps:get(<<"object_key">>, Row),
                                    maps:get(<<"lifecycle_state">>, Row, undefined)
                                }
                            of
                                {<<"direct-v1">>, Key, <<"live">>} ->
                                    direct_operation(Operation, Org, Ws, Row, Params);
                                _ ->
                                    {error, not_found}
                            end
                        end
                    );
                _ ->
                    {error, not_found}
            catch
                error:badarg -> {error, not_found}
            end;
        _ ->
            {error, not_found}
    end.

direct_operation(status, _, _, #{<<"object_key">> := Key}, Params) ->
    direct_view(Key, maps:get(attempt_id, Params, undefined));
direct_operation(renew, _, _, Row, _) ->
    Key = maps:get(<<"object_key">>, Row),
    case attach_direct_logic:renew_grant(Key, maps:get(<<"object_hash">>, Row)) of
        {error, illegal_state_or_winner} ->
            case direct_view(Key) of
                {ok, #{direct_state := <<"CONFIRMED">>}} = Confirmed -> Confirmed;
                _ -> {error, direct_attempt_rejected}
            end;
        {error, illegal_state} ->
            {error, session_not_renewable};
        Result ->
            project_grant(Result)
    end;
direct_operation(confirm, Org, Ws, Row, Params) ->
    Key = maps:get(<<"object_key">>, Row),
    case {maps:get(<<"status">>, Row), maps:get(attempt_id, Params, undefined)} of
        {<<"active">>, _} ->
            direct_public(Org, Ws, Row, Params);
        {_, N} when is_integer(N), N > 0 ->
            case finalize_or_replay(Key, N) of
                {ok, #{state := <<"CONFIRMED">>}} -> bind_direct_asset(Org, Ws, Row, Params);
                {ok, _} -> {error, proof_pending};
                Error -> Error
            end;
        _ ->
            bind_direct_asset(Org, Ws, Row, Params)
    end.

finalize_or_replay(Key, Attempt) ->
    case direct_view(Key, Attempt) of
        {ok, #{direct_state := <<"CONFIRMED">>}} ->
            {ok, #{state => <<"CONFIRMED">>}};
        {ok, #{attempt_state := <<"REJECTED">>}} ->
            {error, direct_attempt_rejected};
        {ok, #{attempt_state := <<"CREATED">>}} ->
            case attach_direct_logic:finalize(Key, Attempt) of
                {error, attempt_not_dispatchable} ->
                    follow_attempt(Key, Attempt);
                {error, _} = Error ->
                    case direct_view(Key, Attempt) of
                        {ok, #{attempt_state := <<"REJECTED">>}} ->
                            {error, direct_attempt_rejected};
                        _ ->
                            Error
                    end;
                Result ->
                    Result
            end;
        {ok, _} ->
            {error, proof_pending};
        Error ->
            Error
    end.

follow_attempt(Key, Attempt) ->
    case direct_view(Key, Attempt) of
        {ok, #{direct_state := <<"CONFIRMED">>}} -> {ok, #{state => <<"CONFIRMED">>}};
        {ok, #{attempt_state := <<"REJECTED">>}} -> {error, direct_attempt_rejected};
        {ok, _} -> {error, proof_pending};
        Error -> Error
    end.

direct_view(Key) ->
    direct_view(Key, undefined).

direct_view(Key, RequestedAttempt) ->
    %% Direct EB reservations use the fixed internal creator 0; only the
    %% authenticated, tenant-scoped caller above reaches this projection.
    case attach_direct_logic:status(Key, 0) of
        {ok, #{state := Direct, session_state := Session} = Status} ->
            Attempts = maps:get(attempts, Status, []),
            Latest = lists:foldl(fun(#{attempt_id := N}, Max) -> max(N, Max) end, 0, Attempts),
            Selected =
                case RequestedAttempt of
                    undefined -> Latest;
                    N -> N
                end,
            Base = #{
                object_key => Key,
                session_state => Session,
                direct_state => Direct,
                attempt_id =>
                    case Latest of
                        0 -> null;
                        _ -> Latest
                    end
            },
            case [State || #{attempt_id := Id, state := State} <- Attempts, Id =:= Selected] of
                [AttemptState] ->
                    {ok, Base#{attempt_status_id => Selected, attempt_state => AttemptState}};
                _ ->
                    {ok, Base}
            end;
        Error ->
            Error
    end.

initial_grant(Key, Args) ->
    case direct_view(Key) of
        {ok, #{direct_state := <<"RESERVED">>}} ->
            case
                attach_direct_logic:declare(
                    Key, maps:get(hash, Args), maps:get(size, Args), maps:get(mime, Args)
                )
            of
                ok -> project_grant(attach_direct_logic:grant(Key, maps:get(hash, Args)));
                Error -> Error
            end;
        {ok, #{direct_state := <<"DECLARED">>}} ->
            project_grant(attach_direct_logic:grant(Key, maps:get(hash, Args)));
        Existing ->
            Existing
    end.

project_grant({ok, #{object_key := Key, attempt_id := No, grant := Grant}}) ->
    Upload = (maps:with([transport, method, url, expires_in], Grant))#{
        required_headers => maps:from_list(maps:get(required_headers, Grant))
    },
    {ok, #{
        object_key => Key,
        attempt_id => No,
        session_state => <<"GRANTED">>,
        direct_state => <<"GRANTED">>,
        upload => Upload
    }};
project_grant({ok, #{object_key := Key}}) ->
    direct_view(Key);
project_grant(Error) ->
    Error.

bind_direct_asset(Org, Ws, Row, Params) ->
    Subject = maps:get(<<"subject">>, registration_map(Row)),
    case
        eb_asset_direct:bind_confirmed(
            Org,
            Ws,
            maps:get(<<"id">>, Row),
            maps:get(<<"object_key">>, Row),
            Subject,
            maps:get(<<"mime">>, Row),
            60000
        )
    of
        {ok, _} -> direct_public(Org, Ws, Row, Params);
        Error -> Error
    end.

direct_public(Org, Ws, Row, Params) ->
    Asset = eb_asset_request_context:port(Params, asset),
    case Asset:fetch_asset(Org, Ws, maps:get(<<"id">>, Row)) of
        {ok, #{status := active} = Active} -> {ok, eb_asset_content:public_asset_view(Active)};
        {ok, _} -> {error, proof_pending};
        Error -> Error
    end.

registration_map(Row) ->
    case maps:get(<<"upload_registration">>, Row, undefined) of
        B when is_binary(B) -> jsone:decode(B);
        M when is_map(M) -> M;
        _ -> #{}
    end.

direct_subject(Org, #{kind := contact} = Actor, Params) ->
    (eb_asset_request_context:registration_subject(Org, Actor, Params))#{
        <<"token_id">> => maps:get(visitor_token_id, Params),
        <<"installation_id">> => maps:get(visitor_installation_id, Params)
    };
direct_subject(Org, Actor, Params) ->
    eb_asset_request_context:registration_subject(Org, Actor, Params).

locate_session(OrgId, Params, Fun) ->
    Ws = maps:get(workspace_id, Params, undefined),
    AssetId = maps:get(asset_id, Params, undefined),
    Cid = maps:get(client_upload_id, Params, undefined),
    Asset = eb_asset_request_context:port(Params, asset),
    case {is_integer(AssetId), Cid} of
        {true, _} ->
            run_session_fun(Asset, OrgId, Ws, AssetId, Fun);
        {false, Cid} when is_binary(Cid), byte_size(Cid) =:= 36 ->
            case Asset:session_by_client_id(OrgId, Ws, Cid) of
                {ok, RecoveredId} -> run_session_fun(Asset, OrgId, Ws, RecoveredId, Fun);
                {error, _} = Err -> Err
            end;
        _ ->
            {error, {invalid_argument, session_identity}}
    end.

run_session_fun(Asset, OrgId, Ws, AssetId, Fun) ->
    case Asset:fetch_session(OrgId, Ws, AssetId) of
        {ok, Row} -> Fun(OrgId, Ws, AssetId, Row, maps:get(<<"client_upload_id">>, Row, undefined));
        {error, _} = Err -> Err
    end.

v5_status_view(AssetId, Row) ->
    State = session_state_of(Row),
    #{
        asset_id => AssetId,
        client_upload_id => maps:get(<<"client_upload_id">>, Row, undefined),
        session_state => State,
        session_deadline => eb_deadline_sec(Row),
        upload_expires_at => eb_expiry_sec(Row),
        can_resume => State =:= <<"registered">>,
        retry_action =>
            case State of
                <<"registered">> -> <<"resume_same_asset">>;
                _ -> <<"none">>
            end
    }.

session_state_of(Row) ->
    case maps:get(<<"lifecycle_state">>, Row, <<"live">>) of
        <<"live">> -> session_status_of(Row);
        _ -> <<"deleted">>
    end.

session_status_of(Row) ->
    case maps:get(<<"status">>, Row) of
        pending_confirm -> <<"registered">>;
        <<"pending_confirm">> -> <<"registered">>;
        active -> <<"confirmed">>;
        <<"active">> -> <<"confirmed">>;
        deleted -> <<"deleted">>;
        <<"deleted">> -> <<"deleted">>;
        Other -> Other
    end.

eb_deadline_sec(Row) ->
    ts_to_sec(maps:get(<<"session_deadline">>, Row)).

eb_expiry_sec(Row) ->
    ts_to_sec(maps:get(<<"upload_expires_at">>, Row)).

ts_to_sec(N) when is_integer(N) -> N;
ts_to_sec(null) ->
    undefined;
ts_to_sec(undefined) ->
    undefined;
ts_to_sec({Date, {H, M, Seconds}}) when is_number(Seconds) ->
    calendar:datetime_to_gregorian_seconds({Date, {H, M, trunc(Seconds)}}) - 62167219200;
ts_to_sec(Bin) when is_binary(Bin) ->
    case
        try
            calendar:rfc3339_to_system_time(binary_to_list(Bin), [{unit, second}])
        catch
            _:_ -> undefined
        end
    of
        N when is_integer(N) -> N;
        _ -> undefined
    end;
ts_to_sec(_) ->
    undefined.

upload_ttl_value(Params) ->
    case maps:get(upload_ttl_seconds, Params, ?DEFAULT_UPLOAD_TTL_SEC) of
        T when is_integer(T), T > 0, T =< ?MAX_UPLOAD_TTL_SEC -> T;
        _ -> ?DEFAULT_UPLOAD_TTL_SEC
    end.

%% 按已提交会话与主行声明重新 mint upload_ref（冻结绝对到期）。
v5_session_mint(Org, Params, AssetId, Row, Now, ExpiresAt) ->
    Crypto = eb_asset_request_context:port(Params, crypto),
    KeyRef = eb_asset_request_context:key_ref(Params),
    Conv =
        case maps:get(<<"conversation_id">>, Row) of
            undefined -> undefined;
            C when is_integer(C) -> C;
            _ -> undefined
        end,
    Msg =
        case maps:get(<<"message_id">>, Row) of
            M when is_integer(M) -> M;
            _ -> undefined
        end,
    {ok, Actor} = eb_asset_request_context:actor_scope(Params),
    Aad = eb_asset_upload_ref:aad(Org, maps:get(<<"workspace_id">>, Row), Conv, Msg),
    Claims = maps:merge(
        #{
            asset_id => AssetId,
            upload_subject => maps:get(<<"subject">>, registration_map(Row)),
            object_hash => maps:get(<<"object_hash">>, Row),
            mime => maps:get(<<"mime">>, Row),
            size_bytes => maps:get(<<"size_bytes">>, Row),
            file_name =>
                case maps:get(<<"file_name">>, Row, undefined) of
                    null -> undefined;
                    FileName -> FileName
                end,
            retain_until => ts_to_sec(maps:get(<<"retain_until">>, Row, undefined)),
            conversation_id => Conv,
            message_id => Msg,
            issued_at => Now,
            expires_at => ExpiresAt
        },
        actor_claim(Actor)
    ),
    eb_asset_upload_ref:mint(Aad, Claims, Crypto, KeyRef).

%% 1. presign：签发不透明上传凭证

%% @doc `Params`：`workspace_id` / `conversation_id` / `mime` / `size_bytes` /
%% `object_hash` / `actor_user_id` 必填；`message_id` / `business_identity_id` /
%% `file_name`（CS-BE-01：展示文件名，可选）/ `retain_until`（Unix 秒）/
%% `upload_ttl_seconds` / `key_ref` 可选；
%% 端口可用 `asset` / `store` / `crypto` / `clock` / `id` / `auth` 同键覆盖。
-spec request_presign(integer(), map()) -> {ok, map()} | {error, term()}.
request_presign(OrgId, Params) when is_integer(OrgId), is_map(Params) ->
    case presign_args(Params) of
        {error, _} = Err ->
            Err;
        {ok, Args} ->
            presign_authorized(OrgId, Args, Params)
    end;
request_presign(_OrgId, _Params) ->
    {error, {invalid_argument, request_presign}}.

presign_args(Params) ->
    Ws = maps:get(workspace_id, Params, undefined),
    Conv = maps:get(conversation_id, Params, undefined),
    Mime = maps:get(mime, Params, undefined),
    Size = maps:get(size_bytes, Params, undefined),
    Hash = maps:get(object_hash, Params, undefined),
    FileName = maps:get(file_name, Params, undefined),
    case eb_asset_request_context:actor_scope(Params) of
        {error, _} = Err ->
            Err;
        {ok, Actor} ->
            case {is_integer(Ws), is_integer(Conv)} of
                {true, true} ->
                    presign_validations(Ws, Conv, Actor, Mime, Size, Hash, FileName);
                _ ->
                    {error, {invalid_argument, {presign_scope, [Ws, Conv]}}}
            end
    end.

presign_validations(Ws, Conv, Actor, Mime, Size, Hash, FileName) ->
    case eb_asset_content:validate_mime(Mime) of
        {error, _} = Err ->
            Err;
        ok ->
            case eb_asset_content:validate_size(Size) of
                {error, _} = Err ->
                    Err;
                ok ->
                    case eb_asset_content:validate_hash(Hash) of
                        {error, _} = Err ->
                            Err;
                        ok ->
                            file_name_arg(Ws, Conv, Actor, Mime, Size, Hash, FileName)
                    end
            end
    end.

%% CS-BE-01：file_name 是可选展示声明——非法值 fail-closed（不静默丢弃，
%% 否则历史投影会出现「上传了却永远无文件名」的半截契约）。
file_name_arg(Ws, Conv, Actor, Mime, Size, Hash, FileName) ->
    case eb_asset_content:validate_file_name(FileName) of
        {error, _} = Err ->
            Err;
        ok ->
            {ok, #{
                ws => Ws,
                conv => Conv,
                actor => Actor,
                mime => Mime,
                size => Size,
                hash => Hash,
                file_name => FileName
            }}
    end.

presign_authorized(OrgId, Args, Params) ->
    Auth = eb_asset_request_context:port(Params, auth),
    Store = eb_asset_request_context:port(Params, store),
    case presign_scope_check(Auth, Store, OrgId, Args) of
        {error, _} = Err ->
            Err;
        ok ->
            presign_retention(OrgId, Args, Params)
    end.

%% CSB-02S D6：按 actor 主体种类分流授权——成员走 member+assignee 门
%% （既有口径不变）；访客走会话归属门（令牌 contact = 会话 contact）。
presign_scope_check(Auth, Store, OrgId, Args) ->
    case maps:get(kind, maps:get(actor, Args), member) of
        member ->
            eb_asset_scope:authorize(
                Auth,
                Store,
                OrgId,
                maps:get(ws, Args),
                maps:get(conv, Args),
                maps:get(id, maps:get(actor, Args))
            );
        contact ->
            eb_asset_scope:authorize_contact(
                Store,
                OrgId,
                maps:get(ws, Args),
                maps:get(conv, Args),
                maps:get(id, maps:get(actor, Args))
            )
    end.

presign_retention(OrgId, Args, Params) ->
    Ws = maps:get(ws, Args),
    case resolve_retention(OrgId, Ws, Params) of
        {error, _} = Err ->
            Err;
        {ok, Retain} ->
            presign_mint(OrgId, Args, Retain, Params)
    end.

%% 保留期解析：绑定消息时**只能后移**（取消息与请求值的较大者），不得短于消息。
resolve_retention(OrgId, WorkspaceId, Params) ->
    Store = eb_asset_request_context:port(Params, store),
    Requested = maps:get(retain_until, Params, undefined),
    case maps:get(message_id, Params, undefined) of
        undefined when is_integer(Requested) ->
            {ok, Requested};
        undefined ->
            {ok, undefined};
        MsgId when is_integer(MsgId) ->
            message_retention(Store, OrgId, WorkspaceId, MsgId, Requested);
        _Other ->
            {error, {invalid_message_id, maps:get(message_id, Params, undefined)}}
    end.

message_retention(Store, OrgId, WorkspaceId, MsgId, Requested) ->
    case Store:fetch_message(OrgId, WorkspaceId, MsgId) of
        {ok, Message} ->
            case maps:get(retain_until, Message, undefined) of
                MsgRetain when is_integer(MsgRetain) ->
                    {ok, max(MsgRetain, requested_floor(Requested))};
                _Missing ->
                    %% 消息没有保留期锚点 ⇒ 附件无从继承 ⇒ fail-closed（不默认任何值）
                    {error, {missing_message_retain_until, MsgId}}
            end;
        {error, _} ->
            {error, not_found}
    end.

requested_floor(Requested) when is_integer(Requested) -> Requested;
requested_floor(_Other) -> 0.

presign_mint(OrgId, Args, Retain, Params) ->
    Crypto = eb_asset_request_context:port(Params, crypto),
    Clock = eb_asset_request_context:port(Params, clock),
    Id = eb_asset_request_context:port(Params, id),
    %% F6（RULING-2026-09-15 §七）：显式注入优先；缺省经 eb_env_keyring 服务端装配。
    KeyRef = eb_asset_request_context:key_ref(Params),
    Now = Clock:now(),
    case upload_ttl(Params) of
        {error, _} = Err ->
            Err;
        {ok, Ttl} ->
            AssetId = Id:new_id(enterprise_asset),
            ExpiresAt = Now + Ttl,
            %% V5（02 §137/§143 + F20）：带 client_upload_id 的会话先登记
            %% （预建 pending 主行 + fn_v5_register_eb 填会话列），登记失败
            %% 不 mint 任何能力（失败关闭）；旧客户端（无 UUID）行为不变。
            case
                maybe_v5_register(
                    OrgId, Args, Params#{retain_until => Retain}, AssetId, Now, ExpiresAt
                )
            of
                {error, _} = Err ->
                    Err;
                {ok, #{object_key := Key}} ->
                    initial_grant(Key, Args);
                {ok, Row} when is_map(Row) ->
                    resume_registered(OrgId, Params, Row, Now);
                {ok, undefined} ->
                    Aad = eb_asset_upload_ref:aad(
                        OrgId, maps:get(ws, Args), maps:get(conv, Args), msg_or_undefined(Params)
                    ),
                    Claims = maps:merge(
                        #{
                            asset_id => AssetId,
                            object_hash => maps:get(hash, Args),
                            mime => maps:get(mime, Args),
                            size_bytes => maps:get(size, Args),
                            file_name => maps:get(file_name, Args, undefined),
                            retain_until => Retain,
                            conversation_id => maps:get(conv, Args),
                            message_id => msg_or_undefined(Params),
                            issued_at => Now,
                            expires_at => ExpiresAt
                        },
                        actor_claim(maps:get(actor, Args))
                    ),
                    case eb_asset_upload_ref:mint(Aad, Claims, Crypto, KeyRef) of
                        {ok, Token} ->
                            {ok, presign_view(AssetId, Args, Retain, ExpiresAt, Token)};
                        {error, _} = Err1 ->
                            Err1
                    end
            end
    end.

%% V5 会话登记（EB 主行即 session）。Subject kind 按 actor 主体分流：
%% member→seat、contact→visitor_session（fn_v5_register_eb 白名单）。
%% 快照只含稳定声明（mime/hash/size/file_name/conv/msg/retain），不含
%% 能力 token/到期（02 §15：快照不含能力）。
maybe_v5_register(OrgId, Args, Params, AssetId, Now, ExpiresAt) ->
    case maps:get(client_upload_id, Params, undefined) of
        undefined ->
            {ok, undefined};
        Cid when is_binary(Cid), byte_size(Cid) =:= 36 ->
            Actor = maps:get(actor, Args),
            Registration = #{
                <<"subject">> => eb_asset_request_context:registration_subject(
                    OrgId, Actor, Params
                ),
                <<"declaration">> => #{
                    <<"mime">> => maps:get(mime, Args),
                    <<"object_hash">> => maps:get(hash, Args),
                    <<"size_bytes">> => maps:get(size, Args),
                    <<"file_name">> => json_nullable(maps:get(file_name, Args, undefined)),
                    <<"conversation_id">> => maps:get(conv, Args),
                    <<"message_id">> => json_nullable(msg_or_undefined(Params)),
                    <<"retain_until">> => json_nullable(maps:get(retain_until, Params, undefined))
                }
            },
            Descriptor = #{
                id => AssetId,
                object_hash => maps:get(hash, Args),
                mime => maps:get(mime, Args),
                size_bytes => maps:get(size, Args),
                file_name => maps:get(file_name, Args, undefined),
                conversation_id => maps:get(conv, Args),
                message_id => msg_or_undefined(Params),
                business_identity_id => maps:get(business_identity_id, Params, undefined),
                retain_until =>
                    case maps:get(retain_until, Params, undefined) of
                        R when is_integer(R) -> R * 1000;
                        _ -> undefined
                    end,
                uploaded_by_user_id =>
                    case maps:get(kind, Actor) of
                        member -> maps:get(id, Actor);
                        contact -> undefined
                    end
            },
            Ws = maps:get(ws, Args),
            Asset = eb_asset_request_context:port(Params, asset),
            case maps:get(operation, Params, undefined) of
                <<"register">> ->
                    Direct = Registration#{
                        <<"protocol">> => <<"direct-v1">>,
                        <<"subject">> => direct_subject(OrgId, Actor, Params)
                    },
                    Asset:register_direct_session(
                        OrgId,
                        Ws,
                        Descriptor,
                        Cid,
                        Direct,
                        {Now + ?V5_EB_SESSION_DEADLINE_SEC, ExpiresAt}
                    );
                _ ->
                    case
                        Asset:register_session(
                            OrgId,
                            Ws,
                            Descriptor,
                            Cid,
                            Registration,
                            {Now + ?V5_EB_SESSION_DEADLINE_SEC, ExpiresAt}
                        )
                    of
                        {ok, Id} -> Asset:fetch_session(OrgId, Ws, Id);
                        {error, _} = Err -> Err
                    end
            end;
        _ ->
            {error, {invalid_argument, client_upload_id}}
    end.

json_nullable(undefined) -> null;
json_nullable(Value) -> Value.

resume_registered(Org, Params, Row, Now) ->
    Id = maps:get(<<"id">>, Row),
    case session_state_of(Row) of
        <<"confirmed">> ->
            {ok, v5_status_view(Id, Row)};
        <<"registered">> ->
            case Now < eb_deadline_sec(Row) andalso Now < eb_expiry_sec(Row) of
                true ->
                    Expiry = eb_expiry_sec(Row),
                    case v5_session_mint(Org, Params, Id, Row, Now, Expiry) of
                        {ok, Token} ->
                            {ok, (v5_status_view(Id, Row))#{
                                upload_ref => Token,
                                expires_at => Expiry,
                                upload => #{
                                    method => <<"PUT">>, token => Token, expires_at => Expiry
                                }
                            }};
                        {error, _} = Err ->
                            Err
                    end;
                false ->
                    {error, session_expired}
            end;
        _ ->
            {error, session_not_renewable}
    end.

actor_claim(#{kind := member, id := Id}) -> #{actor_user_id => Id};
actor_claim(#{kind := contact, id := Id}) -> #{actor_contact_id => Id}.

msg_or_undefined(Params) ->
    case maps:get(message_id, Params, undefined) of
        Id when is_integer(Id) -> Id;
        _Other -> undefined
    end.

%% 凭证时限：只设**上界**（`?MAX_UPLOAD_TTL_SEC`）。0 与负值被允许，因为那只会让凭证
%% **立即过期**（fail-closed，不产生任何放行风险），同时让过期路径可在不伪造时钟的前提下
%% 被测试覆盖（`eb_asset_tests:unit_upload_ref_expiry_is_enforced` 即用 `-1`）。
upload_ttl(Params) ->
    case maps:get(upload_ttl_seconds, Params, ?DEFAULT_UPLOAD_TTL_SEC) of
        Ttl when is_integer(Ttl), Ttl =< ?MAX_UPLOAD_TTL_SEC -> {ok, Ttl};
        Other -> {error, {invalid_upload_ttl, Other}}
    end.

presign_view(AssetId, Args, Retain, ExpiresAt, Token) ->
    #{
        asset_id => AssetId,
        session_state => <<"registered">>,
        upload_ref => Token,
        object_hash => maps:get(hash, Args),
        mime => maps:get(mime, Args),
        size_bytes => maps:get(size, Args),
        file_name => maps:get(file_name, Args, undefined),
        retain_until => Retain,
        expires_at => ExpiresAt,
        upload => #{
            method => <<"PUT">>,
            token => Token,
            expires_at => ExpiresAt,
            adapter => <<"private_object_store">>,
            rule => <<"opaque_token_no_url_no_object_key">>
        }
    }.

confirm_direct(OrgId, Params) ->
    direct_action(OrgId, Params, confirm).
