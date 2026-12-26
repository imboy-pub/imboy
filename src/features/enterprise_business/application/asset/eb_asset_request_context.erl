-module(eb_asset_request_context).
%% Shared request shape and port selection; real authorization stays in the use case.
-export([actor_scope/1, registration_subject/3, key_ref/1, port/2]).

registration_subject(Org, Actor, Params) ->
    Base = #{
        <<"kind">> =>
            case maps:get(kind, Actor) of
                contact -> <<"visitor_session">>;
                member -> <<"seat">>
            end,
        <<"principal">> => integer_to_binary(maps:get(id, Actor)),
        <<"org_id">> => integer_to_binary(Org)
    },
    case maps:get(kind, Actor) of
        contact -> Base#{<<"session_id">> => maps:get(visitor_session_id, Params, undefined)};
        member -> Base
    end.

%% CSB-02S D6：actor 二选一（主体唯一，不混淆）——
%%   * `actor_user_id`    给出 ⇒ 成员主体（企业面既有口径，走 member+assignee 门）；
%%   * `actor_contact_id` 给出 ⇒ 访客主体（visit token contact，走会话归属门）。
%% 两者皆缺/同时给出 = 作用域形状不成立。
actor_scope(Params) ->
    U = maps:get(actor_user_id, Params, undefined),
    C = maps:get(actor_contact_id, Params, undefined),
    case true of
        _ when is_integer(U), not is_integer(C) ->
            {ok, #{kind => member, id => U}};
        _ when is_integer(C), not is_integer(U) ->
            {ok, #{kind => contact, id => C}};
        _ ->
            {error, {invalid_argument, {presign_scope, [U, C]}}}
    end.

%% F6（RULING-2026-09-15 §七）主密钥装配：显式注入（map 形态的测试/内部合同）
%% 原样优先；缺省经 `eb_env_keyring` 从服务端 env 解析 active key_ref。env 缺失
%% 时得 undefined，`eb_asset_upload_ref` 的 mint/open 照旧 fail-closed（500 面）。
key_ref(Params) ->
    eb_env_keyring:resolve_key_ref(maps:get(key_ref, Params, undefined)).

%% `Params` 同键可注入端口（测试与装配用）；缺省一律经 `eb_infra_ports` 装配。
port(Params, Key) ->
    case maps:get(Key, Params, undefined) of
        Mod when is_atom(Mod), Mod =/= undefined ->
            Mod;
        _Other ->
            {ok, Mod} = eb_infra_ports:resolve(Key),
            Mod
    end.
