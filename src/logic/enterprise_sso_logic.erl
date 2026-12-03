-module(enterprise_sso_logic).

-moduledoc "BE10 可信身份断言交换（PREP-12；ADR-09 + ADR-000-15 G-4/G-6）。".
%%%
% 断言 canonical 独立实现（域分隔：canonical 首行 IMBOY-ASSERTION-V1，
% 与请求侧 signature.erl IMBOY-INTERNAL-V1 互斥——ADR-09 R1 §9 冻结）。
% 本模块不 import / 不调用 signature.erl 的 parse/canonical 共享函数。
%
% 验证序（A.4 唯一序，失败即停；R1-b-D ④′ 修订全序落断言）：
%   ② 断言格式（9 行/字符集/长度/时间形态）→ assertion_format_invalid
%   ③ 签名常时比较 + iss=凭证前缀逐字节 → assertion_signature_invalid
%   ④ 时间窗：exp>now ∧ exp-iat≤300 ∧ iat≤now+300 → assertion_expired
%      （R1-b-D ④′：iat 上界封 future-dated；时间窗未命中≠assertion_replay
%       ——ON CONFLICT 才是重放，两失败形态分离）
%   ⑤ aud ∈ 该系统注册受众集合（缺省拒绝，'*' 同拒）→ audience_mismatch
%   ⑥ jti 断言 nonce 预留（独立表 ON CONFLICT）→ assertion_replay
%   ⑦ ext_org == 绑定登记 external_organization_id 逐字节 → organization_mismatch
%   ⑧ 可信映射唯一解析（G-6：非唯一 fail-closed mapping_conflict，无账号
%      选择流）→ identity_not_mapped / mapping_conflict
%
% G-4 范围钉死=仅 login（交换即登录，零提权——会话=普通 Human 登录等价）；
% 首绑/link/register 留 BE02+BE05 链与 OA ⑤类。
% Secret 零暴露：断言签名只在服务端验证，Secret/断言原文不入审计/不入响应。
% did 绑定零偏离 token_ds.erl 现行（issue_device_session 同函数同前置）；
% IM token 零第三方中转（BE10-B 会话直接签发给持 code_verifier 设备）。
%%%

-export([
    parse_assertion/1,
    aud_add/3,
    aud_remove/3,
    aud_list/1,
    build_canonical/7,
    sign_assertion/2,
    pkce_s256/1,
    issue_ticket_tx/6,
    exchange_tx/4
]).

-define(ASSERTION_VERSION, <<"IMBOY-ASSERTION-V1">>).
-define(ASSERTION_ALG, <<"sha256">>).
-define(MAX_EXT_ORG, 255).
-define(MAX_EXT_SUB, 256).
-define(MAX_JTI, 128).
-define(MAX_AUD, 128).
-define(ASSERTION_TTL_MAX, 300).
-define(IAT_SKEW_MAX, 300).
-define(TICKET_TTL, 60).
-define(TICKET_PREFIX, <<"sso_">>).
-define(TICKET_RANDOM_BYTES, 32).

%%%===================================================================
%%% 断言 canonical（独立实现）
%%%===================================================================

%% @doc 独立 canonical 构造（9 行 \n 连接，无尾随 \n）。供测试 mint 助手
%% 与第三方对接文档使用；服务端验签只对收到的断言原文逐字节验签，
%% 禁止重建 canonical 后比较原文（PREP-12 §A.2-3，防编码漂移容忍）。
-spec build_canonical(binary(), binary(), binary(), integer(), integer(), binary(), binary()) ->
    {ok, binary()} | {error, term()}.
build_canonical(Iss, ExtOrg, ExtSub, Iat, Exp, Jti, Aud) ->
    case
        is_binary(Iss) andalso Iss =/= <<>> andalso
            is_binary(ExtOrg) andalso byte_size(ExtOrg) > 0 andalso
            byte_size(ExtOrg) =< ?MAX_EXT_ORG andalso
            not contains_nl(ExtOrg) andalso
            is_binary(ExtSub) andalso byte_size(ExtSub) > 0 andalso
            byte_size(ExtSub) =< ?MAX_EXT_SUB andalso
            not contains_nl(ExtSub) andalso
            is_integer(Iat) andalso Iat >= 0 andalso
            is_integer(Exp) andalso Exp > Iat andalso
            is_binary(Jti) andalso byte_size(Jti) >= 16 andalso byte_size(Jti) =< ?MAX_JTI andalso
            jti_charset(Jti) andalso
            is_binary(Aud) andalso byte_size(Aud) > 0 andalso byte_size(Aud) =< ?MAX_AUD andalso
            printable_ascii(Aud) andalso not contains_nl(Aud)
    of
        true ->
            {ok,
                <<?ASSERTION_VERSION/binary, $\n, ?ASSERTION_ALG/binary, $\n, Iss/binary, $\n,
                    ExtOrg/binary, $\n, ExtSub/binary, $\n, (integer_to_binary(Iat))/binary, $\n,
                    (integer_to_binary(Exp))/binary, $\n, Jti/binary, $\n, Aud/binary>>};
        false ->
            {error, invalid_element}
    end.

%% @doc HMAC-SHA256 签名（小写 hex），传输形态 sha256=<hex>。
sign_assertion(Canonical, Secret) ->
    Hex = binary:encode_hex(crypto:mac(hmac, sha256, Secret, Canonical), lowercase),
    <<"sha256=", Hex/binary>>.

%% @doc 断言解析（严格 9 行；格式非法 fail-closed）。返回七要素 map。
-spec parse_assertion(binary()) -> {ok, map()} | {error, format}.
parse_assertion(Assertion) when is_binary(Assertion) ->
    case binary:split(Assertion, <<"\n">>, ['global']) of
        [
            ?ASSERTION_VERSION,
            ?ASSERTION_ALG,
            Iss,
            ExtOrg,
            ExtSub,
            IatBin,
            ExpBin,
            Jti,
            Aud
        ] ->
            case
                valid_locator(Iss) andalso valid_field(ExtOrg, ?MAX_EXT_ORG) andalso
                    valid_field(ExtSub, ?MAX_EXT_SUB) andalso
                    ten_digits(IatBin) andalso ten_digits(ExpBin) andalso
                    valid_jti(Jti) andalso valid_aud(Aud)
            of
                true ->
                    {ok, #{
                        iss => Iss,
                        ext_org => ExtOrg,
                        ext_sub => ExtSub,
                        iat => binary_to_integer(IatBin),
                        exp => binary_to_integer(ExpBin),
                        jti => Jti,
                        aud => Aud
                    }};
                false ->
                    {error, format}
            end;
        _ ->
            {error, format}
    end;
parse_assertion(_) ->
    {error, format}.

valid_locator(Iss) ->
    is_binary(Iss) andalso byte_size(Iss) > 0 andalso not contains_nl(Iss).

valid_field(V, Max) ->
    is_binary(V) andalso byte_size(V) > 0 andalso byte_size(V) =< Max andalso not contains_nl(V).

valid_jti(J) ->
    is_binary(J) andalso byte_size(J) >= 16 andalso byte_size(J) =< ?MAX_JTI andalso jti_charset(J).

jti_charset(<<>>) ->
    true;
jti_charset(<<C, Rest/binary>>) when
    C >= $A, C =< $Z; C >= $a, C =< $z; C >= $0, C =< $9; C =:= $_; C =:= $-
->
    jti_charset(Rest);
jti_charset(_) ->
    false.

valid_aud(A) ->
    is_binary(A) andalso byte_size(A) > 0 andalso byte_size(A) =< ?MAX_AUD andalso
        printable_ascii(A).

printable_ascii(<<>>) ->
    true;
printable_ascii(<<C, Rest/binary>>) when C >= 16#20, C =< 16#7e ->
    printable_ascii(Rest);
printable_ascii(_) ->
    false.

ten_digits(B) when is_binary(B), byte_size(B) =:= 10 ->
    ten_digit_chars(B);
ten_digits(_) ->
    false.

ten_digit_chars(<<>>) ->
    true;
ten_digit_chars(<<C, Rest/binary>>) when C >= $0, C =< $9 ->
    ten_digit_chars(Rest);
ten_digit_chars(_) ->
    false.

contains_nl(Bin) ->
    nomatch =/= binary:match(Bin, <<"\n">>).

%%%===================================================================
%%% PKCE（RFC 7636 S256）
%%%===================================================================

%% @doc code_challenge = BASE64URL-ENCODE(SHA256(ASCII(code_verifier)))（无 padding）。
pkce_s256(Verifier) when is_binary(Verifier) ->
    base64:encode(crypto:hash(sha256, Verifier), #{mode => urlsafe, padding => false}).

%%%===================================================================
%%% BE10-A：签发（验证序 ②-⑧ 全序落断言）
%%%===================================================================

-spec issue_ticket_tx(any(), map(), binary(), binary(), binary(), binary()) ->
    {ok, binary(), pos_integer()}
    | {error, {binary(), binary()}}
    | {error, {binary(), binary(), term()}}.
issue_ticket_tx(Conn, Ctx, Assertion, AssertionSig, CodeChallenge, CodeChallengeMethod) ->
    %% ② 格式
    case parse_assertion(Assertion) of
        {error, format} ->
            {error, {<<"assertion_format_invalid">>, <<"400">>}};
        {ok, A} ->
            verify_order(Conn, Ctx, Assertion, AssertionSig, A, CodeChallenge, CodeChallengeMethod)
    end.

verify_order(Conn, Ctx, Assertion, AssertionSig, A, CodeChallenge, _CCM) ->
    #{iss := Iss, ext_org := ExtOrg, iat := Iat, exp := Exp, jti := Jti, aud := Aud} = A,
    CredId = maps:get(credential_id, Ctx),
    Now = erlang:system_time(second),
    %% ③ 签名常时比较 + iss=凭证前缀逐字节
    case enterprise_sso_repo:find_key_by_credential_id(Conn, CredId) of
        {ok, #{<<"credential_prefix">> := Iss, <<"signing_secret">> := Secret} = KeyRow} ->
            ExpectedSig = sign_assertion(Assertion, Secret),
            io:format(
                user,
                "~nBE10DBG sig_actual=~p sig_expected=~p secret_sha=~p iss=~p~n",
                [AssertionSig, ExpectedSig, crypto:hash(sha256, Secret), Iss]
            ),
            case const_time_eq(AssertionSig, ExpectedSig) of
                true ->
                    %% ④ 时间窗（R1-b-D ④′：iat≤now+300；时间窗未命中≠重放）
                    case
                        Exp > Now andalso Exp - Iat =< ?ASSERTION_TTL_MAX andalso
                            Iat =< Now + ?IAT_SKEW_MAX
                    of
                        true ->
                            %% ⑤ aud 注册集合（缺省拒绝）
                            case
                                enterprise_sso_repo:aud_registered_tx(
                                    Conn, maps:get(source_id, Ctx), Aud
                                )
                            of
                                true ->
                                    %% ⑥ jti 断言 nonce 预留（独立表 ON CONFLICT）
                                    case
                                        enterprise_sso_repo:reserve_assertion_nonce_tx(
                                            Conn, Iss, Jti, Exp
                                        )
                                    of
                                        ok ->
                                            %% ⑦ ext_org=绑定登记逐字节
                                            case
                                                enterprise_sso_repo:binding_ext_org_tx(
                                                    Conn,
                                                    maps:get(source_id, Ctx),
                                                    maps:get(organization_id, Ctx)
                                                )
                                            of
                                                {ok, ExtOrg} ->
                                                    resolve_and_issue(
                                                        Conn,
                                                        Ctx,
                                                        KeyRow,
                                                        A,
                                                        CodeChallenge,
                                                        Now
                                                    );
                                                {ok, _Registered} ->
                                                    {error,
                                                        {<<"organization_mismatch">>, <<"400">>}};
                                                {error, Reason} ->
                                                    {error, {<<"internal_error">>, Reason}}
                                            end;
                                        {error, replay} ->
                                            {error, {<<"assertion_replay">>, <<"401">>}};
                                        {error, Reason} ->
                                            {error, {<<"internal_error">>, Reason}}
                                    end;
                                false ->
                                    {error, {<<"audience_mismatch">>, <<"401">>}}
                            end;
                        false ->
                            {error, {<<"assertion_expired">>, <<"401">>}}
                    end;
                false ->
                    {error, {<<"assertion_signature_invalid">>, <<"401">>}}
            end;
        {ok, #{<<"credential_prefix">> := _OtherPrefix}} ->
            %% iss ≠ 请求凭证前缀 → 签名域不匹配（防跨系统断言）
            {error, {<<"assertion_signature_invalid">>, <<"401">>}};
        {error, not_found} ->
            {error, {<<"assertion_signature_invalid">>, <<"401">>}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

resolve_and_issue(Conn, Ctx, KeyRow, A, CodeChallenge, Now) ->
    #{ext_sub := ExtSub} = A,
    OrgId = maps:get(organization_id, Ctx),
    SystemId = maps:get(source_id, Ctx),
    %% ⑧ 唯一映射解析（G-6：非唯一 fail-closed，无账号选择流）
    case enterprise_external_identity_repo:resolve_system_tx(Conn, OrgId, SystemId, [ExtSub]) of
        {ok, [Row]} ->
            Uid = maps:get(<<"user_id">>, Row),
            case enterprise_oa_login_repo:human_tx(Conn, Uid) of
                {ok, _Human} ->
                    Locator = maps:get(<<"credential_prefix">>, KeyRow),
                    Ticket =
                        base64:encode(crypto:strong_rand_bytes(32), #{
                            mode => urlsafe, padding => false
                        }),
                    TicketDigest = digest_hex(Ticket),
                    JtiDigest = digest_hex(maps:get(jti, A)),
                    case
                        enterprise_sso_repo:insert_ticket_tx(
                            Conn,
                            TicketDigest,
                            OrgId,
                            SystemId,
                            Locator,
                            maps:get(ext_org, A),
                            ExtSub,
                            maps:get(iat, A),
                            maps:get(exp, A),
                            JtiDigest,
                            maps:get(aud, A),
                            CodeChallenge,
                            Now + ?TICKET_TTL
                        )
                    of
                        {ok, _} ->
                            audit_issue(
                                Conn, OrgId, SystemId, Locator, maps:get(ext_org, A), JtiDigest, Uid
                            ),
                            {ok, <<?TICKET_PREFIX/binary, Ticket/binary>>, ?TICKET_TTL};
                        {error, Reason} ->
                            {error, {<<"internal_error">>, Reason}}
                    end;
                {error, not_found} ->
                    {error, {<<"account_not_active">>, <<"403">>}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {ok, [_ | _]} ->
            %% G-6：非唯一 active 映射 fail-closed，无账号选择流
            {error, {<<"mapping_conflict">>, <<"409">>}};
        {ok, []} ->
            {error, {<<"identity_not_mapped">>, <<"422">>}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

digest_hex(Bin) when is_binary(Bin) ->
    binary:encode_hex(crypto:hash(sha256, Bin), lowercase).

const_time_eq(A, B) when is_binary(A), is_binary(B) ->
    byte_size(A) =:= byte_size(B) andalso crypto:hash_equals(A, B);
const_time_eq(_, _) ->
    false.

audit_issue(Conn, OrgId, SystemId, Locator, ExtOrg, JtiDigest, Uid) ->
    _ = enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
        resource_type => <<"enterprise_integration_system">>,
        resource_id => SystemId,
        action => <<"sso.assertion_verified">>,
        actor_user_id => null,
        actor_role => <<"enterprise_integration_system">>,
        detail => #{
            <<"key_locator">> => Locator,
            <<"ext_org">> => ExtOrg,
            <<"jti_digest">> => JtiDigest,
            <<"resolved_user_id">> => Uid,
            <<"correlation_id">> => null
        }
    }),
    ok.

%%%===================================================================
%%% BE10-B：交换（Public；code+PKCE；did 绑定零偏离）
%%%===================================================================

-spec exchange_tx(any(), binary(), binary(), binary()) ->
    {ok, map()} | {error, {binary(), binary()}}.
exchange_tx(Conn, Ticket, CodeVerifier, Did) ->
    case
        valid_token(Ticket, 47, 47) andalso
            valid_token(CodeVerifier, 43, 128) andalso
            is_binary(Did) andalso byte_size(Did) > 0 andalso byte_size(Did) =< 40
    of
        false ->
            {error, {<<"invalid_request">>, <<"400">>}};
        true ->
            TicketDigest = digest_hex(strip_prefix(Ticket)),
            case enterprise_sso_repo:lock_ticket_tx(Conn, TicketDigest) of
                {ok, Row} ->
                    case pkce_s256(CodeVerifier) =:= maps:get(<<"code_challenge">>, Row) of
                        true ->
                            complete_exchange(Conn, Row, Did, TicketDigest);
                        false ->
                            {error, {<<"invalid_request">>, <<"400">>}}
                    end;
                {error, not_found} ->
                    {error, {<<"invalid_ticket">>, <<"401">>}};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end
    end.

strip_prefix(Ticket) ->
    case Ticket of
        <<"sso_", Rest/binary>> -> Rest;
        Other -> Other
    end.

complete_exchange(Conn, Row, Did, TicketDigest) ->
    Uid = maps:get(<<"ext_user_id_int">>, Row),
    case enterprise_oa_login_repo:human_tx(Conn, Uid) of
        {ok, User} ->
            _ = must(enterprise_oa_login_repo:device_tx(Conn, Uid, Did, #{})),
            #{<<"epoch">> := Epoch} = must(enterprise_oa_login_repo:epoch_tx(Conn, Uid)),
            case enterprise_sso_repo:consume_ticket_tx(Conn, TicketDigest) of
                {ok, _} ->
                    {ok,
                        maps:merge(
                            User#{
                                <<"uid">> => Uid,
                                <<"user_id">> => Uid,
                                <<"projection_pending">> => false
                            },
                            token_ds:issue_device_session(Uid, Did, Epoch)
                        )};
                {error, Reason} ->
                    {error, {<<"internal_error">>, Reason}}
            end;
        {error, not_found} ->
            {error, {<<"account_not_active">>, <<"403">>}};
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

must({ok, V}) -> V;
must({error, Reason}) -> throw({sso_error, Reason});
must(V) when is_map(V) -> V.

%% ---- GI-33 adm 平面（★草案号 provisional）：pooled with_tx；每系统
%% aud 注册清单管理（简版：add/remove 幂等+版本 bump 轮次标记）。
%% 审计 sso.audience_added/removed 同事务（detail=aud+adm_user_id）。
aud_add(SystemId, Aud, AdmUserId) when is_integer(SystemId), is_binary(Aud) ->
    elib_pg:with_tx(fun(Conn) ->
        case enterprise_sso_repo:add_aud_tx(Conn, SystemId, Aud) of
            {ok, added} ->
                {ok, NewV} = bump(Conn, SystemId),
                audit_aud(Conn, SystemId, <<"sso.audience_added">>, Aud, NewV, AdmUserId),
                {ok, #{<<"aud">> => Aud, <<"configuration_version">> => NewV}, created};
            {error, exists} = E ->
                E;
            {error, Reason} ->
                {error, Reason}
        end
    end);
aud_add(_, _, _) ->
    {error, badarg}.

aud_remove(SystemId, Aud, AdmUserId) when is_integer(SystemId), is_binary(Aud) ->
    elib_pg:with_tx(fun(Conn) ->
        case enterprise_sso_repo:remove_aud_tx(Conn, SystemId, Aud) of
            {ok, removed} ->
                {ok, NewV} = bump(Conn, SystemId),
                audit_aud(Conn, SystemId, <<"sso.audience_removed">>, Aud, NewV, AdmUserId),
                {ok, removed};
            {error, Reason} ->
                {error, Reason}
        end
    end);
aud_remove(_, _, _) ->
    {error, badarg}.

aud_list(SystemId) when is_integer(SystemId) ->
    elib_pg:with_tx(fun(Conn) ->
        enterprise_sso_repo:list_auds_tx(Conn, SystemId)
    end);
aud_list(_) ->
    {error, badarg}.

bump(Conn, SystemId) ->
    case enterprise_integration_system_repo:bump_configuration_version_tx(Conn, SystemId) of
        {ok, V} -> {ok, V};
        {error, Reason} -> throw({sso_error, Reason})
    end.

audit_aud(Conn, SystemId, Action, Aud, NewVersion, AdmUserId) ->
    _ = enterprise_audit_event_repo:append_tx(Conn, null, #{
        resource_type => <<"enterprise_integration_system">>,
        resource_id => SystemId,
        action => Action,
        actor_user_id => null,
        actor_role => <<"platform_admin">>,
        detail => #{
            <<"aud">> => Aud,
            <<"adm_user_id">> =>
                case AdmUserId of
                    undefined -> null;
                    null -> null;
                    N when is_integer(N) -> N
                end,
            <<"configuration_version">> => NewVersion,
            <<"correlation_id">> => null
        }
    }),
    ok.

valid_token(V, Min, Max) when is_binary(V) ->
    Len = byte_size(V),
    Len >= Min andalso Len =< Max andalso jti_charset(V);
valid_token(_, _, _) ->
    false.
