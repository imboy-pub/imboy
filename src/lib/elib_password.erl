-module(elib_password).

%%% @doc 密码哈希和验证模块
%%% 使用 HMAC-SHA512 算法生成密码哈希，支持密码验证
%%%
%%% 前端密码预哈希格式：
%%%   现行协议：前端发送 md5(plaintext)（hex），后端验证 hmac_sha512(md5(plaintext), salt)。
%%%   sha256 切换（暂缓）：须先落地 rehash-on-login（验证成功后升级存储）再切前端——
%%%   存量 default_md5 行从 sha256 值数学上不可反推验证，先切前端 = 存量用户全部锁死
%%%   （2026-08-28 发布审查 C-1：verify 曾缺直比较分支导致 generate/verify 往返必假）。
%%% 兼容性：verify/2 依次尝试 hmac 直值 / sha256 预哈希 / md5 预哈希，最后回退 default_md5 旧行。
%%%
%%% Pwd = elib_password:generate(<<"admin888">>).
%%% elib_password:verify(<<"admin888">>, Pwd).
%%%
-include("log.hrl").
-include("common.hrl").

-export([generate/1, generate/2]).
-export([verify/2]).
%% Task 11 / LT-05：versioned KDF 双读与升级编排
-export([verify_and_plan/2]).
-export([candidate_variant/2]).
-export([eq/2]).

%% @doc 生成密码哈希（使用默认 HMAC-SHA512 算法）
%% @param Plaintext 明文密码
%% @returns Base64 编码的密码哈希
-spec generate(iodata()) -> binary().
generate(Plaintext) ->
    %% Task 11 / LT-05：v2 激活时写 versioned KDF（变体 2 = sha256 预哈希，
    %% 与本函数既有存储语义一致）；未激活/失败回退既有格式，零行为变化。
    case elib_kdf:hash_v2(Plaintext, 2) of
        {ok, V2} -> V2;
        _ -> generate(Plaintext, hmac_sha512)
    end.

%% @doc 生成密码哈希（指定算法）
%% @param Plaintext 明文密码
%% @param hmac_sha512 算法类型（目前仅支持 hmac_sha512）
%% @returns Base64 编码的密码哈希
-spec generate(iodata(), hmac_sha512) -> binary().
generate(Plaintext, hmac_sha512) ->
    Salt2 = base64:encode(crypto:strong_rand_bytes(16)),
    % CI-00 修复：对齐 verify_hmac_sha512/3 的存储格式。2026-08-26 SHA-256 预哈希
    % 迁移只改了 verify 侧、遗漏 generate 侧——原实现直发 hmac(Plaintext, salt)，
    % 其产物在 verify 中新旧格式分支均不命中，generate↔verify 不闭环（新注册
    % 用户必然无法登录）。现按新协议存储 hmac(sha256(plaintext), salt)。
    Ciphertext = elib_hasher:hmac_sha512(crypto:hash(sha256, Plaintext), Salt2),
    base64:encode(<<Salt2/binary, ":hmac_sha512:", Ciphertext/binary>>).

%% @doc 验证密码
%% @param Plaintext 明文密码
%% @param Ciphertext 密码哈希（Base64 编码）
%% @returns {ok, []} | {error, <<"errorPassword">>}
%% @example
%% Pwd = elib_password:generate(<<"admin888">>),
%% elib_password:verify(<<"admin888">>, Pwd).
%% Task 11 / LT-05：验证并给出升级计划（v2 通过无升级；legacy 通过返回命中变体）
-spec verify_and_plan(iodata(), iodata()) ->
    {ok, map()} | {error, binary()}.
verify_and_plan(Plaintext, Ciphertext) ->
    PlainBin = iolist_to_binary(Plaintext),
    case v2_stored(Ciphertext) of
        {ok, Stored} ->
            case verify_v2(PlainBin, Stored) of
                {ok, _} -> {ok, #{version => v2}};
                Err -> Err
            end;
        error ->
            case verify_legacy_plan(PlainBin, Ciphertext) of
                {ok, Variant, Candidate} ->
                    {ok, #{version => legacy, variant => Variant, candidate => Candidate}};
                Err ->
                    Err
            end
    end.

%% @private legacy 链验证并返回命中变体（供升级计算 v2）
verify_legacy_plan(PlainBin, Ciphertext) ->
    Decoded = try_decode_hmac_sha512(Ciphertext),
    Candidates = candidate_list(PlainBin),
    case Decoded of
        {ok, Salt, Ciphertext3} ->
            case plan_candidates(Candidates, Salt, Ciphertext3, 1) of
                {ok, Variant, Candidate} ->
                    {ok, Variant, Candidate};
                _ ->
                    case
                        verify(
                            PlainBin, default_md5, config_ds:env(password_salt, <<>>), Ciphertext
                        )
                    of
                        {ok, _} -> {ok, 1, PlainBin};
                        Err -> Err
                    end
            end;
        _ ->
            case verify(PlainBin, default_md5, config_ds:env(password_salt, <<>>), Ciphertext) of
                {ok, _} -> {ok, 1, PlainBin};
                Err -> Err
            end
    end.

-spec verify(iodata(), iodata()) -> {ok, []} | {error, binary()}.
verify(Plaintext, Ciphertext) ->
    % 统一收敛为 binary：verify_hmac_sha512 的 md5 回退路径用 binary_to_list，
    % 列表输入会 badarg；spec 声明 iodata，两态皆须可用
    PlainBin = iolist_to_binary(Plaintext),
    % Task 11 / LT-05：v2 形态先走 versioned KDF 验证
    case v2_stored(Ciphertext) of
        {ok, Stored} ->
            verify_v2(PlainBin, Stored);
        error ->
            verify_legacy(PlainBin, Ciphertext)
    end.

%% @private 既有 legacy 链（原 verify/2 主体）
verify_legacy(PlainBin, Ciphertext) ->
    % 首先尝试解码为 hmac_sha512 格式
    Decoded = try_decode_hmac_sha512(Ciphertext),
    case Decoded of
        {ok, Salt, Ciphertext3} ->
            % 尝试新格式（SHA-256 预哈希，2026-08-26 迁移）
            case verify_hmac_sha512(PlainBin, Salt, Ciphertext3) of
                {ok, _} = Ok ->
                    Ok;
                _ ->
                    % 回退旧格式（MD5 预哈希，兼容存量密码；verify/4 内部自行计算 md5）
                    verify(PlainBin, default_md5, config_ds:env(password_salt, <<>>), Ciphertext)
            end;
        _ ->
            % 回退到旧的 md5 格式（仅用于存量旧密码，password_salt 从 sys.config 读取）
            verify(PlainBin, default_md5, config_ds:env(password_salt, <<>>), Ciphertext)
    end.

%% @private 尝试解码为 hmac_sha512 格式
-spec try_decode_hmac_sha512(iodata()) -> {ok, binary(), binary()} | error.
try_decode_hmac_sha512(Ciphertext) ->
    try
        Decoded = base64:decode(legacy_base64_bytes(Ciphertext), #{padding => false}),
        case binary:split(Decoded, <<$:>>, [global]) of
            [Salt, <<"hmac_sha512">>, Ciphertext3] ->
                {ok, Salt, Ciphertext3};
            _ ->
                error
        end
    catch
        _:_:_ -> error
    end.

%% Versioned records have always been binary-only. Do not normalize a legacy
%% list into a v2 value or change the fallback order.
-spec v2_stored(iodata()) -> {ok, binary()} | error.
v2_stored(Bin) when is_binary(Bin) ->
    case elib_kdf:parse_v2(Bin) of
        {ok, _} -> {ok, Bin};
        error -> error
    end;
v2_stored(_) ->
    error.

%% OTP's legacy list decoder accepts flat byte strings, not nested iodata.
%% Validate that shape before using the equivalent binary decoder.
-spec legacy_base64_bytes(iodata()) -> binary().
legacy_base64_bytes(Bin) when is_binary(Bin) -> Bin;
legacy_base64_bytes(List) -> list_to_binary(flat_bytes(List)).

-spec flat_bytes(iodata()) -> [byte()].
flat_bytes([]) ->
    [];
flat_bytes([Byte | Rest]) when is_integer(Byte), Byte >= 0, Byte =< 255 ->
    [Byte | flat_bytes(Rest)].

-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

-include("eunit_setup.hrl").

md5_test_() ->
    ?TEST_WITH_APP(fun() ->
        Plaintext = "abc",
        Ciphertext = generate(Plaintext),
        Resp = verify(Plaintext, Ciphertext),

        ?assert(Resp =:= {ok, []}),
        ?DEBUG_LOG(Resp)
    end).

hmac_sha512_test_() ->
    ?TEST_WITH_APP(fun() ->
        Plaintext = "abc",
        Ciphertext = generate(Plaintext),
        Resp = verify(Plaintext, Ciphertext),
        ?assert(Resp =:= {ok, []}),
        ?DEBUG_LOG(Resp)
    end).

-endif.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

-spec verify
    (iodata(), default_md5, term(), iodata()) -> {ok, []} | {error, binary()};
    (iodata(), hmac_sha512, iodata(), iodata()) -> {ok, []} | {error, binary()}.
verify(Plaintext, default_md5, Salt, Ciphertext) when is_list(Plaintext) ->
    verify(list_to_binary(Plaintext), default_md5, Salt, Ciphertext);
verify(Plaintext, default_md5, Salt, Ciphertext) when is_list(Ciphertext) ->
    verify(Plaintext, default_md5, Salt, list_to_binary(Ciphertext));
verify(Plaintext, default_md5, Salt, Ciphertext) when is_binary(Salt) ->
    Plaintext2 = <<Plaintext/binary, Salt/binary>>,
    % ?DEBUG_LOG(Plaintext2),
    Ciphertext2 = elib_hasher:md5(binary_to_list(Plaintext2)),
    % ?DEBUG_LOG([default_md5, Ciphertext2, Ciphertext]),
    eq(Ciphertext, Ciphertext2);
verify(_, default_md5, _, _) ->
    erlang:error(badarg);
verify(Plaintext, hmac_sha512, Salt, Ciphertext) ->
    Ciphertext2 = elib_hasher:hmac_sha512(iolist_to_binary(Plaintext), Salt),
    eq(iolist_to_binary(Ciphertext), Ciphertext2).

%% @private 验证 HMAC-SHA512 格式密码（按预哈希变体依次尝试，全部走 eq/2 常数时间比较）
%% ① 直值：与 generate/1 存储的 hmac(P, Salt) 成对，必须最先尝试——
%%    缺此分支则 generate/verify 往返必假（2026-08-28 发布审查 C-1）
%% ② SHA-256 预哈希：为前端 sha256 切换预留
%% ③ MD5 预哈希：兼容旧协议 hmac 行
%% ④ SHA-256(MD5-hex)：兼容注册/设密链（前端先 md5-hex 再传输，服务端
%%    以 md5-hex 值为输入存储）与改密链（existing_pwd 传明文）的组合——
%%    批次120 实证：缺此候选时，md5-输入存储的账号改密旧密码验证必败
-spec verify_hmac_sha512(iodata(), binary(), binary()) -> {ok, []} | {error, binary()}.
verify_hmac_sha512(Plaintext, Salt, Ciphertext) ->
    PlainBin = iolist_to_binary(Plaintext),
    Candidates = [candidate_variant(PlainBin, V) || V <- lists:seq(1, 4)],
    verify_candidates(Candidates, Salt, Ciphertext).

%% @doc 输入候选变体（Task 11 / LT-05 抽取供 elib_kdf 复用）：
%% 1 直值 / 2 sha256(直值) / 3 md5hex / 4 sha256(md5hex)
-spec candidate_variant(binary(), 1..4) -> binary().
candidate_variant(PlainBin, 1) -> PlainBin;
candidate_variant(PlainBin, 2) -> crypto:hash(sha256, PlainBin);
candidate_variant(PlainBin, 3) -> elib_hasher:md5(binary_to_list(PlainBin));
candidate_variant(PlainBin, 4) -> crypto:hash(sha256, elib_hasher:md5(binary_to_list(PlainBin))).

%% @private 候选列表（顺序即变体序号）
candidate_list(PlainBin) ->
    [candidate_variant(PlainBin, V) || V <- lists:seq(1, 4)].

%% @private legacy 链验证并返回命中变体
plan_candidates([C | Rest], Salt, Ciphertext3, Idx) ->
    case eq(Ciphertext3, elib_hasher:hmac_sha512(C, Salt)) of
        {ok, _} -> {ok, Idx, C};
        _ -> plan_candidates(Rest, Salt, Ciphertext3, Idx + 1)
    end;
plan_candidates([], _, _, _) ->
    {error, <<"errorPassword">>}.

%% Task 11 / LT-05：v2 验证桥接
-spec verify_v2(iodata(), binary()) -> {ok, []} | {error, binary()}.
verify_v2(Plain, Stored) ->
    elib_kdf:verify_v2(Plain, Stored).

-spec verify_candidates([binary()], binary(), binary()) -> {ok, []} | {error, binary()}.
verify_candidates([], _Salt, _Ciphertext) ->
    {error, <<"errorPassword">>};
verify_candidates([P | Rest], Salt, Ciphertext) ->
    case eq(Ciphertext, elib_hasher:hmac_sha512(P, Salt)) of
        {ok, _} = Ok -> Ok;
        _ -> verify_candidates(Rest, Salt, Ciphertext)
    end.

-spec eq(binary(), binary()) -> {ok, []} | {error, binary()}.
eq(Ciphertext, Ciphertext2) ->
    % 常数时间比较，避免逐字节比对泄露时序信息（原用 =:= 直接比较存在时序攻击风险）
    case crypto:hash_equals(crypto:hash(sha256, Ciphertext), crypto:hash(sha256, Ciphertext2)) of
        true -> {ok, []};
        false -> {error, <<"errorPassword">>}
    end.
