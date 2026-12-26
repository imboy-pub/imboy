-module(log_redact).

%%%===================================================================
%%% @doc 日志脱敏共享层（Overseas Compliance Plan Task V-02）
%%%
%%% 接入点是唯一的 sink：elib_log:safe_log 在交给 lager 之前对日志
%%% 做「键 + 值」两轮脱敏，全仓调用点无需改动。
%%%
%%% 两轮语义：
%%%   term/1 —— 键脱敏（精确键名集 + 安全词干包含层，map/proplist 递归）
%%%             + binary 值的模式脱敏；在字符串化之前跑，键值关系还在。
%%%   text/1 —— 字符串上的值模式兜底（JWT/Bearer/手机号/邮箱/URL 敏感
%%%             参数/凭据形状串）；兜住 term 轮抓不住的字符串内嵌秘密。
%%%
%%% 判定口径与 user_export_logic:sensitive_key/1 对齐（宁可多剥不可
%%% 漏剥）；键判定两层：精确集覆盖裸键名；安全词干（credential/secret/
%%% token/signature/authorization 等不会作为普通英文词出现在无关键名里）
%%% 做包含匹配，覆盖命名空间键形（x-imboy-credential、jwt_secret、
%%% bucket_token…）。sign/auth 这类有子串陷阱（design/assignment）的
%%% 词干只保留精确匹配，不做包含层。
%%% 裸 code 键不脱敏（error_code/http code 误伤面太广），验证码用
%%% verify_code/sms_code/verification_code 精确键覆盖，调用点纪律为
%%% 「验证码不进日志」的最后防线仍是 code review。
%%%
%%% fail-closed：脱敏自身出错时返回 [REDACT_ERROR] 占位，绝不回退
%%% 原文——日志丢失可排查，秘密泄漏不可撤回。
%%% @end
%%%===================================================================

-export([term/1, text/1]).

-ifdef(TEST).
-export([forbidden_key/1]).
-endif.

%% 预编译正则缓存在 persistent_term（进程共享，编译一次）
-define(JWT_MP, log_redact_jwt_mp).
-define(BEARER_MP, log_redact_bearer_mp).
-define(MOBILE_MP, log_redact_mobile_mp).
-define(EMAIL_MP, log_redact_email_mp).
-define(URL_SECRET_MP, log_redact_url_secret_mp).
-define(CRED_SHAPE_MP, log_redact_cred_shape_mp).

-define(REDACTED, <<"[REDACTED]">>).
-define(REDACT_ERROR, <<"[REDACT_ERROR]">>).

%% @doc term 形态脱敏：map/proplist 键精确匹配 + binary 值模式。
-spec term(term()) -> term().
term(M) when is_map(M) ->
    maps:fold(
        fun(K, V, Acc) ->
            case forbidden_key(K) of
                true -> Acc#{K => ?REDACTED};
                false -> Acc#{K => term(V)}
            end
        end,
        #{},
        M
    );
term([{K, _V} | Rest] = PropList) when (is_atom(K) orelse is_binary(K) orelse is_list(K)) ->
    case lists:all(fun(E) -> is_tuple(E) andalso tuple_size(E) =:= 2 end, Rest) of
        true ->
            %% proplist：键值对逐项判定
            [
                case is_key_like(K0) andalso forbidden_key(K0) of
                    true -> {K0, ?REDACTED};
                    false -> {K0, term(V0)}
                end
             || {K0, V0} <- PropList
            ];
        false ->
            [term(E) || E <- PropList]
    end;
term(L) when is_list(L) ->
    [term(E) || E <- L];
term(B) when is_binary(B) ->
    text(B);
term(T) ->
    T.

%% @doc 字符串值模式兜底：JWT / Bearer / 手机号 / 邮箱 / URL 敏感参数。
%% char list 输入（ensure_string 产物）转 binary 处理后返回 binary。
-spec text(term()) -> term().
text(S0) when is_list(S0); is_binary(S0) ->
    case utf8(S0) of
        error -> ?REDACT_ERROR;
        {ok, S} -> redact_utf8(S)
    end;
text(T) ->
    T.

redact_utf8(S) ->
    S1 = re_replace(
        S,
        ?JWT_MP,
        <<"eyJ[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]+">>,
        <<"[REDACTED]">>
    ),
    S2 = re_replace(S1, ?BEARER_MP, "(?i)bearer[[:space:]]+[A-Za-z0-9._~-]+", <<"[REDACTED]">>),
    %% 手机号：捕获组保持前后分隔符，避免吞掉相邻字符
    S3 = re_replace(
        S2,
        ?MOBILE_MP,
        "(^|[^0-9])1[3-9][0-9]{9}([^0-9]|$)",
        "\\1[REDACTED]\\2"
    ),
    S4 = re_replace(
        S3,
        ?EMAIL_MP,
        "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}",
        <<"[REDACTED]">>
    ),
    %% URL 敏感参数：保留参数名，只清参数值（\1 是参数名捕获组）
    S5 = re_replace(
        S4,
        ?URL_SECRET_MP,
        "(?i)([?&](?:token|access_token|refresh_token|sign|signature|ticket|auth)=)[^&[:space:]]+",
        "\\1[REDACTED]"
    ),
    %% 凭据形状串兜底：<prefix>_<digits>.<secret>（含已退役的 application
    %% 凭据历史形态与现役系统凭证 locator 形态）；语义与键层一致——按形状
    %% 通用处理，不点名任何具体前缀字面量。
    re_replace(
        S5,
        ?CRED_SHAPE_MP,
        "(?i)\\b[a-z][a-z0-9_]*_[0-9]{3,}\\.[a-z0-9]{12,}\\b",
        <<"[REDACTED]">>
    ).

%% ===================================================================
%% Internal Functions
%% ===================================================================

%% @doc 键名是否命中禁止集（大小写不敏感；atom/binary/字符串统一判定）。
%% 精确匹配集合：与 user_export_logic 的子串口径不同——日志键来自代码
%% 与协议字段，精确集足以覆盖且不会把 design/assignment 误判为 sign。
-spec forbidden_key(term()) -> boolean().
forbidden_key(K) when is_atom(K); is_binary(K); is_list(K) ->
    case utf8(key_text(K)) of
        error ->
            %% A malformed textual key cannot safely classify its value.
            true;
        {ok, Key} ->
            Lower = string:lowercase(Key),
            exact_key(Lower) orelse credential_stem_key(Lower)
    end;
forbidden_key(_) ->
    false.

%% 精确匹配集合：与 user_export_logic 的子串口径不同——日志键来自代码
%% 与协议字段，精确集足以覆盖裸键名且不会把 design/assignment 误判为 sign。
exact_key(Lower) ->
    lists:member(
        Lower,
        [
            <<"password">>,
            <<"passwd">>,
            <<"pwd">>,
            <<"secret">>,
            <<"secret_key">>,
            <<"client_secret">>,
            <<"token">>,
            <<"access_token">>,
            <<"refresh_token">>,
            <<"id_token">>,
            <<"private_key">>,
            <<"privatekey">>,
            <<"salt">>,
            <<"password_salt">>,
            <<"credential">>,
            <<"credentials">>,
            <<"api_key">>,
            <<"apikey">>,
            <<"access_key">>,
            <<"authorization">>,
            <<"auth">>,
            <<"cookie">>,
            <<"set-cookie">>,
            <<"sign">>,
            <<"signature">>,
            <<"openid">>,
            <<"session_key">>,
            <<"verify_code">>,
            <<"sms_code">>,
            <<"verification_code">>,
            <<"email_code">>,
            <<"plaintext">>,
            <<"plain_text">>,
            <<"plain">>,
            <<"msg_content">>,
            <<"message_content">>,
            <<"password_hash">>,
            <<"passhash">>
        ]
    ).

%% 安全词干包含层：这些词干不会作为普通英文词出现在无关键名里，命名
%% 空间键形（x-imboy-credential、jwt_secret、bucket_token、x-imboy-signature）
%% 由本层兜住。sign/auth 有子串陷阱（assignment/design），不进本层。
credential_stem_key(Lower) ->
    lists:any(
        fun(Stem) -> binary:match(Lower, Stem) =/= nomatch end,
        [
            <<"credential">>,
            <<"secret">>,
            <<"token">>,
            <<"signature">>,
            <<"password">>,
            <<"passwd">>,
            <<"private_key">>,
            <<"api_key">>,
            <<"access_key">>,
            <<"session_key">>,
            <<"authorization">>,
            <<"cookie">>,
            <<"passhash">>
        ]
    ).

is_key_like(K) when is_atom(K); is_binary(K); is_list(K) -> true;
is_key_like(_) -> false.

key_text(K) when is_atom(K) -> atom_to_binary(K, utf8);
key_text(K) -> K.

-spec utf8(term()) -> {ok, binary()} | error.
utf8(Input) ->
    case chardata(Input) of
        error ->
            error;
        Data ->
            case unicode:characters_to_binary(Data) of
                B when is_binary(B) -> {ok, B};
                _ -> error
            end
    end.

%% The public logging boundary also accepts arbitrary Erlang terms. Refine
%% only textual input; partial encodings and invalid nodes must never be
%% returned to the logger as printable original content.
-type text_data() :: binary() | [char() | text_data()].

-spec chardata(term()) -> text_data() | error.
chardata(B) when is_binary(B) ->
    B;
chardata([]) ->
    [];
chardata([Head | Tail]) ->
    case {character_data(Head), chardata(Tail)} of
        {error, _} -> error;
        {_, error} -> error;
        {H, T} when is_binary(T) -> [H, T];
        {H, T} -> [H | T]
    end;
chardata(_) ->
    error.

-spec character_data(term()) -> char() | text_data() | error.
character_data(C) when is_integer(C), C >= 0, C =< 16#10ffff ->
    C;
character_data(Other) ->
    chardata(Other).

%% 正则按需编译进 persistent_term（首次调用编译，此后进程共享）
-spec mp(atom(), binary()) -> re:mp().
mp(CacheKey, Pattern) ->
    case persistent_term:get(CacheKey, undefined) of
        undefined ->
            {ok, Compiled} = re:compile(Pattern),
            ok = persistent_term:put(CacheKey, Compiled),
            Compiled;
        Compiled ->
            Compiled
    end.

-spec re_replace(binary(), atom(), iodata(), iodata()) -> binary().
re_replace(Subject0, CacheKey, Pattern, Replacement) ->
    try
        MP = mp(CacheKey, iolist_to_binary(Pattern)),
        %% re:replace 直接返回替换后的串（{ok, ...} 包装是 re:run 的形态）
        re:replace(Subject0, MP, Replacement, [global, {return, binary}])
    catch
        _:_ ->
            %% 正则环节失败宁可整串脱敏，不回退原文
            ?REDACT_ERROR
    end.
