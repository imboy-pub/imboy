-module(config_ds).

%%%
% config 领域服务模块
% config domain service 缩写
%%%

-export([get/1, get/2, cached_policy_values/0, warm_policy_values/0]).
-export([frozen_policy_context/0, frozen_policy_binding_current/1]).
-export([set/2, set/4]).
-export([aes_encrypt/1]).
-export([env/1, env/2, env/3]).
-export([reload/0, local_reload/0]).
-export([ice_servers/0]).

-ifdef(TEST).
-export([invalidate_policy_values/1]).
-endif.

-include_lib("kernel/include/logger.hrl").

-include("log.hrl").
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

% config_ds:env(test).
% config_ds:env(lager, colors, undefined).
-spec env(atom() | binary() | [atom() | binary()]) -> any().
env(Attr) ->
    env(Attr, undefined).

-spec env(atom() | binary() | [atom() | binary()], term()) -> any().
env(Attr, Def) ->
    env(imboy, Attr, Def).

-spec env(atom(), atom() | binary() | [atom() | binary()], term()) -> any().
env(App, [Attr], Def) ->
    %% Single-element list case
    env(App, Attr, Def);
env(App, [Key | SubKeys], Def) ->
    %% Multi-level key access
    case env(App, Key, undefined) of
        ConfigList when is_list(ConfigList) ->
            get_nested_value(SubKeys, ConfigList, Def);
        _ ->
            Def
    end;
env(App, Attr, Def) ->
    case application:get_env(App, Attr) of
        {ok, Value} ->
            Value;
        _ ->
            Def
    end.

%% @doc 获取 WebRTC ICE Server 配置列表
%% 从 sys.config 中读取 {imboy, [{ice_servers, [...]}]}
%% 返回值可直接序列化为 JSON 返回给客户端
-spec ice_servers() -> [map()].
ice_servers() ->
    case application:get_env(imboy, ice_servers) of
        {ok, Servers} when is_list(Servers) ->
            [normalize_ice_server(S) || S <- Servers];
        _ ->
            %% 默认 STUN 服务器
            [#{<<"urls">> => <<"stun:stun.l.google.com:19302">>}]
    end.

%% @doc 将 ICE server 配置中的 atom key 转为 binary key（用于 JSON 序列化）
normalize_ice_server(S) when is_map(S) ->
    maps:fold(
        fun(K, V, Acc) ->
            BinK = elib_cnv:safe_to_binary(K),
            BinV = elib_cnv:safe_to_binary(V),
            Acc#{BinK => BinV}
        end,
        #{},
        S
    );
normalize_ice_server(_) ->
    #{}.

% config_ds:reload().
-spec reload() -> ok.
reload() ->
    Path = config_file(),
    reload(Path).

%% 重新加载 sys.config 配置
%% [config_ds:env(test), config_ds:local_reload(), config_ds:env(test)].
-spec local_reload() -> ok.
local_reload() ->
    IMBoyEnv = binary_to_list(imboy_env:current()),
    From = code:root_dir() ++ "/../../config/sys." ++ IMBoyEnv ++ ".config",
    To = config_file(),
    % Res1 = file:delete(To),
    % elib_log:error("~p~n", [Res1]),
    ok = elib_log:info("~p~n", [#{from => From, to => To}]),
    _ = file:copy(From, To, infinity),
    % Res2 = file:copy(From, To, infinity),
    % elib_log:error("copy file res: ~p~n", [Res2]),
    reload(To),
    ok.

% config_ds:get(<<"site_name">>).
-spec get(binary()) -> any().
get(Key) ->
    get(Key, <<>>).

-spec get(binary(), term()) -> any().
get(Key, Default) ->
    Key2 = ec_cnv:to_binary(Key),
    CacheKey = cache_key(Key2),
    Fenced = imboy_cache_policy:is_fenced(CacheKey),
    Fun = fun() ->
        case pluck_decrypted_value(Key2, Default) of
            Default ->
                imboy_cache:uncached(Default);
            B ->
                Value = jsone:decode(B, [{object_format, map}]),
                case Fenced of
                    true -> Value;
                    false -> imboy_cache:uncached(Value)
                end
        end
    end,
    MemoKey =
        case Fenced of
            true -> CacheKey;
            false -> {config5, Key2, uncached_v1}
        end,
    imboy_cache:memo(Fun, MemoKey, 864000).

-define(POLICY_KEYS, [<<"product_profile">>, <<"capabilities">>, <<"features">>]).
-define(POLICY_CACHE_KEY, {config5, journal_cs_policy_snapshot_v1}).
-define(POLICY_REFRESHER, journal_cs_policy_refresher).
-define(POLICY_REFRESH_BACKOFF_MS, 1000).

%% The existing cache generation already advances on local and observed
%% remote invalidations. A local change token additionally records successful
%% policy DB writes even when the cache sync process cannot publish/flush.
%% Keep the last warmed token separate: a concurrent/new write cannot be
%% accidentally cleared by a stale warm completing afterwards.
-define(POLICY_CHANGE, {?MODULE, policy_change_token}).
-define(POLICY_WARM, {?MODULE, policy_warmed_snapshot}).

%% An authoritative SQL error must never become a cached default.
-spec warm_policy_values() -> ok | {error, term()}.
warm_policy_values() ->
    Token = persistent_term:get(?POLICY_CHANGE, undefined),
    case refresh_local_policy_fence(Token) of
        ok -> warm_policy_generation(Token);
        {error, _} = Error -> Error
    end.

refresh_local_policy_fence(undefined) -> ok;
refresh_local_policy_fence(Token) ->
    case persistent_term:get(?POLICY_WARM, undefined) of
        {Token, _, _} -> ok;
        _ -> imboy_cache:invalidate(?POLICY_CACHE_KEY)
    end.

warm_policy_generation(Token) ->
    Generation = policy_generation(),
    Loader = fun() ->
        case load_policy_values() of
            {ok, _} = Value -> Value;
            {error, _} = Error -> imboy_cache:uncached(Error)
        end
    end,
    case imboy_cache:memo(Loader, ?POLICY_CACHE_KEY, 864000) of
        {ok, _} ->
            %% A successful uncached authority read is not proof the cache
            %% has an authoritative current value. Do not clear a dirty
            %% change fence until the actual warmed cache hit is readable
            %% and its declared encryption policy is strictly valid.
            case imboy_cache:get(?POLICY_CACHE_KEY) of
                {ok, {ok, Values}} when is_map(Values) ->
                    finish_policy_warm(Token, Generation, Values);
                _ -> {error, policy_snapshot_unavailable}
            end;
        {error, _} = Error -> Error
    end.

finish_policy_warm(Token, Generation, Values) ->
    case imboy_policy:validated_snapshot_encryption_required(Values) of
        {ok, Required} ->
            case Token =:= persistent_term:get(?POLICY_CHANGE, undefined) andalso
                Generation =:= policy_generation() of
                true ->
                    persistent_term:put(?POLICY_WARM, {Token, Generation, Required}),
                    ok;
                false -> {error, policy_snapshot_dirty}
            end;
        {error, _} = Error -> Error
    end.


policy_generation() ->
    %% The pure/cold test boundary may have no cache ETS yet.
    try {imboy_cache_sync:node_boot(), imboy_cache_sync:generation(?POLICY_CACHE_KEY)}
    catch
        error:badarg ->
            logger:debug("Policy cache generation unavailable during cold read class=error"),
            undefined;
        Class:_ ->
            logger:warning("Policy cache generation read failed class=~p", [Class]),
            undefined
    end.

%% The PostgreSQL 317 group policy fence freezes product_profile/capabilities
%% for the entire lifetime of the activated Journal group authority. A lease
%% issuer may bind an authoritative frozen read to this local cache generation.
%% The digest also binds local defaults and authority selection; it conveys no
%% secret config values. A real local policy write or authority/boot change
%% cannot be treated as a generic cache topology transition.
-spec frozen_policy_context() -> map() | undefined.
frozen_policy_context() ->
    case policy_generation() of
        {Boot, Generation} when is_integer(Generation), Generation >= 0 ->
            Token = persistent_term:get(?POLICY_CHANGE, undefined),
            Inputs = frozen_policy_authority_inputs(Token),
            Digest = crypto:hash(sha256, term_to_binary(Inputs, [deterministic])),
            case Token =:= persistent_term:get(?POLICY_CHANGE, undefined) andalso
                Inputs =:= frozen_policy_authority_inputs(Token) andalso
                {Boot, Generation} =:= policy_generation()
            of
                true -> #{boot => Boot, generation => Generation, authority => Digest};
                false -> undefined
            end;
        _ -> undefined
    end.

frozen_policy_authority_inputs(Token) ->
    {Token, application:get_env(imboy, product_profile),
        application:get_env(imboy, capabilities), application:get_env(imboy, pg_conf),
        application:get_env(imboy, journal_lease_tenant)}.

%% A later topology-only generation can be rebound to the immutable, signed
%% PG policy, but never across a different local token, authority or cache boot.
%% The current-generation observation must itself be coherent.
-spec frozen_policy_binding_current(term()) -> boolean().
frozen_policy_binding_current(#{boot := Boot, generation := Issued, authority := Authority})
        when is_integer(Issued), Issued >= 0, is_binary(Authority), byte_size(Authority) =:= 32 ->
    case frozen_policy_context() of
        #{boot := Boot, generation := Current, authority := Authority} when Current >= Issued ->
            %% An independently observed required declaration at or after the
            %% signed snapshot is contradictory evidence, even if its cache
            %% row was evicted. An older generation may be pre-freeze history.
            case persistent_term:get(?POLICY_WARM, undefined) of
                {_, {Boot, Seen}, true} when Seen >= Issued -> false;
                _ -> true
            end;
        _ -> false
    end;
frozen_policy_binding_current(_) -> false.

-spec cached_policy_values() -> {ok, map()} |
    {error, policy_snapshot_unavailable | policy_snapshot_dirty}.
cached_policy_values() ->
    Token = persistent_term:get(?POLICY_CHANGE, undefined),
    Warm = persistent_term:get(?POLICY_WARM, undefined),
    Generation = policy_generation(),
    LocalDirty = Token =/= undefined andalso
        case Warm of {Token, _, _} -> false; _ -> true end,
    case LocalDirty of
        true ->
            request_policy_refresh(),
            {error, policy_snapshot_dirty};
        false ->
            case imboy_cache:get(?POLICY_CACHE_KEY) of
                {ok, {ok, Values}} when is_map(Values) ->
                    case Token =:= persistent_term:get(?POLICY_CHANGE, undefined) andalso
                        Generation =:= policy_generation() of
                        true -> {ok, Values};
                        false ->
                            request_policy_refresh(),
                            {error, policy_snapshot_dirty}
                    end;
                _ ->
                    request_policy_refresh(),
                    case known_policy_generation_change(Warm, Generation) of
                        true -> {error, policy_snapshot_dirty};
                        false -> {error, policy_snapshot_unavailable}
                    end
            end
    end.

%% Even if the cache is later evicted without a new generation change,
%% a last-known required declaration cannot be forgotten by an old lease.
known_policy_generation_change({_, _, true}, _) -> true;
known_policy_generation_change({_, Previous, false}, Current) ->
    Previous =/= Current andalso Current =/= undefined;
known_policy_generation_change(undefined, {_, Generation}) ->
    Generation > 0;
known_policy_generation_change(_, _) -> false.

%% Never join a PostgreSQL query in the owned request. Registration makes
%% simultaneous cold requests share one refresh and caps retries on a down DB.
request_policy_refresh() ->
    case whereis(?POLICY_REFRESHER) of
        undefined ->
            _ = spawn(fun refresh_policy_values/0),
            ok;
        _ ->
            ok
    end.

refresh_policy_values() ->
    try register(?POLICY_REFRESHER, self()) of
        true ->
            case try_warm_policy_values() of
                ok -> ok;
                {error, _} -> receive
                    after ?POLICY_REFRESH_BACKOFF_MS -> ok
                    end
            end
    catch
        error:badarg -> ok
    end.

try_warm_policy_values() ->
    try
        warm_policy_values()
    catch
        _:_ -> {error, policy_snapshot_unavailable}
    end.

load_policy_values() ->
    Sql = <<
        "SELECT key, decode(encode(decrypt(decode(replace(value,'aes_cbc_',''),'base64'),"
        " $1,'aes-cbc/pad:pkcs'),'escape'),'base64') AS value FROM public.config WHERE key=ANY($2::text[])"
    >>,
    case elib_pg:query(Sql, [env(postgre_aes_key), ?POLICY_KEYS]) of
        {ok, Rows} -> decode_policy_values(Rows);
        {error, _} = Error -> Error
    end.

decode_policy_values(Rows) ->
    try
        maps:from_list([
            {Key, jsone:decode(Value, [{object_format, map}])}
         || #{<<"key">> := Key, <<"value">> := Value} <- Rows
        ])
    of
        Values when map_size(Values) =:= length(Rows) -> {ok, Values};
        _ -> {error, invalid_policy_snapshot}
    catch
        _:_ -> {error, invalid_policy_snapshot}
    end.

invalidate_policy_values(Key) ->
    case lists:member(Key, ?POLICY_KEYS) of
        true ->
            %% Mark before the sync call: on failure a stale cache hit may
            %% otherwise authorize plaintext with the old signed lease.
            persistent_term:put(?POLICY_CHANGE, make_ref()),
            imboy_cache:invalidate(?POLICY_CACHE_KEY);
        false -> ok
    end.

% config_ds:set(<<"dbc">>, <<"ddd2">>).
% config_ds:get(<<"dbc">>).
-spec set(binary(), term()) -> ok.
set(Key, Val) ->
    set(Key, Val, <<>>, <<>>).

-spec set(binary(), term(), binary(), binary()) -> ok.
set(Key, Val, Title, Remark) ->
    Key2 = ec_cnv:to_binary(Key),
    case
        save(
            Key2,
            % save 在真正写入前完成加密，不落明文中间态
            #{
                <<"value">> => jsone:encode(Val, [native_utf8]),
                <<"tab">> => <<"sys">>,
                <<"system">> => true,
                <<"title">> => ec_cnv:to_binary(Title),
                <<"remark">> => ec_cnv:to_binary(Remark)
            }
        )
    of
        ok -> ok;
        {error, _Reason} -> erlang:error({config_write_failed, authority_write_failed})
    end.

-spec save(binary(), map()) -> ok | {error, term()}.
save(Key, Data) ->
    case encrypt_config_value(maps:get(<<"value">>, Data)) of
        {ok, Cipher} ->
            Now = elib_dt:now(),
            Result =
                case elib_pg:pluck(<<"config">>, <<"count(*) as count">>, #{key => Key}, #{}) of
                    {ok, 0} ->
                        elib_pg:insert(<<"config">>, Data#{
                            <<"value">> => Cipher,
                            <<"key">> => Key,
                            <<"updated_at">> => null,
                            <<"created_at">> => Now
                        });
                    {ok, Count} when is_integer(Count), Count > 0 ->
                        elib_pg:update(
                            <<"config">>,
                            Data#{
                                <<"value">> => Cipher, <<"updated_at">> => Now
                            },
                            <<"key = $1">>,
                            [Key]
                        );
                    {error, _} = Error ->
                        Error
                end,
            case Result of
                {ok, Count1} when is_integer(Count1), Count1 > 0 ->
                    %% DB 写入成功即成功；缓存同步失效尽力而为——
                    %% sync 进程不可用时 invalidate 返回 {error, sync_unavailable}，
                    %% 不得反转为写失败（f93a842a 引入的回归）。
                    _ = invalidate_policy_values(Key),
                    _ = imboy_cache:invalidate(cache_key(Key)),
                    ok;
                {ok, 0} ->
                    {error, config_not_written};
                {error, _} = Error1 ->
                    Error1
            end;
        {error, _} = Error ->
            Error
    end.

% config_ds:aes_encrypt(<<"login_rsa_pub_key">>).
% config_ds:get(<<"login_rsa_pub_key">>).

% config_ds:get(<<"login_rsa_priv_key">>).
% config_ds:aes_encrypt(<<"login_rsa_priv_key">>).

% config_ds:aes_encrypt(<<"login_pwd_rsa_encrypt">>).
% config_ds:aes_encrypt(<<"site_name">>).
-spec aes_encrypt(binary() | list()) -> binary() | {error, term()}.
aes_encrypt(Key) when is_list(Key) -> aes_encrypt(list_to_binary(Key));
aes_encrypt(Key) ->
    case elib_pg:query(<<"SELECT value FROM public.config WHERE key = $1 LIMIT 1">>, [Key]) of
        {ok, [#{<<"value">> := Val}]} -> do_aes_encrypt(Key, Val);
        {ok, []} -> {error, config_not_found};
        {error, _} = Error -> Error
    end.

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

cache_key(K) ->
    {config5, K}.

reload(Path) ->
    {ok, Items} = file:consult(Path),
    % elib_log:error("~p~n", [Items]),
    [_ = application:set_env(Conf) || Conf <- Items],
    ok.

% config_ds:config_file().
config_file() ->
    {imboy, _, Vsn} = lists:keyfind(imboy, 1, application:which_applications()),
    code:root_dir() ++ "/releases/" ++ Vsn ++ "/sys.config".

%% @private 读取并解密 config.value（A-07，审计缺陷 #26）
%%
%% 主密钥走绑定参数 $1，不再由 elib_hasher:decoded_field/1 内联进 SQL 列表达式 ——
%% 后者会让密钥进入慢查询日志、pg_stat_statements 归一化文本与异常堆栈。
%%
%% 说明：config.value 走的是 pgcrypto 真加密（见 do_aes_encrypt/2 的 $2 绑定参数），
%% 与 user_collect.info 的历史脏数据不同，这里的密文有效，只需把密钥挪出 SQL 文本。
-spec pluck_decrypted_value(binary(), D) -> binary() | D when D :: term().
pluck_decrypted_value(Key, Default) ->
    Sql = <<
        "SELECT decode(encode(decrypt(decode(replace(value, 'aes_cbc_', ''), 'base64'), "
        "$1, 'aes-cbc/pad:pkcs'), 'escape'), 'base64') AS value "
        "FROM public.config WHERE key = $2 LIMIT 1"
    >>,
    case elib_pg:query(Sql, [env(postgre_aes_key), Key]) of
        {ok, [#{<<"value">> := Val} | _]} when is_binary(Val) ->
            Val;
        _ ->
            Default
    end.

%% 审计 #26 其余两点在此处的结论：
%% - pgcrypto encrypt/3 固定全零 IV → 同一明文密文确定性。config 表是运维配置、
%%   非用户数据，且 value 在写入前已 base64，未做改造；新代码一律改用
%%   elib_cipher:aes_gcm_encrypt/2（随机 IV + AEAD），见 elib_hasher:encoded_val/1。
%% - 密钥在 do_aes_encrypt/2 里走的是 $2 绑定参数，从未进入 SQL 文本，无泄漏。
%% 在写入前生成最终密文；加密失败不先落明文，也不广播失效。
encrypt_config_value(<<"aes_cbc_", _/binary>> = Cipher) ->
    {ok, Cipher};
encrypt_config_value(Val) ->
    Sql = <<
        "SELECT 'aes_cbc_' || encode(encrypt(encode($1::bytea, 'base64')::bytea, "
        "$2, 'aes-cbc/pad:pkcs'), 'base64') AS value"
    >>,
    case elib_pg:query(Sql, [Val, config_ds:env(postgre_aes_key)]) of
        {ok, [#{<<"value">> := Cipher}]} when is_binary(Cipher) -> {ok, Cipher};
        {error, _} = Error -> Error;
        _Other -> {error, invalid_encryption_result}
    end.

do_aes_encrypt(Key, Val) ->
    case encrypt_config_value(Val) of
        {ok, Cipher} ->
            case elib_pg:update(<<"config">>, #{<<"value">> => Cipher}, <<"key = $1">>, [Key]) of
                {ok, Count} when Count > 0 ->
                    _ = invalidate_policy_values(Key),
                    ok = imboy_cache:invalidate(cache_key(Key)),
                    Cipher;
                {ok, 0} ->
                    {error, config_not_written};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

%% 辅助函数：递归获取嵌套值
%% Helper function with default value support
get_nested_value([], Value, _Def) ->
    Value;
get_nested_value([Key | Rest], ConfigList, Def) when is_list(ConfigList) ->
    case lists:keyfind(Key, 1, ConfigList) of
        false when Rest =:= [] ->
            Def;
        false ->
            Def;
        {_, Value} ->
            get_nested_value(Rest, Value, Def)
    end;
get_nested_value(_, _, Def) ->
    Def.
