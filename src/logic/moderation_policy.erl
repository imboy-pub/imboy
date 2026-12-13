-module(moderation_policy).
-compile([nowarn_deprecated_catch]).
%%%
%%% R-03：非 E2EE 公开内容（频道帖子/动态/资料文本面）的唯一审核 policy 入口。
%%% * 决定性关键词规则，无 AI provider；
%%% * severity=high 命中 → blocked（发布前直接拒绝，quarantine 语义）；
%%% * severity=medium/low 命中 → queued（先发后审：照常发布并写人工复核队列，
%%%   Admin reject 由 adm_moderation_logic 联动撤下内容，approve=误报放行）；
%%% * 词表读取失败 fail-open（放行 + ERROR LOG）：检查设施故障≠违规证据，
%%%   不应把公开内容发布面整体打挂；
%%% * E2EE 私信（C2C/C2G）路径绝不接入本模块——strict 模式下服务端只有
%%%   密文，举报面走 R-01 的客户端明文证据模型。
%%%

-export([inspect/2, inspect_snapshot/2]).
-export([enqueue/7, enqueue_channel_tx/7]).
-export([normalize_text/1]).

-include("log.hrl").

-define(WORDS_CACHE_TTL, 60).
-define(SURFACE_CHANNEL, <<"channel_message">>).
-define(SURFACE_MOMENT, <<"moment_post">>).
-define(SURFACE_PROFILE, <<"profile_field">>).

-type surface() ::
    channel_message | moment_post | profile_field | {profile_field, binary()}.
-type hit() :: #{word := binary(), severity := binary()}.

-export_type([surface/0, hit/0]).

%% @doc 审核判定：allow | {blocked, Hits} | {queued, Hits}。
%% 文本先归一化（小写 + 全角转半角 + 去零宽字符）再做包含匹配，
%% 词表侧同样归一化，防大小写/全角/零宽绕过。
-spec inspect(surface(), binary()) -> allow | {blocked, [hit()]} | {queued, [hit()]}.
inspect(_Surface, Text) when not is_binary(Text) ->
    allow;
inspect(_Surface, Text) ->
    case normalize_text(Text) of
        <<>> ->
            allow;
        Norm ->
            case cached_words() of
                {ok, Words} ->
                    decide(match_hits(Norm, Words, []));
                {error, Reason} ->
                    ?ERROR_LOG(["moderation_policy wordlist unavailable, fail-open: ", Reason]),
                    allow
            end
    end.

inspect_snapshot(_Surface, Fields) ->
    case cached_words() of
        {ok, Words} ->
            Results = [
                decide(match_hits(normalize_text(Text), Words, []))
             || {_, Text} <- Fields, is_binary(Text)
            ],
            Blocked = lists:append([Hits || {blocked, Hits} <- Results]),
            Reviewed = lists:append([Hits || {queued, Hits} <- Results]),
            Verdict =
                case {Blocked, Reviewed} of
                    {[], []} -> allow;
                    {[], Hits} -> {queued, Hits};
                    {Hits, _} -> {blocked, Hits ++ Reviewed}
                end,
            {Verdict, snapshot(Words, Verdict)};
        {error, _} ->
            {allow, unavailable}
    end.

snapshot(Words, Verdict) ->
    Rows = [
        {Word, Category, Severity}
     || #{<<"word">> := Word, <<"category">> := Category, <<"severity">> := Severity} <- Words,
        is_binary(Word),
        is_binary(Category),
        is_binary(Severity)
    ],
    case length(Rows) =:= length(Words) of
        true ->
            Decision =
                case Verdict of
                    allow -> allow;
                    {blocked, _} -> block;
                    {queued, _} -> review
                end,
            #{
                decision => Decision,
                base_rules_digest => textguard_base_digest:digest(Rows),
                normalization_id => <<"imboy-base-v1">>,
                semantics_id => <<"compat-v1">>
            };
        false ->
            unavailable
    end.

%% @doc 命中入队（先发后审复核行）。入队失败由调用方决定策略（发布面 fail-open）。
-spec enqueue(
    surface(), binary() | integer(), integer(), integer(), binary(), binary(), [hit()]
) -> ok | {error, term()}.
enqueue(Surface, MsgId, ToId, FromId, FromAccount, Content, Hits) ->
    try enqueue_row(Surface, MsgId, ToId, FromId, FromAccount, Content, Hits) of
        {ok, _} -> ok;
        _ -> enqueue_failed()
    catch
        _:_ -> enqueue_failed()
    end.

enqueue_failed() ->
    ?ERROR_LOG(["review_enqueue_failed"]),
    {error, review_enqueue_failed}.

-spec enqueue_channel_tx(pid(), pos_integer(), pos_integer(), pos_integer(), binary(), binary(), [
    map()
]) ->
    ok | {error, term()}.
enqueue_channel_tx(Conn, MsgId, ChannelId, Actor, Content, Version, Hits) ->
    case lists:all(fun valid_wal_hit/1, Hits) of
        true ->
            Bound = [Hit#{<<"content_version">> => Version} || Hit <- Hits],
            Query = fun(Sql, Params) -> elib_pg:query(Conn, Sql, Params) end,
            case
                enqueue_row(Query, channel_message, MsgId, ChannelId, Actor, <<>>, Content, Bound)
            of
                {ok, _} -> ok;
                {error, _} = Error -> Error
            end;
        false ->
            {error, invalid_channel_review_hits}
    end.

valid_wal_hit(#{<<"word">> := Word, <<"severity">> := Severity}) ->
    is_binary(Word) andalso Word =/= <<>> andalso
        (Severity =:= <<"medium">> orelse Severity =:= <<"low">>);
valid_wal_hit(_) ->
    false.

enqueue_row(Surface, MsgId, ToId, FromId, FromAccount, Content, Hits) ->
    enqueue_row(fun elib_pg:query/2, Surface, MsgId, ToId, FromId, FromAccount, Content, Hits).

enqueue_row(Query, Surface, MsgId, ToId, FromId, FromAccount, Content, Hits) ->
    Id = elib_tsid:generate(review_queue),
    HitWords = iolist_to_binary(lists:join(<<",">>, [hit_word(H) || H <- Hits])),
    {MsgType, ToType} = surface_types(Surface),
    Tb = review_table(),
    Sql =
        <<"INSERT INTO ", Tb/binary,
            " (id, msg_id, msg_type, content, from_id, from_account, to_id, to_type,"
            " hit_words, review_status, metadata)"
            " VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, 'pending', $10::jsonb)">>,
    Metadata = jsone:encode(#{
        schema_version => 1,
        hits => Hits,
        hit_words => [hit_word(H) || H <- Hits],
        content_version =>
            case Hits of
                [First | _] ->
                    maps:get(content_version, First, maps:get(<<"content_version">>, First, null));
                [] ->
                    null
            end,
        content_sha256 => binary:encode_hex(crypto:hash(sha256, Content), lowercase)
    }),
    Query(Sql, [
        Id,
        ec_cnv:to_binary(MsgId),
        MsgType,
        Content,
        FromId,
        FromAccount,
        ToId,
        ToType,
        HitWords,
        Metadata
    ]).

%% @doc 文本归一化：小写 + 全角 ASCII 变体（U+FF01..FF5E）转半角 + 去零宽字符。
-spec normalize_text(binary()) -> binary().
normalize_text(Text) when is_binary(Text) ->
    normalize_chars(string:lowercase(Text), <<>>);
normalize_text(Text) ->
    normalize_text(ec_cnv:to_binary(Text)).

%% ===================================================================
%% Internal
%% ===================================================================

decide([]) ->
    allow;
decide(Hits) ->
    case lists:any(fun(H) -> maps:get(severity, H) =:= <<"high">> end, Hits) of
        true -> {blocked, Hits};
        false -> {queued, Hits}
    end.

match_hits(_Norm, [], Acc) ->
    lists:reverse(Acc);
match_hits(Norm, [Word | Rest], Acc) ->
    W = normalize_text(word_bin(Word)),
    case W =/= <<>> andalso binary:match(Norm, W) =/= nomatch of
        true ->
            Hit = #{word => word_bin(Word), severity => severity_bin(Word)},
            match_hits(Norm, Rest, [Hit | Acc]);
        false ->
            match_hits(Norm, Rest, Acc)
    end.

cached_words() ->
    Fun = fun sensitive_word_repo:all/0,
    %% catch：缓存进程/ETS 不可用时（eunit 未 mock、imboy_cache flake）按词表
    %% 不可得处理 → 上层 fail-open，不炸发布面
    try imboy_cache:memo(Fun, {moderation_sensitive_words}, ?WORDS_CACHE_TTL) of
        {ok, Words} when is_list(Words) ->
            {ok, Words};
        Other ->
            {error, Other}
    catch
        _:Other -> {error, Other}
    end.

word_bin(Word) when is_binary(Word) ->
    Word;
word_bin(#{<<"word">> := W}) when is_binary(W) ->
    W;
word_bin(_) ->
    <<>>.

severity_bin(#{<<"severity">> := S}) when is_binary(S) ->
    case S of
        <<"high">> -> <<"high">>;
        <<"low">> -> <<"low">>;
        _ -> <<"medium">>
    end;
severity_bin(_) ->
    <<"medium">>.

hit_word(#{<<"word">> := Word}) -> Word;
hit_word(H) -> maps:get(word, H).

surface_types(channel_message) ->
    {?SURFACE_CHANNEL, <<"channel">>};
surface_types(moment_post) ->
    {?SURFACE_MOMENT, <<"moment">>};
%% R-03.1：profile 面以 {profile_field, FieldBin} 形态入队，字段名编码进
%% msg_type（如 <<"profile_field:sign">>），供 Admin reject 联动定位要清空的
%% 资料字段；to_type 统一 <<"profile">>。
surface_types({profile_field, FieldBin}) when is_binary(FieldBin), FieldBin =/= <<>> ->
    {<<?SURFACE_PROFILE/binary, ":", FieldBin/binary>>, <<"profile">>};
surface_types(profile_field) ->
    {?SURFACE_PROFILE, <<"profile">>}.

review_table() ->
    elib_pg_sql:public_tablename(<<"review_queue">>).

%% 全角 ASCII 变体与零宽字符逐字符处理；文本量级为帖子/动态（KB 级），可接受。
normalize_chars(<<>>, Acc) ->
    Acc;
normalize_chars(<<U/utf8, Rest/binary>>, Acc) when U >= 16#FF01, U =< 16#FF5E ->
    normalize_chars(Rest, <<Acc/binary, (U - 16#FEE0)/utf8>>);
normalize_chars(<<U/utf8, Rest/binary>>, Acc) when
    U =:= 16#200B; U =:= 16#200C; U =:= 16#200D; U =:= 16#FEFF
->
    normalize_chars(Rest, Acc);
normalize_chars(<<C/utf8, Rest/binary>>, Acc) ->
    normalize_chars(Rest, <<Acc/binary, C/utf8>>);
%% 非 UTF-8 尾部（损坏字节）直接丢弃，不因编码损坏放过检查
normalize_chars(<<_, Rest/binary>>, Acc) ->
    normalize_chars(Rest, Acc).
