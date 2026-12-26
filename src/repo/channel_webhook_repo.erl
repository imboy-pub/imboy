-module(channel_webhook_repo).
%%%
% channel_webhook_repo 是 channel_webhook repository 缩写
% 频道 incoming webhook 数据仓库层 / Channel incoming webhook repository
%%%

-export([tablename/0]).
-export([add/1]).
-export([add_tx/2]).
-export([find_by_token/1]).
-export([list_by_channel/1]).
-export([set_status/3]).
-export([set_status_tx/4]).
%% WH-02：token 摘要化与轮换
-export([find_by_digest/1, find_by_grace_digest/1]).
-export([rotate/5, touch_last_used/1]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取频道 webhook 表的表名
-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"channel_webhook">>).

%% @doc 新增 webhook（生成 TSID 主键）
-spec add(map()) -> {ok, integer()} | {error, term()}.
add(Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_webhook),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 事务内新增 webhook（归档写守卫同事务，DS 层 write_tx 调用）
-spec add_tx(any(), map()) -> {ok, integer()} | {error, term()}.
add_tx(Conn, Data) ->
    Tb = tablename(),
    Id = elib_tsid:generate(channel_webhook),
    Data2 = Data#{<<"id">> => Id},
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 按 token 查找 webhook（含停用行，状态判断在 Logic 层）。
%% 「无此行」与「查询失败」分开返回：存储故障原样上抛，不得折叠成空行——
%% 否则停库期 webhook 入站会被当成 token 失效（PG30 审计 D2）。
-spec find_by_token(binary()) -> {ok, map()} | not_found | {error, term()}.
find_by_token(Token) ->
    Sql = <<"SELECT * FROM ", (tablename())/binary, " WHERE token = $1 LIMIT 1">>,
    lookup(Sql, [Token]).

%% @private elib_pg:one/2 对零行返回 {ok, #{}}（缺省值），这里与真行、错误区分开。
lookup(Sql, Params) ->
    case elib_pg:one(Sql, Params) of
        {ok, Row} when is_map(Row), map_size(Row) > 0 -> {ok, Row};
        {ok, _} -> not_found;
        {error, _} = Error -> Error
    end.

%% @doc 查询频道的 webhook 列表
-spec list_by_channel(integer()) -> {ok, list(map())} | {error, any()}.
list_by_channel(ChannelId) ->
    Tb = tablename(),
    Sql = <<"SELECT * FROM ", Tb/binary, " WHERE channel_id = $1 ORDER BY id DESC">>,
    elib_pg:query(Sql, [ChannelId]).

%% @doc 更新 webhook 状态（按 id + channel_id 双条件，防跨频道操作）
-spec set_status(integer(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, any()}.
set_status(ChannelId, WebhookId, Status) ->
    Tb = tablename(),
    elib_pg:update(
        Tb,
        #{status => Status},
        <<"id = $1 AND channel_id = $2">>,
        [WebhookId, ChannelId]
    ).

%% @doc 事务内更新 webhook 状态（归档写守卫同事务）
-spec set_status_tx(any(), integer(), integer(), integer()) ->
    {ok, non_neg_integer()} | {error, any()}.
set_status_tx(Conn, ChannelId, WebhookId, Status) ->
    Tb = tablename(),
    {Sql, Params} =
        elib_pg_sql:update(
            Tb,
            #{status => Status},
            <<"id = $1 AND channel_id = $2">>,
            [WebhookId, ChannelId]
        ),
    elib_pg:execute_count(Conn, Sql, Params).

%% ===================================================================
%% WH-02：token 摘要化与轮换（PDT-01 webhook 契约 §3）
%% ===================================================================

%% @doc 按新 token 摘要精确查找（新 token 只存摘要）；返回约定同 find_by_token/1。
-spec find_by_digest(binary()) -> {ok, map()} | not_found | {error, term()}.
find_by_digest(Digest) ->
    Sql = <<"SELECT * FROM ", (tablename())/binary, " WHERE token_digest = $1 LIMIT 1">>,
    lookup(Sql, [Digest]).

%% @doc 按宽限摘要查找（rotate 后旧 token 的宽限窗）；返回约定同 find_by_token/1。
-spec find_by_grace_digest(binary()) -> {ok, map()} | not_found | {error, term()}.
find_by_grace_digest(Digest) ->
    Sql =
        <<"SELECT * FROM ", (tablename())/binary,
            " WHERE grace_digest = $1 AND grace_until > NOW() LIMIT 1">>,
    lookup(Sql, [Digest]).

%% @doc 轮换：新摘要生效，旧摘要进宽限窗（grace_until 后稳定 404）。
%% GraceUntil 须为 RFC3339 binary（本仓 timestamptz 编解码器 elib_dt.rfc3339 形态），
%% undefined/null 表示无宽限。
-spec rotate(epgsql:connection(), integer(), integer(), {binary(), binary()}, binary() | undefined) ->
    {ok, non_neg_integer()} | {error, term()}.
rotate(Conn, ChannelId, WebhookId, {NewDigest, NewPrefix}, GraceUntil) ->
    Tb = tablename(),
    GraceParam =
        case GraceUntil of
            undefined -> null;
            B when is_binary(B) -> B
        end,
    %% PostgreSQL evaluates both assignments against the same locked row.
    elib_pg:execute_count(
        Conn,
        <<"UPDATE ", Tb/binary,
            " SET token_digest = $3, token_prefix = $4,"
            " grace_digest = token_digest, grace_until = $5, updated_at = NOW()"
            " WHERE id = $1 AND channel_id = $2 AND status = 1">>,
        [WebhookId, ChannelId, NewDigest, NewPrefix, GraceParam]
    ).

%% @doc 更新最近使用时间（best-effort）。
-spec touch_last_used(integer()) -> ok.
touch_last_used(WebhookId) ->
    Tb = tablename(),
    _ = elib_pg:execute(
        <<"UPDATE ", Tb/binary, " SET last_used_at = NOW() WHERE id = $1">>,
        [WebhookId]
    ),
    ok.
