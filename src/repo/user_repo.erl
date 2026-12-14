-module(user_repo).
%%%
% user_repo 是 user repository 缩写
% 用户数据仓库层，提供用户数据的基础数据库操作
%%%

-include("log.hrl").
-include("common.hrl").

-export([tablename/0]).
-export([count/0]).
-export([save/1, update/2, delete/1]).
-export([create/1, find_by_uid/1]).
-export([create_tx/2, update_tx/3, lookup_tx/4]).
-export([locked_status_tx/2]).
-export([page/2, page/4]).

-export([
    find_by_email/2,
    find_by_mobile/2,
    find_by_account/2
]).
-export([find_by_id/1, find_by_id/2]).
-export([list_by_ids/2]).
-export([lookup/3]).

-export([update_friends_last_seen_at/2]).
-export([update_moderated_field/4, update_region_selection/3]).
-export([may_exist/1]).

%% ===================================================================
%% API functions
%% ===================================================================

%% @doc 获取用户表的表名
%% @return 返回用户表的完整表名
-spec tablename() -> binary().
%% "user" 是 PostgreSQL 保留字：必须带引号。不带引号的 public.user 在
%% to_regclass/DELETE 解析为 current_user 特殊标识符——曾致注销清理
%% 静默跳过用户主行删除（2026-09-05 D-03 编排器联调实证）。
tablename() ->
    <<"public.\"user\"">>.

update_moderated_field(Uid, Field, Value, Expected) when
    Field =:= <<"nickname">>;
    Field =:= <<"sign">>;
    Field =:= <<"profession">>;
    Field =:= <<"school">>;
    Field =:= <<"interests">>
->
    Version = maps:get(
        next_version, Expected, binary:encode_hex(crypto:strong_rand_bytes(16), lowercase)
    ),
    {Where, Values} =
        case Expected of
            #{content := Old, version := Previous} ->
                {
                    <<" AND ", Field/binary,
                        " IS NOT DISTINCT FROM $5 "
                        "AND COALESCE(moderation_versions->>$2, '') = $6">>,
                    [Old, Previous]
                };
            #{content := Old} ->
                {<<" AND ", Field/binary, " IS NOT DISTINCT FROM $5">>, [Old]};
            _ ->
                {<<>>, []}
        end,
    Sql =
        <<"UPDATE ", (tablename())/binary, " SET ", Field/binary,
            " = $3, "
            "moderation_versions = jsonb_set(moderation_versions, ARRAY[$2::text], to_jsonb($4::text), true) "
            "WHERE id = $1", Where/binary>>,
    elib_pg:execute_count(Sql, [Uid, Field, Value, Version | Values]);
update_moderated_field(_, _, _, _) ->
    {error, unsupported_field}.

%% @doc 统计用户总数（License 规模 gate 用）。查询失败返回 0（由上层 fail-open）。
-spec count() -> integer().
count() ->
    Tb = tablename(),
    case elib_pg:query(<<"SELECT COUNT(*) FROM ", Tb/binary>>, []) of
        {ok, [#{<<"count">> := N}]} when is_integer(N) -> N;
        _ -> 0
    end.

%% @doc 分页查询用户
-spec page(integer(), integer()) -> {ok, map()} | {error, any()}.
page(Page, Size) ->
    page(Page, Size, #{}, <<"created_at DESC">>).

%% @doc 分页查询用户（带条件）
-spec page(integer(), integer(), map(), binary()) -> {ok, map()} | {error, any()}.
page(Page, Size, Where, OrderBy) ->
    Tb = tablename(),
    Column = <<
        "id,account,nickname,COALESCE(NULLIF(mobile, ''), account) AS mobile,"
        "email,avatar,gender,region,sign,status,created_at"
    >>,
    %% page_with_total 守卫强制 Page/Size > 0，而本函数边界收的是未验证整数
    elib_pg:page_with_total(Tb, Column, Where, OrderBy, max(1, Page), max(1, Size)).

%% @doc 兼容旧接口：创建用户
%% @return {ok, UserId} 创建成功返回真实用户 id | {error, Reason}
-spec create(map()) -> {ok, integer()} | {error, term()}.
create(Data0) ->
    Data = normalize_legacy_create_data(Data0),
    save(Data).

%% @doc 事务内创建用户行（DS 层 with_tx Fun(Conn) 内调用，TX-01）
%% 与 create/1 的两个关键差异：
%%   1. 显式传入的 id（>0）会被尊重——bot/agent/webhook 编排需要同一 id 贯穿
%%      user 行、account_type 标记与元数据表绑定（id 必须来自 user 命名空间
%%      生成器，见 bot_ds 注释：独立生成器同毫秒可与 user 生成器产出相同值
%%      → user.id 主键冲突）；
%%   2. 返回真实落库的 id——save/1 强制剔除调用方 id 再自生成且 create/1 丢弃
%%      返回值，DS 持有的 Uid 与实际行 id 脱钩（account_type 打不到行、元数据
%%      绑定到不存在的 user id，概率性静默损坏，真库实测复现）。
%%   双 key 防御沿用 save/1 的修复：剔除 atom id / binary <<"id">> 后只注入
%%   binary <<"id">>，杜绝 "id" 列重复（PG 42701）。
-spec create_tx(any(), map()) -> {ok, integer()} | {error, term()}.
create_tx(Conn, Data0) ->
    Data = normalize_legacy_create_data(Data0),
    Id =
        case maps:get(id, Data, 0) of
            N when is_integer(N), N > 0 -> N;
            _ -> elib_tsid:generate(user)
        end,
    Data1 = maps:remove(id, maps:remove(<<"id">>, Data)),
    Data2 = Data1#{<<"id">> => Id},
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 事务内更新用户（DS 层 with_tx Fun(Conn) 内调用，TX-01）
-spec update_tx(any(), pos_integer(), map()) -> {ok, non_neg_integer()} | {error, term()}.
update_tx(Conn, Id, Data) ->
    case changes_account_authority(Data) of
        true -> ok = msg_journal_enterprise_account_revision:prepare_change_tx(Conn, Id);
        false -> ok
    end,
    %% 写 status 时账号行已被上面的 prepare 锁住：先读这份 UPDATE 要替换的状态。
    Status = requested_status(Data),
    Previous =
        case Status of
            undefined ->
                undefined;
            _ ->
                case locked_status_tx(Conn, Id) of
                    {ok, PreviousStatus} -> PreviousStatus;
                    {error, not_found} -> undefined;
                    {error, Reason} -> elib_pg:abort({abort_tx, Reason})
                end
        end,
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:update(Tb, Data, <<"id = $1">>, [Id]),
    Result = elib_pg:execute_count(Conn, Sql, Params),
    case Result of
        {ok, 1} -> ok = account_fence_tx(Id, Status, Previous);
        _ -> ok
    end,
    Result.

%% 账号状态与 Journal 租约围栏在同一个事务里、同一把行锁之下一起变：
%% 禁用（0）或注销（-1）把围栏落成 revoked 并一直保持；解封（把 0 或 -1 写成正数）
%% 是唯一把它恢复成 active 的迁移。围栏在提交之前落地，落不下就回滚整个事务
%% （见 msg_journal_lease_revoke）。其余状态写入不动围栏。
account_fence_tx(Id, Status, _Previous) when is_integer(Status), Status =< 0 ->
    ok = msg_journal_lease_revoke:revoke_user_tx(Id);
account_fence_tx(Id, Status, Previous) when
    is_integer(Status), Status > 0, is_integer(Previous), Previous =< 0
->
    ok = msg_journal_lease_revoke:release_user_tx(Id);
account_fence_tx(_Id, _Status, _Previous) ->
    ok.

requested_status(Data) ->
    case maps:get(status, Data, maps:get(<<"status">>, Data, undefined)) of
        Status when is_integer(Status) -> Status;
        _ -> undefined
    end.

%% @doc 事务内：账号行锁（FOR SHARE）之下读当前状态。写状态的事务持的是
%% FOR NO KEY UPDATE，与它互斥，所以读到的一定是已提交的或本事务自己的最新值。
%% 行不存在或 status 非整数时返回 {error, not_found}。
-spec locked_status_tx(any(), pos_integer()) -> {ok, integer()} | {error, not_found | term()}.
locked_status_tx(Conn, Id) ->
    Sql = <<"SELECT status FROM ", (tablename())/binary, " WHERE id = $1 FOR SHARE">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [#{<<"status">> := Status}]} when is_integer(Status) -> {ok, Status};
        {ok, [_]} -> {error, not_found};
        {ok, []} -> {error, not_found};
        {error, Reason} -> {error, Reason}
    end.

%% @doc 兼容旧接口：按 uid 查询用户（排除 password 列）
%% 注意：user 表自 00000001_foundation 起就没有 updated_at 列，此处列清单
%% 不得引用它——PG 42703 会被 find_by_id 的 value_or_empty 吞成空 map，
%% 对外表现为 {error, not_found}，极难排查。
-spec find_by_uid(integer() | binary()) -> {ok, map()} | {error, term()}.
find_by_uid(Uid) ->
    case
        find_by_id(
            ec_cnv:to_integer(Uid),
            <<
                "id,account,nickname,avatar,background,sign,gender,region,birthday,profession,school,interests,"
                "account_type,status,created_at"
            >>
        )
    of
        #{} = Row when map_size(Row) > 0 ->
            {ok, Row};
        #{} ->
            {error, not_found}
    end.

%% @doc 根据邮箱查找用户
%% @param Email 用户邮箱地址
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return map() 用户信息，未找到时返回空map
%% @example user_repo:find_by_email(<<"100000@imboy.pub">>,
%% <<"id,account,mobile,password,nickname,avatar,gender,region,sign">>).
-spec find_by_email(binary(), binary()) -> map().
find_by_email(Email, Column) ->
    elib_pg_sql:value_or_empty(lookup(email, Email, Column)).

%% @doc 根据手机号查找用户
%% @param Mobile 用户手机号码，支持binary或string类型
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return map() 用户信息，未找到时返回空map
%% @example user_repo:find_by_mobile(<<"13692177080">>, <<"*">>).
%% @example user_repo:find_by_mobile("13692177080", <<"*">>).
-spec find_by_mobile(binary() | string(), binary()) -> map().
find_by_mobile(Mobile, Column) when is_binary(Mobile); is_list(Mobile) ->
    elib_pg_sql:value_or_empty(lookup(mobile, Mobile, Column)).

%% @doc 根据用户账号查找用户
%% @param Account 用户账号（字符串或binary类型）
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return map() 用户信息，未找到时返回空map
%% @example user_repo:find_by_account("550138", <<"id,account,mobile,password,nickname,avatar,gender,region,sign">>).
-spec find_by_account(binary() | string(), binary()) -> map().
find_by_account(Account, Column) ->
    elib_pg_sql:value_or_empty(lookup(account, Account, Column)).

%% @doc 根据用户ID查找用户基本信息（使用默认列）
%% @param Uid 用户ID
%% @return map() 用户信息，未找到时返回空map
-spec find_by_id(integer()) -> map().
find_by_id(Uid) ->
    Column = <<"id,account,avatar,sign">>,
    find_by_id(Uid, Column).

%% @doc 根据用户ID查找用户（指定列）
%% @param Uid 用户ID
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return map() 用户信息，未找到时返回空map
-spec find_by_id(integer(), binary()) -> map().
find_by_id(Uid, Column) ->
    elib_pg_sql:value_or_empty(lookup(id, Uid, Column)).

%% 身份敏感路径必须区分查无与依赖故障；旧展示接口继续返回 map。
-spec lookup(id | account | email | mobile, term(), binary()) -> {ok, map()} | {error, term()}.
lookup(Field, Value, Column) when
    Field =:= id; Field =:= account; Field =:= email; Field =:= mobile
->
    Sql = select_sql(Field, Column),
    try
        elib_pg:one(Sql, [Value])
    catch
        Class:Reason ->
            ?ERROR_LOG([identity_lookup_failed, Class, Reason]),
            {error, {identity_lookup_failed, Class, Reason}}
    end.

%% 事务内身份查找：与 lookup/3 同语义，但绑定调用方事务连接——批处理/组合
%% 写路径（INT-57 provision）必须在同一快照与连接上判定，禁止绕事务走默认池
%% （默认池连接看不到本事务未提交写入，批内同人同号会误判）。
-spec lookup_tx(any(), id | account | email | mobile, term(), binary()) ->
    {ok, map()} | {error, not_found | term()}.
lookup_tx(Conn, Field, Value, Column) when
    Field =:= id; Field =:= account; Field =:= email; Field =:= mobile
->
    Sql = select_sql(Field, Column),
    case elib_pg:query(Conn, Sql, [Value]) of
        {ok, [Row]} ->
            {ok, Row};
        {ok, []} ->
            {error, not_found};
        {error, Reason} ->
            ?ERROR_LOG([identity_lookup_failed, tx, Reason]),
            {error, {identity_lookup_failed, Reason}}
    end.

select_sql(Field, Column) ->
    Tb = tablename(),
    <<"SELECT ", Column/binary, " FROM ", Tb/binary, " WHERE ",
        (atom_to_binary(Field, utf8))/binary, " = $1 LIMIT 1">>.

%% @doc 根据用户ID列表批量查询用户信息
%% @param Uids 用户ID列表，元素类型为integer或binary，不能为空列表
%% @param Column 要查询的列名，支持多个列用逗号分隔，或使用 "*" 查询所有列
%% @return {ok, Rows} 查询成功返回map列表 | {error, Reason} 查询失败
%% @throws function_clause 当 Uids 为空列表时
-spec list_by_ids(list(integer() | binary()), binary()) -> {ok, list(map())} | {error, term()}.
list_by_ids(Uids, Column) when length(Uids) > 0 ->
    Tb = tablename(),
    {Sql, Params} = elib_pg_sql:build_select(Tb, Column, #{id => {in, Uids}}, #{}),
    elib_pg:query(Sql, Params).

%% @doc 更新指定用户的所有好友关系中的最后在线时间
%% @param Uid 用户ID
%% @param Timestamp 要更新的时间戳（timestamptz格式）
%% @return ok
%% @details 该函数会更新用户作为from_user_id和to_user_id的所有好友关系记录
-spec update_friends_last_seen_at(integer(), binary()) -> ok.
update_friends_last_seen_at(Uid, Timestamp) ->
    % 更新我是from_user_id的记录
    _ = update_last_seen_at(<<"from_user_id">>, Uid, Timestamp),
    % 更新我是to_user_id的记录
    _ = update_last_seen_at(<<"to_user_id">>, Uid, Timestamp),
    ok.

%% @doc 检查用户是否存在（轻量级检查）
%% @param Uid 用户ID
%% @return true | false
%% @details 只查询 id 字段，避免加载不必要的字段
-spec may_exist(integer()) -> boolean().
may_exist(Uid) when is_integer(Uid), Uid > 0 ->
    Tb = tablename(),
    Sql = <<"SELECT id FROM ", Tb/binary, " WHERE id = $1 AND status >= 0 LIMIT 1">>,
    case elib_pg:query(Sql, [Uid]) of
        {ok, [_ | _]} -> true;
        _ -> false
    end;
may_exist(_) ->
    false.

%% @doc 保存新用户记录
%% @param Data 包含用户信息的map，必须包含mobile、password、account等必要字段
%% @return {ok, Count} 保存成功 | {error, Reason} 保存失败
%% @example user_repo:save(#{mobile => <<"13692177080">>, password => elib_password:generate(<<"admin888">>), account
%% => "13692177080A", status => 1, role_id => {1,3}, nickname => <<"大大大"/utf8>>, created_at => elib_dt:now()}).
-spec save(map()) -> {ok, integer()} | {error, term()}.
save(Data) ->
    Tb = tablename(),
    %% 尊重调用方显式传入的正整数 id（bot_ds/ai_agent_ds/channel_webhook_ds
    %% 建系统用户时均预选 uid，此前被静默丢弃 → 行落在随机 TSID 上，后续
    %% update(预选 uid) 更新 0 行却报成功，account_type 标记全部丢失）。
    %% 缺省/0 则服务端生成 TSID。无论哪条路径都先剔除 id/<<"id">> 两种 key：
    %% atom 与 binary key 在 map 中共存时 elib_pg_sql:insert/2 拼出重复
    %% "id" 列，PG 报 42701（真库集成测试实测复现）。
    RawId = maps:get(id, Data, maps:get(<<"id">>, Data, 0)),
    Id1 =
        try
            ec_cnv:to_integer(RawId)
        catch
            _:_ -> 0
        end,
    Data1 = maps:remove(id, maps:remove(<<"id">>, Data)),
    {Id, Data2} =
        case Id1 > 0 of
            true ->
                {Id1, Data1#{<<"id">> => Id1}};
            false ->
                IdGen = elib_tsid:generate(user),
                {IdGen, Data1#{<<"id">> => IdGen}}
        end,
    {Sql, Params} = elib_pg_sql:insert(Tb, Data2),
    case elib_pg:query(Sql, Params) of
        {ok, _Count} -> {ok, Id};
        {error, _} = Err -> Err
    end.

%% @doc 更新用户信息
%% @param Id 用户ID
%% @param Data 包含要更新字段的map
%% @return {ok, Count} 更新成功 | {error, Reason} 更新失败
%% @example user_repo:update(1, #{role_name => <<"修改后的角色名称"/utf8>>}).
-spec update(integer(), map()) -> {ok, non_neg_integer()} | {error, term()}.
update(Id, Data) ->
    case changes_account_authority(Data) of
        true -> elib_pg:with_tx(fun(Conn) -> update_tx(Conn, Id, Data) end);
        false -> elib_pg:update(tablename(), Data, <<"id = $1">>, [Id])
    end.

changes_account_authority(Data) ->
    maps:is_key(status, Data) orelse maps:is_key(<<"status">>, Data) orelse
        maps:is_key(account_type, Data) orelse maps:is_key(<<"account_type">>, Data).

%% The old string and its validated selection share one SQL statement.
-spec update_region_selection(pos_integer(), binary(), map()) ->
    {ok, non_neg_integer()} | {error, term()}.
update_region_selection(Uid, Region, Selection) ->
    Sql =
        <<"UPDATE ", (tablename())/binary,
            " SET region=$2,region_selection_legacy=$2,region_selection=$3::jsonb WHERE id=$1">>,
    elib_pg:execute_count(Sql, [Uid, Region, jsone:encode(Selection)]).

%% @doc 删除用户（软删除）
%% @param Id 用户ID
%% @return {ok, Count} 删除成功 | {error, Reason} 删除失败
%% @details 实际上是软删除，将用户状态更新为 -1
%% @example user_repo:delete(1).
-spec delete(pos_integer()) -> {ok, non_neg_integer()} | {error, term()}.
delete(Id) ->
    update(Id, #{status => -1}).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 更新指定字段为指定用户的好友关系记录的最后在线时间
%% @param Field 字段名 (from_user_id 或 to_user_id)
%% @param Uid 用户ID
%% @param Timestamp 要更新的时间戳
%% @return {ok, Count} | {error, Reason}
-spec update_last_seen_at(binary(), integer(), binary()) ->
    {ok, non_neg_integer()} | {error, term()}.
update_last_seen_at(Field, Uid, Timestamp) ->
    Tb = friend_repo:tablename(),
    Sql =
        <<"UPDATE ", Tb/binary,
            " SET last_seen_at = $1::timestamptz, updated_at = $2::timestamptz ", "WHERE ",
            Field/binary, " = $3 AND status = 1">>,
    elib_pg:execute_count(Sql, [Timestamp, elib_dt:now(), Uid]).

%% @doc 兼容旧测试数据结构（uid/name 等）并补齐非空字段默认值
%% 注意：本函数产出的是**固定键集**，不在其中的键会被静默丢弃。
%% 2026-09-20 补 `source` / `reg_ip` / `reg_cosv` 三个透传：
%%   - source：DB 有 DEFAULT ''，此前调用方传的 source 一律被吞，而姊妹路径
%%     user_ds:insert_and_get_id/1（不过本函数）却能落 source ⇒ 同表两条写
%%     路径语义不一致；
%%   - reg_ip / reg_cosv：此前**硬编码** 127.0.0.1 / perf-test（为内部机器人
%%     账号设的占位值），对外注册路径无法记录真实来源 IP。
%% 三者缺省值与改动前逐字节相同 ⇒ 既有调用方行为零变化。
-spec normalize_legacy_create_data(map()) -> map().
normalize_legacy_create_data(Data0) ->
    Id = pick_value(Data0, [id, <<"id">>, uid, <<"uid">>], 0),
    Nickname = pick_value(Data0, [nickname, <<"nickname">>], <<"">>),
    Account = pick_value(Data0, [account, <<"account">>], Nickname),
    Password = pick_value(Data0, [password, <<"password">>], <<"password123">>),
    Mobile = pick_value(Data0, [mobile, <<"mobile">>], <<>>),
    Email = pick_value(Data0, [email, <<"email">>], <<>>),
    Region = pick_value(Data0, [region, <<"region">>], <<>>),
    Avatar = pick_value(Data0, [avatar, <<"avatar">>], <<>>),
    Sign = pick_value(Data0, [sign, <<"sign">>], <<>>),
    Source = pick_value(Data0, [source, <<"source">>], <<>>),
    RegIp = pick_value(Data0, [reg_ip, <<"reg_ip">>], <<"127.0.0.1">>),
    RegCosv = pick_value(Data0, [reg_cosv, <<"reg_cosv">>], <<"perf-test">>),
    #{
        id => ec_cnv:to_integer(Id),
        nickname => ec_cnv:to_binary(Nickname),
        account => ec_cnv:to_binary(Account),
        password => ec_cnv:to_binary(Password),
        mobile => ec_cnv:to_binary(Mobile),
        email => ec_cnv:to_binary(Email),
        region => ec_cnv:to_binary(Region),
        avatar => ec_cnv:to_binary(Avatar),
        sign => ec_cnv:to_binary(Sign),
        source => ec_cnv:to_binary(Source),
        status => 1,
        created_at => elib_dt:now(),
        reg_ip => ec_cnv:to_binary(RegIp),
        reg_cosv => ec_cnv:to_binary(RegCosv)
    }.

-spec pick_value(map(), [atom() | binary()], term()) -> term().
pick_value(_Map, [], Default) ->
    Default;
pick_value(Map, [Key | Rest], Default) ->
    case maps:find(Key, Map) of
        {ok, Value} ->
            Value;
        error ->
            pick_value(Map, Rest, Default)
    end.
