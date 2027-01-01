-module(attachment_repo).
%%% attachment 存储库模块（repository）

%% @doc 获取附件表名
-export([tablename/0]).

%% @doc 保存附件信息（逐条 upsert，ON CONFLICT 递增引用次数），参数见 -spec。
-export([save/4, confirmation_row_tx/2, confirm_if_absent_tx/4]).
-export([bind_reference_lock_tx/2, refresh_gc_verified_tx/2]).

%% @doc 查询附件统计信息（管理后台用）
-export([stats/0]).

%% @doc 分页查询附件列表（管理后台用；Opts #{mime_type, keyword}）
-export([page/3]).

%% @doc 更新附件状态（禁用/启用/软删除）：1=正常 0=禁用 -1=软删除
-export([update_status/2]).

%% @doc 发帖事务上绑定作者未绑定 moment 附件；部分命中即报错（调用方回滚）。
-export([bind_moment_scope_ref/4]).

%% @doc 孤儿附件统计（预览用）
-export([orphan_stats/1]).

%% @doc 获取孤儿附件列表（供物理删除）
-export([orphan_list_for_delete/1, delete_orphan_tx/3]).
%% W4-01 入口收口：metadata 域删除意图（fn_v5_intent_ordinary_delete 包装）
-export([intent_ordinary_delete_tx/3, intent_ordinary_delete/2, orphan_path_tx/3]).
-export([intent_purged_delete_tx/3]).

%% @doc 物理删除数据库行（S3 删除成功后调用）
-export([hard_delete_by_ids/1]).

%% @doc 根据 object_key(path) 和上传者 uid 查找附件（用于归属校验）
-export([find_by_path_and_uid/2]).

%% @doc 根据 object_key(path) 查找附件（不带 uid，读鉴权按 scope 在 logic 层判定）
-export([find_by_path/1, find_by_path_for_update_tx/2]).
%% @doc 只读附件创建时间（毫秒），供组织单聊附件可见起点比较
-export([find_created_at_ms/1]).
-export([verify_direct_winner_tx/2]).

-export([find_path_by_id/1]).
-export([find_path_by_group_file/2]).

%% @doc 单 statement 校验群附件的当前世代边界。
-export([authorize_group_access/2, group_view_projection_state/4]).
-export([authorize_channel_scope/2, channel_scope_access_sql/0]).
-export([authorize_group_scope/2]).
-export([
    lock_upload_organization_tx/3,
    authorize_upload_scope_tx/4,
    authorize_upload_scope_tx_retryable/4
]).
%% 真库回归直接执行生产 SQL，避免用 mock/字符串包含断言替代 PostgreSQL 语义。
-export([group_access_sql/1, group_view_projection_sql/1]).

-include_lib("eunit/include/eunit.hrl").
-include("log.hrl").
-include_lib("kernel/include/logger.hrl").
-include_lib("epgsql/include/epgsql.hrl").

%% image mime 归一已知别名（修复前 image/jpeg 被重写成 image/jpg）
-ifdef(TEST).
-export([normalize_image_mime/1]).
%% T06：隔离库直连验证 orphan_predicate 行为（绕过 eunit 池；仅测试构建导出）
-export([orphan_predicate/0]).
-endif.
-include("common.hrl").

%% ===================================================================
%% API
%% ===================================================================

-spec tablename() -> binary().
tablename() ->
    elib_pg_sql:public_tablename(<<"attachment">>).

%%% 保存附件，不存在就新增，存在就递增引用次数
-spec save(epgsql:connection() | pid(), binary(), integer() | binary(), [map()]) -> ok.
save(_Conn, _CreatedAt, _Uid, []) ->
    ok;
save(Conn, CreatedAt, Uid, [Attach | Tail]) ->
    %% 双读兼容：优先新键 file_hash256，回退旧键 md5（过渡期）
    Md5 = maps:get(<<"file_hash256">>, Attach, maps:get(<<"md5">>, Attach, <<>>)),
    MimeType = maps:get(<<"mime_type">>, Attach),
    Name = maps:get(<<"name">>, Attach),
    Path = maps:get(<<"path">>, Attach),
    Url = maps:get(<<"url">>, Attach),
    Size = maps:get(<<"size">>, Attach),
    %% 读鉴权范围与绑定实体（缺省 private/NULL，兼容历史调用）
    Scope = maps:get(<<"scope">>, Attach, <<"private">>),
    ScopeRef = maps:get(<<"scope_ref">>, Attach, null),
    %% E2EE-061 密文判别位（迁移 000050）：null = 明文对象。
    %% 缺省 null 保证历史调用方（收藏、转发等不经 confirm 的写入）语义不变。
    Cipher = maps:get(<<"cipher">>, Attach, null),
    AnchorMsgId = maps:get(<<"anchor_msg_id">>, Attach, null),
    GroupFileId = maps:get(<<"group_file_id">>, Attach, null),
    Ext = filename:extension(Path),

    Ext2 = ec_cnv:to_binary(Ext),
    Size2 = ec_cnv:to_integer(Size),
    Path2 = ec_cnv:to_binary(Path),
    Attach2 = jsone:encode(Attach),

    %% image/* mime 归一化仅处理已知别名（jpg→jpeg 等）；历史逻辑用扩展名
    %% 重写标准子类型会产生非法 MIME（image/jpg），标准值原样落库，历史数据不动。
    MimeType2 = normalize_image_mime(MimeType),

    % ON CONFLICT 键用 path(object_key) 非 md5：object_key 每次上传天然唯一，
    % 仅 confirm 重试/同附件收藏命中 → DO UPDATE 递增 referer（幂等）。md5 只作
    % 完整性参考（旧 md5 唯一约束会把 path/scope 锁死成首条，见迁移 000015）。
    OnConflictUpdate = <<
        "ON CONFLICT (path) DO UPDATE SET "
        "last_referer_user_id = EXCLUDED.last_referer_user_id, "
        "last_referer_at = EXCLUDED.last_referer_at, "
        "updated_at = EXCLUDED.updated_at, "
        "referer_time = public.attachment.referer_time + 1"
    >>,
    % <<"(,,,,,,,,,,,,updated_at,created_at,status)">>,
    NewAttach = #{
        <<"file_hash256">> => Md5,
        <<"mime_type">> => MimeType2,
        <<"ext">> => Ext2,
        <<"name">> => Name,
        <<"path">> => Path2,
        <<"url">> => Url,
        <<"size">> => Size2,
        <<"info">> => Attach2,
        % 初始引用次数
        <<"referer_time">> => 1,
        <<"last_referer_user_id">> => Uid,
        <<"last_referer_at">> => CreatedAt,
        <<"creator_user_id">> => Uid,
        <<"scope">> => Scope,
        <<"scope_ref">> => ScopeRef,
        <<"cipher">> => Cipher,
        <<"anchor_msg_id">> => AnchorMsgId,
        <<"group_file_id">> => GroupFileId,
        <<"updated_at">> => CreatedAt,
        <<"created_at">> => CreatedAt,
        <<"status">> => 1
    },

    % 预生成 TSID
    AttId = elib_tsid:generate(attachment),
    NewAttach2 = maps:merge(NewAttach#{<<"id">> => AttId}, storage_columns(Attach)),
    {Sql, Params} = elib_pg_sql:insert(tablename(), NewAttach2),
    FullSql = [Sql, <<" ">>, OnConflictUpdate],
    case elib_pg:execute(Conn, FullSql, Params) of
        {ok, _Count} -> save(Conn, CreatedAt, Uid, Tail);
        {error, Reason} -> throw({abort_tx, {attachment_save_failed, Reason}})
    end.

%% Callers hold the existing workspace qualification lock before first-confirm detection.
-spec confirmation_row_tx(any(), binary()) -> {ok, map() | not_found} | {error, term()}.
confirmation_row_tx(Conn, ObjectKey) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT id, scope, scope_ref, creator_user_id, cipher FROM public.attachment WHERE path=$1 FOR UPDATE">>,
            [ObjectKey]
        )
    of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {ok, not_found};
        {error, _} = Error -> Error
    end.

%% Public facade retained for all existing callers; implementation owns reference qualification.
-spec bind_reference_lock_tx(any(), binary()) -> ok | {error, tombstone | term()}.
bind_reference_lock_tx(Conn, Path) ->
    attachment_reference_guard_repo:bind_reference_lock_tx(Conn, Path).
-spec refresh_gc_verified_tx(any(), binary()) -> {ok, boolean()} | {error, term()}.
refresh_gc_verified_tx(Conn, Path) ->
    attachment_reference_guard_repo:refresh_gc_verified_tx(Conn, Path).

%% W2-02 confirm 幂等：insert-if-absent 不递增 referer；命中既有行复用原 id
%% 返回 First=false，调用方对照 confirmation_row_tx 复核 scope/cipher 冲突。
-spec confirm_if_absent_tx(any(), binary(), integer() | binary(), map()) ->
    {ok, Id :: integer() | binary(), First :: boolean()} | {error, term()}.
confirm_if_absent_tx(Conn, CreatedAt, Uid, Attach) ->
    Md5 = maps:get(<<"file_hash256">>, Attach, maps:get(<<"md5">>, Attach, <<>>)),
    Path2 = ec_cnv:to_binary(maps:get(<<"path">>, Attach)),
    Attach2 = build_confirm_row(CreatedAt, Uid, Attach, Md5),
    {Sql, Params} = elib_pg_sql:insert(tablename(), Attach2),
    case elib_pg:query(Conn, [Sql, <<" ON CONFLICT (path) DO NOTHING RETURNING id">>], Params) of
        {ok, [#{<<"id">> := Id}]} ->
            {ok, Id, true};
        {ok, []} ->
            case confirmation_row_tx(Conn, Path2) of
                {ok, #{<<"id">> := Id2}} -> {ok, Id2, false};
                {ok, not_found} -> {error, confirm_row_vanished};
                {error, _} = Error -> Error
            end;
        {error, _} = Error ->
            Error
    end.

%% confirm 行构造：与 save/4 同列集（confirm 重放与首确认写同一形状），
%% mime 归一化/双读兼容/TSID 预生成语义一致，仅 ON CONFLICT 行为不同。
build_confirm_row(CreatedAt, Uid, Attach, Md5) ->
    MimeType = maps:get(<<"mime_type">>, Attach),
    Path = maps:get(<<"path">>, Attach),
    Ext2 = ec_cnv:to_binary(filename:extension(Path)),
    maps:merge(
        #{
            <<"file_hash256">> => Md5,
            <<"mime_type">> => normalize_image_mime(MimeType),
            <<"ext">> => Ext2,
            <<"name">> => maps:get(<<"name">>, Attach),
            <<"path">> => Path,
            <<"url">> => maps:get(<<"url">>, Attach),
            <<"size">> => ec_cnv:to_integer(maps:get(<<"size">>, Attach)),
            <<"info">> => jsone:encode(Attach),
            <<"referer_time">> => 1,
            <<"last_referer_user_id">> => Uid,
            <<"last_referer_at">> => CreatedAt,
            <<"creator_user_id">> => Uid,
            <<"scope">> => maps:get(<<"scope">>, Attach, <<"private">>),
            <<"scope_ref">> => maps:get(<<"scope_ref">>, Attach, null),
            <<"cipher">> => maps:get(<<"cipher">>, Attach, null),
            <<"anchor_msg_id">> => maps:get(<<"anchor_msg_id">>, Attach, null),
            <<"group_file_id">> => maps:get(<<"group_file_id">>, Attach, null),
            <<"updated_at">> => CreatedAt,
            <<"created_at">> => CreatedAt,
            <<"status">> => 1,
            <<"id">> => elib_tsid:generate(attachment)
        },
        storage_columns(Attach)
    ).

%% 仅复制调用方已冻结的位置，缺失保留 NULL；direct-v1 追加 storage_physical_key。
storage_columns(Attach) ->
    maps:from_list([
        {K, maps:get(K, Attach, null)}
     || K <- [
            <<"storage_driver">>,
            <<"storage_namespace">>,
            <<"storage_container">>,
            <<"storage_locator_sha256">>,
            <<"storage_physical_key">>
        ]
    ]).

%% --- Admin Query Functions ---

%% @doc 附件统计聚合：总数/总大小/各类型计数/今日上传。
-spec stats() -> map().
stats() ->
    Tb = tablename(),
    Sql = <<
        "SELECT "
        "  COUNT(*) AS total_files, "
        "  COALESCE(SUM(size), 0) AS total_size, "
        "  COUNT(*) FILTER (WHERE mime_type LIKE 'image/%') AS image_count, "
        "  COUNT(*) FILTER (WHERE mime_type LIKE 'video/%') AS video_count, "
        "  COUNT(*) FILTER (WHERE mime_type LIKE '%pdf%' OR mime_type LIKE 'text/%' "
        "    OR mime_type LIKE 'application/msword%' OR mime_type LIKE 'application/vnd%') AS document_count, "
        "  COUNT(*) FILTER (WHERE mime_type NOT LIKE 'image/%' AND mime_type NOT LIKE 'video/%' "
        "    AND mime_type NOT LIKE '%pdf%' AND mime_type NOT LIKE 'text/%' "
        "    AND mime_type NOT LIKE 'application/msword%' AND mime_type NOT LIKE 'application/vnd%') AS other_count, "
        "  COUNT(*) FILTER (WHERE created_at >= CURRENT_DATE) AS today_uploads, "
        "  COALESCE(SUM(size) FILTER (WHERE created_at >= CURRENT_DATE), 0) AS today_size "
        "FROM "
    >>,
    FullSql = [Sql, Tb, <<" WHERE status = 1">>],
    case elib_pg:one(FullSql, []) of
        {ok, Row} -> Row;
        _ -> #{}
    end.

%% @doc 分页查询附件列表（Page 从 1 起；Opts 含 status 筛选，默认只查 status=1）。
-spec page(pos_integer(), pos_integer(), map()) -> {ok, map()} | {error, term()}.
page(Page, Size, Opts) ->
    Tb = tablename(),
    Offset = (Page - 1) * Size,
    MimeType = maps:get(mime_type, Opts, undefined),
    Keyword = maps:get(keyword, Opts, undefined),

    {WhereExtra, FilterParams} = build_filter(MimeType, Keyword),
    BaseWhere = [status_where(maps:get(status, Opts, <<"1">>)), WhereExtra],

    CountSql = [<<"SELECT COUNT(*) AS count FROM ">>, Tb, BaseWhere],
    Total =
        case elib_pg:one(CountSql, FilterParams) of
            {ok, #{<<"count">> := C}} -> C;
            _ -> 0
        end,

    ParamN = length(FilterParams),
    LimitN = ParamN + 1,
    OffsetN = ParamN + 2,
    LimitRef = <<"$", (integer_to_binary(LimitN))/binary>>,
    OffsetRef = <<"$", (integer_to_binary(OffsetN))/binary>>,

    DataSql = [
        <<
            "SELECT id, file_hash256, mime_type, name, path, url, size, referer_time, status, created_at,"
            " lifecycle_state, "
        >>,
        <<"COALESCE((SELECT q.job_state FROM attachment_object_deletion q WHERE q.path=a.path ">>,
        <<"AND q.storage_driver=a.storage_driver AND q.storage_namespace=a.storage_namespace ">>,
        <<
            "AND q.storage_container=a.storage_container AND q.storage_locator_sha256=a.storage_locator_sha256),"
            " 'unknown') AS physical_state, "
        >>,
        <<"(SELECT q.last_error_code FROM attachment_object_deletion q WHERE q.path=a.path ">>,
        <<"AND q.storage_driver=a.storage_driver AND q.storage_namespace=a.storage_namespace ">>,
        <<
            "AND q.storage_container=a.storage_container AND q.storage_locator_sha256=a.storage_locator_sha256) AS "
            "deletion_block_reason FROM "
        >>,
        Tb,
        <<" a">>,
        BaseWhere,
        <<" ORDER BY created_at DESC LIMIT ">>,
        LimitRef,
        <<" OFFSET ">>,
        OffsetRef
    ],
    AllParams = FilterParams ++ [Size, Offset],

    Items =
        case elib_pg:query(DataSql, AllParams) of
            {ok, Rows} -> Rows;
            _ -> []
        end,

    TotalPage =
        case Total > 0 of
            true -> ((Total - 1) div Size) + 1;
            false -> 0
        end,

    {ok, #{
        <<"list">> => Items,
        <<"page">> => Page,
        <<"size">> => Size,
        <<"total">> => Total,
        <<"total_page">> => TotalPage
    }}.

%% @doc 状态 WHERE 片段（白名单字面量，无参数拼接）
-spec status_where(binary()) -> binary().
status_where(<<"all">>) -> <<" WHERE status >= -1">>;
status_where(<<"0">>) -> <<" WHERE status = 0">>;
status_where(<<"-1">>) -> <<" WHERE status = -1">>;
status_where(_) -> <<" WHERE status = 1">>.

%% @doc 构建动态 WHERE 条件
-spec build_filter(binary() | undefined, binary() | undefined) -> {iodata(), list()}.
build_filter(undefined, undefined) ->
    {<<>>, []};
build_filter(MimeType, undefined) when MimeType =/= undefined, MimeType =/= <<>> ->
    {<<" AND mime_type LIKE $1">>, [<<MimeType/binary, "%">>]};
build_filter(undefined, Keyword) when Keyword =/= undefined, Keyword =/= <<>> ->
    {<<" AND (name ILIKE $1 OR file_hash256 LIKE $1)">>, [<<"%", Keyword/binary, "%">>]};
build_filter(MimeType, Keyword) when
    MimeType =/= undefined,
    MimeType =/= <<>>,
    Keyword =/= undefined,
    Keyword =/= <<>>
->
    {<<" AND mime_type LIKE $1 AND (name ILIKE $2 OR file_hash256 LIKE $2)">>, [
        <<MimeType/binary, "%">>, <<"%", Keyword/binary, "%">>
    ]};
build_filter(_, _) ->
    {<<>>, []}.

%% --- Admin Write Functions ---

-spec update_status(integer() | binary(), integer()) -> ok | {error, term()}.
update_status(Id, Status) when Status =:= -1; Status =:= 0; Status =:= 1 ->
    Tb = tablename(),
    case
        elib_pg:with_physical_guard_retry_tx(fun(Conn) ->
            elib_pg:update(
                Conn,
                Tb,
                #{<<"status">> => Status, <<"updated_at">> => elib_dt:now()},
                <<"id = $1">>,
                [Id]
            )
        end)
    of
        {ok, _} -> ok;
        {error, Reason} -> {error, Reason}
    end.

-spec bind_moment_scope_ref(
    epgsql:connection() | pid(), integer(), [binary()], integer() | binary()
) -> ok | {error, term()}.
bind_moment_scope_ref(Conn, Uid, ObjectKeys, MomentId) when is_integer(Uid), Uid > 0 ->
    case ObjectKeys of
        [] ->
            ok;
        _ ->
            Tb = tablename(),
            %% Client-supplied object paths do not prove ownership. W3-01：首绑与
            %% intent/GC 同对象锁；墓碑（delete_intent/deleted）拒绝新增引用。
            Sql =
                <<"UPDATE ", Tb/binary, " SET scope_ref = $1, updated_at = $2 ",
                    "WHERE scope = 'moment' AND status = 1 AND scope_ref IS NULL AND path = ANY($3) ",
                    "AND creator_user_id = $4 AND lifecycle_state = 'live'">>,
            lists:foreach(
                fun(Key) ->
                    case bind_reference_lock_tx(Conn, Key) of
                        ok -> ok;
                        {error, Reason} -> throw({abort_tx, {reference_bind, Key, Reason}})
                    end
                end,
                ObjectKeys
            ),
            case
                elib_pg:execute(Conn, Sql, [
                    ec_cnv:to_binary(MomentId),
                    elib_dt:now(),
                    ObjectKeys,
                    Uid
                ])
            of
                {ok, Count} when Count =:= length(ObjectKeys) -> ok;
                {ok, _} -> {error, invalid_media_attachment};
                {error, Reason} -> {error, Reason}
            end
    end;
bind_moment_scope_ref(_, _, _, _) ->
    {error, invalid_user}.

orphan_predicate() -> attachment_reference_guard_repo:orphan_predicate().
-spec orphan_stats(map()) -> {ok, map()} | {error, term()}.
orphan_stats(Opts) -> attachment_reference_guard_repo:orphan_stats(Opts).
-spec orphan_list_for_delete(map()) -> {ok, [map()]} | {error, term()}.
orphan_list_for_delete(Opts) -> attachment_reference_guard_repo:orphan_list_for_delete(Opts).
-spec delete_orphan_tx(pid(), integer(), map()) -> {ok, [map()]} | {error, term()}.
delete_orphan_tx(Conn, Id, Opts) ->
    attachment_reference_guard_repo:delete_orphan_tx(Conn, Id, Opts).

%% W4-01 入口收口（02 §4/§5）：metadata 域删除意图（迁移 179 fn）。资格全在
%% fn 内锁后复核。23510=资格不满足；23505=tombstone；P0002=无 metadata 行。
-spec intent_ordinary_delete_tx(pid() | any(), binary(), binary()) ->
    ok | {error, intent_conflict | tombstone | not_found | term()}.
intent_ordinary_delete_tx(Conn, Path, Reason) ->
    %% Callers continue after known rejections; recover only this statement,
    %% retaining earlier writes and leaving unknown failures to abort the outer tx.
    case elib_pg:query(Conn, <<"SAVEPOINT attachment_ordinary_intent">>, []) of
        {ok, _} ->
            case
                elib_pg:query(Conn, <<"SELECT fn_v5_intent_ordinary_delete($1, $2)">>, [
                    Path, Reason
                ])
            of
                {ok, _} ->
                    release_ordinary_intent_savepoint(Conn, ok);
                {error, #error{code = <<"23510">>}} ->
                    recover_ordinary_intent_error(Conn, intent_conflict);
                {error, #error{code = <<"23505">>}} ->
                    recover_ordinary_intent_error(Conn, tombstone);
                {error, #error{code = <<"P0002">>}} ->
                    recover_ordinary_intent_error(Conn, not_found);
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

recover_ordinary_intent_error(Conn, Reason) ->
    case elib_pg:query(Conn, <<"ROLLBACK TO SAVEPOINT attachment_ordinary_intent">>, []) of
        {ok, _} -> release_ordinary_intent_savepoint(Conn, {error, Reason});
        {error, _} = Error -> Error
    end.

release_ordinary_intent_savepoint(Conn, Result) ->
    case elib_pg:query(Conn, <<"RELEASE SAVEPOINT attachment_ordinary_intent">>, []) of
        {ok, _} -> Result;
        {error, _} = Error -> Error
    end.

%% W4-01：EAR purge 专用意图（迁移 185）——EAR 治理终态（purged）即资格
%% 权威（密文企业附件的统一资格谓词恒 false）。仅同事务已置 purged 的
%% 行可发；23510=非 purged/非 live。
-spec intent_purged_delete_tx(pid() | any(), binary(), binary()) ->
    ok | {error, intent_conflict | tombstone | not_found | term()}.
intent_purged_delete_tx(Conn, Path, Reason) ->
    case elib_pg:query(Conn, <<"SELECT fn_v5_intent_purged_delete($1, $2)">>, [Path, Reason]) of
        {ok, _} -> ok;
        {error, #error{code = <<"23510">>}} -> {error, intent_conflict};
        {error, #error{code = <<"23505">>}} -> {error, tombstone};
        {error, #error{code = <<"P0002">>}} -> {error, not_found};
        {error, R} -> {error, R}
    end.

-spec intent_ordinary_delete(binary(), binary()) ->
    ok | {error, intent_conflict | tombstone | not_found | term()}.
intent_ordinary_delete(Path, Reason) ->
    elib_pg:with_physical_guard_retry_tx(fun(Conn) ->
        intent_ordinary_delete_tx(Conn, Path, Reason)
    end).

-spec orphan_path_tx(pid() | any(), integer(), map()) -> {ok, [map()]} | {error, term()}.
orphan_path_tx(Conn, Id, Opts) -> attachment_reference_guard_repo:orphan_path_tx(Conn, Id, Opts).

-spec hard_delete_by_ids([integer()]) -> ok | {error, term()}.
hard_delete_by_ids([]) ->
    ok;
hard_delete_by_ids(Ids) ->
    Tb = tablename(),
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [<<"$", (integer_to_binary(I))/binary>> || I <- lists:seq(1, length(Ids))]
        )
    ),
    Sql = [<<"DELETE FROM ">>, Tb, <<" WHERE id = ANY(ARRAY[">>, Placeholders, <<"]::bigint[])">>],
    case elib_pg:execute(Sql, Ids) of
        {ok, _} -> ok;
        {error, R} -> {error, R}
    end.

%% --- Ownership Verification ---

%% @doc 按 object_key(path)+uid 查附件，归属校验用。
-spec find_by_path_and_uid(binary(), integer()) -> {ok, map()} | {error, not_found | term()}.
find_by_path_and_uid(ObjectKey, Uid) ->
    Tb = tablename(),
    Sql =
        <<"SELECT id, path, creator_user_id FROM ", Tb/binary,
            " WHERE path = $1 AND creator_user_id = $2 AND status >= 0 LIMIT 1">>,
    query_one(Sql, [ObjectKey, Uid]).

%% @doc 按 object_key(path) 查附件元数据（读鉴权用，不带 uid——scope 归属由
%% logic 层裁决）。
-spec find_by_path(binary()) -> {ok, map()} | {error, not_found | term()}.
find_by_path(ObjectKey) ->
    Sql = [
        <<"SELECT ">>,
        metadata_columns(),
        <<", anchor_conv_seq, group_file_id FROM ">>,
        tablename(),
        <<" WHERE path = $1 AND status >= 0 LIMIT 1">>
    ],
    query_one(Sql, [ObjectKey]).

%% @doc Read-only created_at lookup used by org_dm attachment visibility checks.
-spec find_created_at_ms(binary()) -> {ok, integer()} | {error, not_found | term()}.
find_created_at_ms(Path) when is_binary(Path), byte_size(Path) > 0 ->
    Tb = tablename(),
    Sql =
        <<"SELECT floor(extract(epoch FROM created_at)*1000)::bigint AS ms FROM ", Tb/binary,
            " WHERE path = $1 AND status >= 0 LIMIT 1">>,
    case query_one(Sql, [Path]) of
        {ok, #{<<"ms">> := Ms}} when is_integer(Ms) -> {ok, Ms};
        {ok, _} -> {error, not_found};
        {error, _} = Error -> Error
    end;
find_created_at_ms(_) ->
    {error, not_found}.

%% Serialize public copying with lifecycle transitions on the attachment row.
find_by_path_for_update_tx(Conn, ObjectKey) ->
    Sql = [
        <<"SELECT ">>,
        metadata_columns(),
        <<" FROM public.attachment">>,
        <<" WHERE path=$1 AND status>=0 FOR UPDATE">>
    ],
    query_one(Conn, Sql, [ObjectKey]).

%% Bind only a confirmed direct-v1 attachment whose winner matches the stored identity.
-spec verify_direct_winner_tx(any(), binary()) -> ok | {error, term()}.
verify_direct_winner_tx(Conn, Key) ->
    Sql = <<
        "SELECT EXISTS (SELECT 1 FROM public.attachment a JOIN public.attach_pending p"
        " ON p.object_key=a.path AND p.confirmed_attachment_id=a.id"
        " JOIN public.attach_direct_attempt w ON w.object_key=a.path AND w.attempt_state='WINNER'"
        " WHERE a.path=$1 AND a.lifecycle_state='live' AND a.status>=0"
        " AND p.direct_state='CONFIRMED' AND p.session_state='confirmed'"
        " AND p.storage_driver=a.storage_driver AND p.storage_namespace=a.storage_namespace"
        " AND p.storage_container=a.storage_container AND p.storage_locator_sha256=a.storage_locator_sha256"
        " AND p.direct_expected->>'sha256'=a.file_hash256 AND p.direct_expected->>'size_bytes'=a.size::text"
        " AND p.direct_expected->>'mime'=a.mime_type"
        " AND w.target_key=a.storage_physical_key AND w.target_driver=a.storage_driver"
        " AND w.target_namespace=a.storage_namespace AND w.target_container=a.storage_container"
        " AND w.proof_sha256=a.file_hash256 AND w.proof_size=a.size) AS verified"
    >>,
    case elib_pg:query(Conn, Sql, [Key]) of
        {ok, [#{<<"verified">> := true}]} -> ok;
        {ok, _} -> {error, not_confirmed};
        {error, Reason} -> {error, Reason}
    end.

%% 仅采用已有群文件绑定；不从裸 URL 猜测附件归属。
-spec find_path_by_group_file(integer(), integer()) -> {ok, binary()} | {error, term()}.
find_path_by_group_file(Gid, FileId) ->
    Sql =
        <<"SELECT path FROM public.attachment WHERE group_file_id=$1 ",
            "AND scope='group' AND scope_ref=$2::bigint::text AND status>=0 ORDER BY id LIMIT 1">>,
    case elib_pg:one(Sql, [FileId, Gid]) of
        {ok, #{<<"path">> := Path}} when is_binary(Path), Path =/= <<>> -> {ok, Path};
        {ok, _} -> {error, not_found};
        {error, _} = E -> E
    end.

%% @doc 群附件下载授权。聊天附件按 anchor_conv_seq 检查当前 generation；独立
%% 群文件按 group_file_id 保持当前成员共享语义。两类都在同一个 READ COMMITTED
%% statement 内重验 active group/member/open generation；未知或未绑定记录 false。
-spec authorize_group_access(binary(), integer()) -> boolean().
authorize_group_access(ObjectKey, Uid) ->
    Tb = tablename(),
    Sql = group_access_sql(Tb),
    case elib_pg:one(Sql, [ObjectKey, Uid]) of
        {ok, #{
            <<"allowed">> := true,
            <<"group_id">> := Gid,
            <<"journal_epoch">> := Epoch,
            <<"journal_member_version">> := Version
        }} ->
            msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) =:= ok;
        _ ->
            false
    end.

%% Internal wait hint only: no reservation state confers download permission.
%% Require the same group membership, history generation and parent predicates as
%% ordinary group access, and exact reservation identity; never use this to mint.
-spec group_view_projection_state(binary(), pos_integer(), binary(), pos_integer()) ->
    pending | committed | none.
group_view_projection_state(Key, Id, ScopeRef, Uid) when
    is_binary(Key), Key =/= <<>>, is_integer(Id), Id > 0,
    is_binary(ScopeRef), ScopeRef =/= <<>>, is_integer(Uid), Uid > 0
->
    case elib_pg:query(group_view_projection_sql(tablename()), [Key, Uid, Id, ScopeRef]) of
        {ok, [#{
            <<"state">> := State,
            <<"group_id">> := Gid,
            <<"journal_epoch">> := Epoch,
            <<"journal_member_version">> := Version
        }]} when
            is_integer(Epoch), Epoch > 0, is_integer(Version), Version > 0,
            (State =:= <<"pending">> orelse State =:= <<"committed">>)
        ->
            case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                ok when State =:= <<"pending">> -> pending;
                ok -> committed;
                _ -> none
            end;
        _ -> none
    end;
group_view_projection_state(_, _, _, _) ->
    none.

-spec group_view_projection_sql(binary()) -> binary().
group_view_projection_sql(Tb) ->
    Base = group_access_base_sql(
        Tb,
        <<", r.state">>,
        <<"JOIN public.c2g_attachment_reservation r ON r.attachment_id=a.id ">>
    ),
    <<Base/binary,
        "AND a.id=$3 AND a.scope_ref=$4 AND a.status=1 AND a.lifecycle_state='live' ",
        "AND a.group_file_id IS NULL AND cutover.cutover_epoch>0 ",
        "AND ((r.state='pending' AND a.anchor_conv_seq IS NULL) ",
        "OR (r.state='committed' AND a.anchor_conv_seq IS NOT NULL ",
        "AND history_window.start_seq<=a.anchor_conv_seq))">>.

-spec group_access_sql(binary()) -> binary().
group_access_sql(Tb) ->
    Base = group_access_base_sql(Tb, <<>>, <<>>),
    <<"WITH authorized AS (", Base/binary,
        "AND ((a.group_file_id IS NULL AND a.anchor_conv_seq IS NOT NULL ",
        "      AND history_window.start_seq <= a.anchor_conv_seq) ",
        " OR (a.group_file_id IS NOT NULL AND EXISTS (",
        "      SELECT 1 FROM public.group_file gf ",
        "      WHERE gf.id = a.group_file_id AND gf.group_id = gmg.group_id ",
        "        AND gf.status = 1)) ", " OR EXISTS (SELECT 1 FROM public.group_album_photo gap ",
        "      JOIN public.group_album ga ON ga.album_id = gap.album_id ",
        "      WHERE gap.photo_url = a.path AND gap.group_id = gmg.group_id ",
        "        AND ga.group_id = gmg.group_id AND gap.status = 1 AND ga.status = 1))) ",
        "SELECT count(*)=1 AS allowed, min(group_id) AS group_id, ",
        "min(journal_epoch) AS journal_epoch, min(journal_member_version) AS journal_member_version ",
        "FROM authorized">>.

group_access_base_sql(Tb, SelectExtra, JoinExtra) ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"grp.id">>, <<"$2">>),
    ScopeSql = resource_scope_access_sql(),
    {_Columns, Joins, Active} = group_history_access_repo:history_window_sql(),
    <<"SELECT DISTINCT gmg.group_id, ",
        "COALESCE(cutover.cutover_epoch,0) AS journal_epoch, ",
        "history_window.member_version AS journal_member_version", SelectExtra/binary,
        " FROM ", Tb/binary, " a ", JoinExtra/binary,
        "JOIN public.group_member_generation gmg ",
        " ON a.scope_ref = gmg.group_id::text AND gmg.user_id = $2 ", " AND gmg.end_seq IS NULL ",
        "JOIN public.group_member gm ON gm.group_id = gmg.group_id ",
        " AND gm.user_id = gmg.user_id AND gm.status = 1 ",
        "JOIN public.\"group\" grp ON grp.id = gmg.group_id AND grp.status = 1 ", Joins/binary,
        "WHERE a.path = $1 AND a.scope = 'group' AND a.status >= 0 AND ", Entitlement/binary,
        " AND ", Active/binary, <<" ">>/binary, ScopeSql/binary>>.

%% @doc 频道附件的父级范围资格；订阅/付费/频道角色仍由原逻辑裁决。
-spec authorize_channel_scope(integer(), integer()) -> boolean().
authorize_channel_scope(ChannelId, Uid) when
    is_integer(ChannelId), ChannelId > 0, is_integer(Uid), Uid > 0
->
    case elib_pg:one(channel_scope_access_sql(), [ChannelId, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end;
authorize_channel_scope(_, _) ->
    false.

-spec channel_scope_access_sql() -> binary().
channel_scope_access_sql() ->
    scope_access_sql(channel).

%% 群文件目录也需重验有效群成员与父级资格，不能信任成员缓存。
-spec authorize_group_scope(integer(), integer()) -> boolean().
authorize_group_scope(Gid, Uid) when
    is_integer(Gid), Gid > 0, is_integer(Uid), Uid > 0
->
    case elib_pg:one(group_scope_access_sql(), [Gid, Uid]) of
        {ok, #{<<"allowed">> := true}} -> true;
        _ -> false
    end;
authorize_group_scope(_, _) ->
    false.

-spec group_scope_access_sql() -> binary().
group_scope_access_sql() ->
    Entitlement = micro_community_access_repo:predicate_sql(<<"grp.id">>, <<"$2">>),
    ScopeSql = resource_scope_access_sql(),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"grp.id">>, <<"gm.user_id">>),
    <<"SELECT EXISTS (SELECT 1 FROM public.\"group\" grp ",
        "JOIN public.group_member gm ON gm.group_id = grp.id ",
        "AND gm.user_id = $2 AND gm.status = 1 ", "WHERE grp.id = $1 AND grp.status = 1 ",
        ScopeSql/binary, " AND ", Entitlement/binary, " AND ", Active/binary, ") AS allowed">>.

scope_access_sql(group) ->
    group_scope_access_sql();
scope_access_sql(channel) ->
    ScopeSql = resource_scope_access_sql(),
    Table = scope_table(channel),
    <<"SELECT EXISTS (SELECT 1 FROM ", Table/binary, " grp ",
        "WHERE grp.id = $1 AND grp.status = 1 ", ScopeSql/binary, ") AS allowed">>.

scope_table(group) -> <<"public.\"group\"">>;
scope_table(channel) -> <<"public.channel">>.

%% Org → Org member → Workspace 锁序与暂停/退出一致；HEAD 完成后才拿锁。
-spec lock_upload_organization_tx(any(), {group | channel, integer()}, integer()) ->
    ok | {error, forbidden | term()}.
lock_upload_organization_tx(Conn, {Kind, Id}, Uid) ->
    Table = scope_table(Kind),
    Sql =
        <<"SELECT ws.organization_id FROM ", Table/binary, " grp ",
            "LEFT JOIN public.workspace ws ON ws.id = grp.workspace_id ",
            "WHERE grp.id = $1 AND grp.status = 1">>,
    case elib_pg:query(Conn, Sql, [Id]) of
        {ok, [#{<<"organization_id">> := null}]} -> ok;
        {ok, [#{<<"organization_id">> := OrgId}]} -> lock_upload_member_tx(Conn, OrgId, Uid);
        {ok, []} -> {error, forbidden};
        {error, _} = E -> E
    end.

lock_upload_member_tx(Conn, OrgId, Uid) ->
    case organization_member_repo:find_organization_for_share_tx(Conn, OrgId, <<"status">>) of
        {ok, #{<<"status">> := <<"active">>}} ->
            case organization_member_repo:find_active_for_share_tx(Conn, OrgId, Uid, <<"role">>) of
                {ok, _} -> ok;
                {error, not_found} -> {error, forbidden};
                {error, _} = E -> E
            end;
        {ok, _} ->
            {error, forbidden};
        {error, not_found} ->
            {error, forbidden};
        {error, _} = E ->
            E
    end.

%% 在 Workspace 锁后锁工作区成员，阻止移除的最终 UPDATE 越过当前附件提交。
-spec authorize_upload_scope_tx(any(), group | channel, integer(), integer()) -> boolean().
authorize_upload_scope_tx(Conn, Kind, Id, Uid) ->
    authorize_upload_scope_tx(Conn, Kind, Id, Uid, false).

-spec authorize_upload_scope_tx_retryable(any(), group | channel, integer(), integer()) ->
    boolean() | {error, term()}.
authorize_upload_scope_tx_retryable(Conn, Kind, Id, Uid) ->
    authorize_upload_scope_tx(Conn, Kind, Id, Uid, true).

authorize_upload_scope_tx(Conn, Kind, Id, Uid, Retryable) ->
    Table = scope_table(Kind),
    LockSql =
        <<"SELECT wm.status FROM public.workspace_member wm ",
            "WHERE wm.user_id = $2 AND wm.workspace_id = ", "(SELECT workspace_id FROM ",
            Table/binary, " WHERE id = $1) FOR SHARE">>,
    case elib_pg:query(Conn, LockSql, [Id, Uid]) of
        {ok, _} ->
            case lock_scope_member_tx(Conn, Kind, Id, Uid) of
                ok ->
                    case elib_pg:query(Conn, scope_access_sql(Kind), [Id, Uid]) of
                        {ok, [#{<<"allowed">> := true}]} ->
                            true;
                        {error, #error{code = <<"40P01">>} = Reason} when Retryable ->
                            {error, Reason};
                        _ ->
                            false
                    end;
                {error, #error{code = <<"40P01">>} = Reason} when Retryable -> {error, Reason};
                _ ->
                    false
            end;
        {error, #error{code = <<"40P01">>} = Reason} when Retryable -> {error, Reason};
        _ ->
            false
    end.

%% Serialize confirmation with leave's DELETE on the same membership row.
lock_scope_member_tx(Conn, group, Id, Uid) ->
    case
        elib_pg:query(
            Conn,
            <<"SELECT id FROM public.group_member WHERE group_id=$1 AND user_id=$2 AND status=1 FOR SHARE">>,
            [Id, Uid]
        )
    of
        {ok, [_]} -> ok;
        {ok, _} -> {error, forbidden};
        {error, _} = Error -> Error
    end;
lock_scope_member_tx(_Conn, channel, _Id, _Uid) ->
    ok.

%% 固定 grp 别名供群、频道共用；只拼接内部 SQL，参数仍使用 $1/$2。
-spec resource_scope_access_sql() -> binary().
resource_scope_access_sql() ->
    Scope = organization_resource_access_repo:resource_predicate_sql(
        <<"grp.scope">>, <<"grp.workspace_id">>, <<"$2">>
    ),
    <<"AND ", Scope/binary, " ">>.

%% @doc 按 id 查询附件 path（ObjectKey），供 admin presign 下载（仅 status >= 0）。
-spec find_path_by_id(integer() | binary()) -> {ok, binary()} | {error, not_found | term()}.
find_path_by_id(Id) ->
    Tb = tablename(),
    Sql = <<"SELECT path FROM ", Tb/binary, " WHERE id = $1 AND status >= 0 LIMIT 1">>,
    case query_one(Sql, [Id]) of
        {ok, #{<<"path">> := Path}} -> {ok, Path};
        Other -> Other
    end.

%% --- Internal ---

%% 单行查询统一收口：{ok, Row} / {error, not_found} / 错误透传；仅 LIMIT 1 查询。
query_one(Sql, Params) ->
    query_row(elib_pg:query(Sql, Params)).
query_one(Conn, Sql, Params) ->
    query_row(elib_pg:query(Conn, Sql, Params)).
query_row({ok, [Row]}) -> {ok, Row};
query_row({ok, []}) -> {error, not_found};
query_row({error, R}) -> {error, R}.

%% find_by_path / find_by_path_for_update_tx 共用列集。
metadata_columns() ->
    <<
        "id, path, url, creator_user_id, scope, scope_ref, status, mime_type, "
        "lifecycle_state, size, file_hash256, storage_driver, storage_namespace, "
        "storage_container, storage_locator_sha256, storage_physical_key"
    >>.

%% image mime 已知别名归一（jpg→jpeg、tif→tiff），其余原样返回，不重写子类型。
-spec normalize_image_mime(binary()) -> binary().
normalize_image_mime(<<"image/jpg">>) ->
    <<"image/jpeg">>;
normalize_image_mime(<<"image/tif">>) ->
    <<"image/tiff">>;
normalize_image_mime(MimeType) ->
    MimeType.
