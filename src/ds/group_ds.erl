-module(group_ds).
%%% 群领域服务。
-export([find_by_id/2]).
-export([update_owner_tx/4]).
-export([check_avatar/1]).
-export([gid/0]).
-export([create_group/6]).
-export([create_scoped_group/7]).
-export([nearby_gid/6]).
-export([face2face/4]).
-export([face2face_create/5]).
-export([face2face_save/3]).
-export([dissolve_group/4]).
-export([dissolve_by_org_manager/3]).
-export([dissolve_by_admin/2]).

-export([member_uids/1]).
-export([member_uids_strict/1]).
-export([member_public_keys_authoritative/3]).
-export([is_member/2]).
-export([mark_read/3]).
-export([authorize_group_history/2]).
-export([authorize_group_history_strict/2]).
-export([authorize_group_history/3]).
-export([e2ee_mode/1, set_e2ee_mode/3]).
-export([flush_e2ee_mode/1]).
-export([join/2]).
-export([leave/2]).
-export([dissolve/1]).
-export([list_by_ids/2]).
-export([page/4]).
-export([update/1]).
-export([count_by_owner/1]).
-export([exists/1]).
-export([update_by_id/2]).
-export([insert/1]).
-export([page_by_owner/3, page_by_owner/4]).
-export([page_by_owner_keyset/4, page_joined_keyset/4, page_managed_keyset/4]).
-export([page_joined/3, page_joined/4]).
-export([page_managed/3, page_managed/4]).
-export([load_aggregate/1, save_aggregate/1]).

-include("cache.hrl").
-include("group_role.hrl").
-include("log.hrl").

-export([edit_with_notice/3, edit_by_admin/3, stage_external_edit_notice_tx/2]).

-define(GROUP_CACHE_KEY(Gid), {group, Gid}).

%% ===================================================================
%% API
%% ===================================================================

%% @doc 从数据库确认当前成员身份，权限判断不使用成员列表缓存。
-spec is_member(integer(), integer()) -> boolean().
is_member(Uid, Gid) ->
    Res = group_member_repo:find(Gid, Uid, <<"id">>),
    case map_size(Res) of
        0 ->
            false;
        _ ->
            true
    end.

%% Q04/F05（AC07/AC08）：普通群已读游标推进（per-user per-group，单调不减）。
%% 写入 workspace_group_read_cursor（按成员代际隔离，与 workspace 域共用存储）。
%% 单调性由 SQL 层 ON CONFLICT ... GREATEST 保证（I2）。
%% 返回 {ok, [#{<<"read_seq">> := Seq}]}（新游标）| {ok, []}（无 open 代际或
%% msg_ids 均未命中本人 timeline，游标不动）| {error, Reason}。
-spec mark_read(integer(), integer(), list(binary())) ->
    {ok, list(map())} | {error, term()}.
mark_read(Uid, Gid, MsgIds) ->
    group_repo:mark_group_read(Uid, Gid, MsgIds).

%% ===================================================================
%% E2EE-2026-012 共享群历史授权（Task 8 / LT-03）
%% ===================================================================

%% @doc 群历史统一授权谓词（history / batch sync 同源消费）。
%% 注意：附件授权（attach_logic authorize/can_upload）仍用 is_member。它会在
%% 离群期间拒绝访问，但新成员/重入成员只要拿到旧 object_key，仍可能越过本次
%% generation 下界，因此不等价于 interval ACL，不能作为 012 附件闭环证据。
%% 附件 anchor 与历史 key grant 都应显式消费本谓词，禁止各自重写边界。
%%
%% 当前实现语义：F2（仅本次入群后）+ R2（每次重入新世代）；用户选择已记录。
%% 授权结果 = 当前 open 世代在本次查询时的有限序列快照；
%% 已关闭世代（离群区间）不在授权集合内；M1 祖传成员 start_seq=1。
%%
%% fail-closed：无 open 世代（非成员 / 缺边界 / 数据异常）一律 deny，
%% 绝不回退到 boolean membership。
%%
-spec authorize_group_history(integer(), integer()) ->
    {ok, map()} | {error, denied}.
authorize_group_history(Uid, Gid) ->
    group_history_access_repo:authorize(Uid, Gid).

%% @doc 与 authorize_group_history/2 同谓词，但查询失败返回
%% {error, {storage_unavailable, Reason}} 而非折叠成 denied——供必须区分
%% 「无权访问」与「存储故障」的路径使用（同 member_uids_strict/1 先例）。
-spec authorize_group_history_strict(integer(), integer()) ->
    {ok, map()} | {error, denied} | {error, {storage_unavailable, term()}}.
authorize_group_history_strict(Uid, Gid) ->
    group_history_access_repo:authorize_strict(Uid, Gid).

%% @doc D3 historical room-key grant. Unlike /2 archive authorization, this
%% requires a server-attested Megolm session bound to the caller's current generation.
-spec authorize_group_history(integer(), integer(), binary()) ->
    {ok, map()} | {error, denied}.
authorize_group_history(Uid, Gid, SessionId) ->
    msg_store_repo:authorize_group_session_history(Uid, Gid, SessionId).

%% @doc 展示场景的宽松成员列表；查询失败记录错误并返回 []。
%% 投递路径必须使用 member_uids_strict/1 区分空群与查询失败。
-spec member_uids(integer()) -> [integer()].
member_uids(Gid) ->
    case member_uids_strict(Gid) of
        {ok, Li} ->
            Li;
        {error, Reason} ->
            ok = ?ERROR_LOG("group_ds:member_uids gid=~p failed: ~p~n", [Gid, Reason]),
            _ = elib_metric:increment(group_member_uids_failed_total, 1, #{}),
            []
    end.

%% @doc 群成员 uid 列表（fail-closed 版：查询失败原样返回 {error, Reason}）。
%%
%% 语义与同模块 e2ee_mode/1 一致：DS 层如实报告失败，由调用方兑现
%% fail-closed。投递路径必须用这个版本。
%%
%% 为什么必须区分：宽松版把 {error,_} 折成 []，使"DB 抖动"与"空群"不可
%% 区分。msg_c2g_logic 拿到 [] 后仍会继续 do_send_c2g，把空收件人列表
%% 作为 to_id_list 写进 staging —— 消息落库了、发送方看到成功、但
%% **收件人为空，DB 恢复后也永久不可投递**。这类静默丢消息在监控上
%% 表现为"一切正常"，是最难被发现的一种。
-spec member_uids_strict(integer()) -> {ok, [integer()]} | {error, term()}.
member_uids_strict(Gid) ->
    case member_uids_cached(Gid) of
        {ok, Uids} -> micro_community_access_repo:filter_uids(Gid, Uids);
        {error, _} = Error -> Error
    end.

member_uids_cached(Gid) ->
    Key = ?GROUP_CACHE_KEY(Gid),
    case imboy_cache_policy:is_fenced(Key) of
        true ->
            Result = imboy_cache:memo(
                fun() ->
                    case load_member_uids(Gid) of
                        {ok, [_ | _] = Uids} -> Uids;
                        {ok, []} -> imboy_cache:uncached([]);
                        {error, _} = Error -> imboy_cache:uncached(Error)
                    end
                end,
                Key,
                ?HOUR
            ),
            case Result of
                Uids when is_list(Uids) -> {ok, Uids};
                {error, _} = Error -> Error
            end;
        false ->
            member_uids_legacy(Gid, Key)
    end.

member_uids_legacy(Gid, Key) ->
    case imboy_cache:get(Key) of
        {ok, Uids} ->
            {ok, Uids};
        undefined ->
            case load_member_uids(Gid) of
                {ok, [_ | _] = Uids} = Result ->
                    imboy_cache:set(Key, Uids, ?HOUR),
                    Result;
                Other ->
                    Other
            end
    end.

load_member_uids(Gid) ->
    try
        case group_member_repo:list_active_relation_uids(Gid) of
            {ok, Items} when is_list(Items) ->
                Uids = [Uid || #{<<"user_id">> := Uid} <- Items, is_integer(Uid), Uid > 0],
                case length(Uids) =:= length(Items) of
                    true -> {ok, Uids};
                    false -> {error, {unexpected_repo_result, {ok, Items}}}
                end;
            {error, _} = Error ->
                Error
        end
    catch
        %% 历史适配器可能违背 repo 返回合同，strict 接口仍返回明确错误。
        error:{case_clause, Other} -> {error, {unexpected_repo_result, Other}}
    end.

%% @doc room-key fan-out 的权威设备公钥快照。
%% 单条 SQL 同时验证群、调用者和接收成员均为 active；不使用成员缓存，
%% 也不在两次查询之间留下成员撤销竞态。授权成功但无人上报公钥时返回空列表。
-spec member_public_keys_authoritative(integer(), integer(), pos_integer()) ->
    {ok, [map()]} | {error, forbidden | term()}.
member_public_keys_authoritative(Gid, CurrentUid, Limit) ->
    case group_member_repo:list_authorized_public_keys(Gid, CurrentUid, Limit) of
        {ok, []} ->
            {error, forbidden};
        {ok, [#{<<"authorized_group_id">> := Gid, <<"member_overflow">> := true}]} ->
            {error, fanout_limit_exceeded};
        {ok, [
            #{
                <<"authorized_group_id">> := Gid,
                <<"member_overflow">> := false,
                <<"user_id">> := null
            }
        ]} ->
            {ok, []};
        {ok, Rows} when is_list(Rows) ->
            normalize_authorized_key_rows(Gid, Rows, []);
        {error, Reason} ->
            {error, Reason}
    end.

normalize_authorized_key_rows(_Gid, [], Acc) ->
    {ok, lists:reverse(Acc)};
normalize_authorized_key_rows(
    Gid,
    [
        #{
            <<"authorized_group_id">> := Gid,
            <<"member_overflow">> := false,
            <<"user_id">> := Uid
        } = Row
        | Rest
    ],
    Acc
) when is_integer(Uid) ->
    CleanRow = maps:without([<<"authorized_group_id">>, <<"member_overflow">>], Row),
    normalize_authorized_key_rows(Gid, Rest, [CleanRow | Acc]);
normalize_authorized_key_rows(_Gid, _Rows, _Acc) ->
    {error, invalid_member_key_row}.

%% 安全关键缓存短 TTL：生产 dsync_enabled=false 时 flush 不跨节点广播，
%% 多节点部署下开关翻转的失效窗口以此 TTL 为上界（security-reviewer H1）。
-define(E2EE_MODE_TTL, 60).

%% @doc 群级 E2EE 模式（0=off 1=required，P0-B B4）
%%
%% 热路径（每条 C2G 内容消息过 fail-closed 门）走缓存；
%% 查询失败原样返回 {error, _}，fail-closed 语义由调用方兑现。
-spec e2ee_mode(integer()) -> {ok, integer()} | {error, any()}.
e2ee_mode(Gid) ->
    CacheKey = {group_e2ee_mode, Gid},
    Fun = fun() ->
        case group_repo:find_by_id(Gid, <<"e2ee_mode">>) of
            #{<<"e2ee_mode">> := Mode} when Mode =:= 0; Mode =:= 1 -> Mode;
            {error, _} = Error -> imboy_cache:uncached(Error);
            _ -> imboy_cache:uncached({error, group_not_found})
        end
    end,
    case imboy_cache:memo(Fun, CacheKey, ?E2EE_MODE_TTL) of
        Mode when Mode =:= 0; Mode =:= 1 -> {ok, Mode};
        {error, _} = Error -> Error;
        _ -> {error, group_not_found}
    end.

%% @doc 开关变更后清除 e2ee_mode 缓存
-spec flush_e2ee_mode(integer()) -> ok.
flush_e2ee_mode(Gid) ->
    imboy_cache:invalidate({group_e2ee_mode, Gid}).

%% @doc 成员变更后失效列表；调用方必须在事务提交成功后调用。
%% 不从旧缓存推导新列表，避免并发加入/离开互相覆盖。
-spec join(integer(), integer()) -> ok.
join(_Uid, Gid) ->
    imboy_cache:invalidate(?GROUP_CACHE_KEY(Gid)).

-spec leave(integer(), integer()) -> ok.
leave(_Uid, Gid) ->
    imboy_cache:invalidate(?GROUP_CACHE_KEY(Gid)).

%% @doc 解散群组
%%
%% 清除群组相关的缓存数据
%%
-spec dissolve(integer()) -> ok.
dissolve(Gid) ->
    CacheKey = ?GROUP_CACHE_KEY(Gid),
    imboy_cache:invalidate(CacheKey).

%% @doc 生成新的群组ID
%%
%% 获取一个新的群组ID，显式使用 public schema 的序列，避免受 search_path 影响
%%
-spec gid() -> integer().
gid() ->
    elib_tsid:generate(group_info).

%% @doc 检查和设置群组头像
%%
%% 检查群组头像是否为空，如果为空则设置默认头像；非 map 输入（如
%% 上游 {error,_} 误传/畸形数据）返回空 map，不向调用方抛函数子句崩溃。
%%
-spec check_avatar(term()) -> map().
check_avatar(Group) when is_map(Group) ->
    Default = <<"/static/image/group_default_avatar.jpeg">>,
    Avatar = maps:get(<<"avatar">>, Group, <<>>),
    case Avatar of
        <<>> -> Group#{<<"avatar">> => Default};
        _ -> Group
    end;
check_avatar(_NonMap) ->
    #{}.

%% @doc 创建群组（事务版本）
%% @return integer() 创建的群组ID
-spec create_group(pid(), integer() | binary(), integer(), binary(), integer(), integer()) ->
    integer().
create_group(Conn, Gid, Uid, Now, Type, JoinLimit) ->
    %% 【TSID 修复】group.id 是 BIGINT NOT NULL 且无 default。
    %% BIGSERIAL→TSID 迁移后必须预生成 id；缺失 id 会触发 NOT NULL 违反，
    %% 而原先静默 fallback(Gid2=0) 让后续 group_member INSERT 与同事务
    %% 后续 SQL 全部撞 25P02 in_failed_sql_transaction。
    %% TSID generator 注册名为 group_info（见 elib_tsid:namespaces/0）。
    Gid_for_insert =
        case Gid of
            N when is_integer(N), N > 0 -> N;
            _ -> elib_tsid:generate(group_info)
        end,
    GMap = #{
        id => Gid_for_insert,
        type => Type,
        join_limit => JoinLimit,
        owner_uid => Uid,
        creator_uid => Uid,
        created_at => Now
    },
    do_create_group(Conn, GMap, Uid, Now).

%% @doc 创建带 scope 的群组（双体验 v2.5.2 T5）
%% scope=workspace 时 WorkspaceId 必填（DB XOR CHECK chk_group_scope_xor 兜底）；
%% 调用方（group_logic:add/5）须先完成 Workspace Owner/Member 角色校验。
%% scope/workspace_id 创建后不可变（§1.4.2 规则 9）。
-spec create_scoped_group(pid(), integer(), integer(), binary(), integer(), binary(), integer()) ->
    integer().
create_scoped_group(Conn, Gid, Uid, Now, Type, Scope, WorkspaceId) ->
    GMap = #{
        id => Gid,
        type => Type,
        owner_uid => Uid,
        creator_uid => Uid,
        scope => Scope,
        workspace_id => WorkspaceId,
        created_at => Now
    },
    do_create_group(Conn, GMap, Uid, Now).

%% @doc 建群公共实现：INSERT 群行 + 创建者群主成员行（同事务）
%% （create_group/6 与 create_scoped_group/7 共用，行为一致）
-spec do_create_group(pid(), map(), integer(), binary()) -> integer().
do_create_group(Conn, GMap, Uid, _Now) ->
    Gid_for_insert = maps:get(id, GMap),
    %% 【一致性修复】INSERT 失败时 throw，让外层 with_tx 回滚事务，
    %% 避免事务进入 aborted 状态导致后续 SQL 全部 25P02。
    %% parse_result/1 返回 {ok, Id, ExtraMap} 三元组（见 elib_pg_sql.erl:602）。
    %% 原先匹配 {ok, Id} 二元组从未命中，永远 fallback 到 Gid=0，
    %% 这才是 group_member.group_id=0 与 25P02 链路的真正起点。
    Gid2 =
        case
            elib_pg_sql:parse_result(
                elib_pg:insert(Conn, group_repo:tablename(), GMap, <<"RETURNING id">>)
            )
        of
            {ok, Id, _Extra} when is_integer(Id), Id > 0 ->
                Id;
            {error, Reason} ->
                ?ERROR_LOG([group_create_insert_failed, Gid_for_insert, Uid, Reason]),
                throw({error, group_create_failed, Reason});
            Other ->
                ?ERROR_LOG([group_create_insert_unexpected, Gid_for_insert, Uid, Other]),
                throw({error, group_create_failed, Other})
        end,
    %% 创建者与其他入群路径复用同一事务入口，确保成员行、统计和首个
    %% history generation 原子建立；禁止再旁路手写 group_member INSERT。
    case group_member_ds:join_group(Conn, <<"group_create">>, Uid, Gid2, #{role => 4}) of
        {ok, _} -> ok;
        {error, JoinError} -> elib_pg:abort({abort_tx, JoinError})
    end,
    Gid2.

%% @doc 查询附近的群组（基于地理位置）
%% @return {ok, list(map())} 附近群组列表
-spec nearby_gid(
    binary() | string() | number(),
    binary() | string() | number(),
    binary() | string() | number(),
    binary() | string() | number(),
    binary() | string() | number(),
    binary() | string() | number()
) ->
    {ok, list(map())} | {error, term()}.
nearby_gid(Lng, Lat, Radius, _Unit, Limit, Code) ->
    elib_pg:with_conn(fun(Conn) -> nearby_gid_tx(Conn, Lng, Lat, Radius, Limit, Code) end).

nearby_gid_tx(Conn, Lng, Lat, Radius, Limit, Code) ->
    Now = elib_dt:now(),
    Sql = <<
        "select\n        id,\n        group_id,\n        ST_AsText(location) "
        "as location,\n        ST_Distance(\n            ST_SetSRID(ST_MakePo"
        "int($1::float8, $2::float8), 4326)::geography,\n           "
        " location\n        ) as distance\n    from public.group_random_code\n "
        "   where code = $3\n      and validity_at > $4::timestamptz\n "
        "     and EXISTS (SELECT 1 FROM public.\"group\" g WHERE g.id = group_id AND g.status = 1) "
        "     and ST_DWithin(\n            location::geography,\n   "
        "         ST_SetSRID(ST_MakePoint($1::float8, $2::float8), 4326)::geo"
        "graphy,\n            $5::int\n      )\n    order by distance "
        "asc\n    limit $6::int;"
    >>,
    LngFloat = ec_cnv:to_float(Lng),
    LatFloat = ec_cnv:to_float(Lat),
    RadiusInt = ec_cnv:to_integer(Radius),
    LimitInt = ec_cnv:to_integer(Limit),
    elib_pg:query(Conn, Sql, [LngFloat, LatFloat, Code, Now, RadiusInt, LimitInt]).

%% 同码匹配串行化，查询与创建共用事务，避免两人同时输入时各自建群。
-spec face2face(integer(), binary(), float(), float()) -> {ok, integer()} | {error, term()}.
face2face(Uid, Code, Lng, Lat) ->
    elib_pg:with_tx(fun(Conn) ->
        case
            elib_pg:query(
                Conn,
                <<"SELECT pg_advisory_xact_lock(192837, $1::int)">>,
                [binary_to_integer(Code)]
            )
        of
            {ok, _} -> ok;
            {error, LockError} -> throw({abort_tx, LockError})
        end,
        case nearby_gid_tx(Conn, Lng, Lat, 50, 1, Code) of
            {ok, []} ->
                face2face_create(Conn, Uid, Code, Lng, Lat);
            {ok, [#{<<"group_id">> := Gid}]} ->
                ok = workspace_guard:abort_on_error(
                    workspace_guard:ensure_writable_tx(Conn, {group, Gid})
                ),
                case group_member_ds:join_group(Conn, <<"face2face_join">>, Uid, Gid, #{}) of
                    {ok, _} -> {ok, Gid};
                    {error, JoinError} -> elib_pg:abort({abort_tx, JoinError})
                end;
            {error, Reason} ->
                throw({abort_tx, Reason})
        end
    end).

%% @doc 面对面建群 - 创建随机码（事务版本）
%% @return {ok, Gid} | {error, Reason}
-spec face2face_create(pid(), integer(), binary(), float(), float()) ->
    {ok, integer()} | {error, binary() | atom()}.
face2face_create(Conn, Uid, Code, Lng, Lat) ->
    ok = ensure_face2face_quota(Conn, Uid),
    Now = elib_dt:now(),
    Gid = gid(),
    Id = elib_tsid:generate(group_random_code),
    {Sql, Params} =
        elib_pg_sql:insert_with_params(
            group_random_code_repo:tablename(),
            #{
                id => Id,
                group_id => Gid,
                user_id => Uid,
                code => Code,
                location =>
                    {raw, <<"ST_SetSRID(ST_MakePoint($1::float8,$2::float8),4326)">>},
                validity_at => elib_dt:add(Now, {60, minute}),
                created_at => Now
            },
            <<>>,
            [Lng, Lat]
        ),
    case elib_pg:execute(Conn, Sql, Params) of
        {ok, _} ->
            %% 匹配成功即建立真实成员关系，资料、成员同步与历史授权使用同一事实。
            Gid = create_group(Conn, Gid, Uid, Now, 2, 1),
            {ok, Gid};
        {error, Reason} ->
            throw({abort_tx, Reason})
    end.

ensure_face2face_quota(Conn, Uid) ->
    %% 锁住创建者，跨暗号的并发请求也不能绕过普通建群的100群上限。
    case elib_pg:query(Conn, <<"SELECT id FROM public.\"user\" WHERE id=$1 FOR UPDATE">>, [Uid]) of
        {ok, [_]} -> ok;
        _ -> throw({abort_tx, user_not_found})
    end,
    case
        elib_pg:query(
            Conn,
            <<"SELECT count(*) AS count FROM public.\"group\" WHERE owner_uid=$1 AND status=1">>,
            [Uid]
        )
    of
        {ok, [#{<<"count">> := Count}]} when Count < 100 -> ok;
        {ok, _} -> throw({abort_tx, group_limit_reached});
        {error, Reason} -> throw({abort_tx, Reason})
    end.

%% @doc 面对面建群 - 保存（事务版本）
%% @return {ok, binary()} | {error, Reason}
-spec face2face_save(binary(), integer(), integer()) ->
    {ok, binary()} | {error, binary() | atom()} | {rollback, term()}.
face2face_save(Code, Gid, Uid) ->
    elib_pg:with_tx(fun(Conn) ->
        Sql = <<
            "SELECT rc.group_id FROM public.group_random_code rc "
            "JOIN public.group_member gm ON gm.group_id = rc.group_id "
            "JOIN public.\"group\" g ON g.id = rc.group_id "
            "WHERE rc.group_id = $1 AND rc.code = $2 AND rc.validity_at > now() "
            "AND gm.user_id = $3 AND gm.status = 1 AND g.status = 1 FOR UPDATE OF rc"
        >>,
        case elib_pg:query(Conn, Sql, [Gid, Code, Uid]) of
            {ok, [_ | _]} -> ok;
            {ok, []} -> throw({abort_tx, face2face_expired});
            {error, Reason} -> throw({abort_tx, Reason})
        end,
        ok = workspace_guard:abort_on_error(
            workspace_guard:ensure_writable_tx(Conn, {group, Gid})
        ),
        {ok, <<"success">>}
    end).

%% @doc 解散群组（完整事务版本）
%% @return ok | {error, Reason}
-spec dissolve_group(integer(), integer(), integer(), map()) ->
    ok | {error, binary() | unavailable}.
dissolve_group(Uid, _Gid, OwnerUid, _G) when Uid =/= OwnerUid ->
    {error, <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>};
dissolve_group(Uid, Gid, _, G) ->
    do_dissolve(Uid, Gid, G, owner).

%% @doc GZAPP-03：Organization owner/admin 授权解散（非群主）。
%% R3-5：**授权判定移入本函数的事务内**（不再由调用方提前判定）——
%% 判定与删除同一事务、同一 Conn，撤权与解散无法交错，「先判定后写入」的
%% 角色变更窗口关闭。事务语义与群主路径完全一致
%% （归档写守卫 / E2EE 世代关闭 / group_log 审计 / 消息保留）。
-spec dissolve_by_org_manager(integer(), integer(), map()) -> ok | {error, binary() | unavailable}.
dissolve_by_org_manager(Uid, Gid, G) ->
    do_dissolve(Uid, Gid, G, org_manager).

%% Caller has already checked groups:delete and bound Admin to the session.
-spec dissolve_by_admin(pos_integer(), pos_integer()) -> ok | {error, term()}.
dissolve_by_admin(Gid, Admin) when is_integer(Gid), Gid > 0, is_integer(Admin), Admin > 0 ->
    case
        elib_pg:with_tx(fun(Conn) ->
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {group, Gid})
            ),
            ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
            ok = workspace_guard:abort_on_error(
                micro_community_binding_ds:guard_group_tx(Conn, Gid)
            ),
            case msg_journal_c2g_cutover_repo:dissolution_epoch_tx(Conn, Gid) of
                unowned ->
                    group_repo:update_by_id_tx(Conn, Gid, #{<<"status">> => -1});
                {ok, Epoch} ->
                    submit_journal_dissolution(Gid, Epoch, Admin)
            end
        end)
    of
        {ok, _} -> ok;
        {rollback, unavailable} -> {error, unavailable};
        {rollback, Reason} -> {error, Reason};
        {error, _} = Error -> Error
    end;
dissolve_by_admin(_, _) ->
    {error, invalid_admin_dissolution}.

%% 事务内授权判定（R3-5）。失败以 abort_tx 标记上抛，由 with_tx 归一后
%% 在下方 case 中映射回既有稳定文案（不区分「非群主」与「非 org 管理者」）。
-spec ensure_dissolve_authz_tx(owner | org_manager, any(), integer(), integer()) -> ok.
ensure_dissolve_authz_tx(owner, _Conn, _Gid, _Uid) ->
    ok;
ensure_dissolve_authz_tx(org_manager, Conn, Gid, Uid) ->
    case organization_resource_authority:ensure_manager_tx(Conn, {group, Gid}, Uid) of
        ok ->
            ok;
        {error, {403, _Msg}} ->
            throw({abort_tx, dissolve_org_manager_forbidden});
        {error, {503, Msg}} ->
            throw({abort_tx, {dissolve_authz_unavailable, Msg}})
    end.

-spec do_dissolve(integer(), integer(), map(), owner | org_manager) ->
    ok | {error, binary() | unavailable}.
do_dissolve(Uid, Gid, G, Authz) ->
    case
        elib_pg:with_tx(fun(Conn) ->
            %% R3-5 授权判定（同事务、同 Conn）：群主路径已在函数头按
            %% OwnerUid 判定（同进程无窗口）；org manager 路径在此处判定，
            %% 判定依据是本事务快照。
            ok = ensure_dissolve_authz_tx(Authz, Conn, Gid, Uid),

            %% T7 归档写守卫（P0 收口）：解散 = workspace 域群的最大写操作，
            %% archived 时整事务拒绝（{group, Gid} 行锁与解散同事务）；
            %% personal 群由 resolver 直通，零行为变化。
            ok = workspace_guard:abort_on_error(
                workspace_guard:ensure_writable_tx(Conn, {group, Gid})
            ),
            ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
            ok = workspace_guard:abort_on_error(
                micro_community_binding_ds:guard_group_tx(Conn, Gid)
            ),
            case msg_journal_c2g_cutover_repo:dissolution_epoch_tx(Conn, Gid) of
                unowned ->
                    dissolve_pg_tx(Conn, Uid, Gid, G);
                {ok, Epoch} ->
                    ok = verify_journal_dissolve_owner(Conn, Gid, Uid, Authz),
                    submit_journal_dissolution(Gid, Epoch, Uid)
            end
        end)
    of
        {ok, journal_dissolution} ->
            ok;
        {ok, ToUidLi} ->
            % 清除缓存
            dissolve(Gid),

            % 发送通知（接收者=事务内成员快照；快照为空时发空列表为无害空转）
            Action = <<"group_dissolve">>,
            Payload = #{<<"gid">> => Gid},
            case msg_s2c_ds:send(Uid, ToUidLi, Action, <<>>, null, Payload, save) of
                ok ->
                    ok;
                {error, Reason} ->
                    ?WARN_LOG({group_dissolve_notification_failed, Reason}),
                    ok
            end;
        %% run_with_conn 契约：abort_tx throw 被收敛为 {error, Reason}，
        %% 归档拒绝实际形态是 {error, {980, Msg}}（裸 {980, _} 永不命中，
        %% 会退化成下方通用「解散群组失败」——空转期测试未曾暴露）
        {error, {980, _ArchivedMsg} = Archived} ->
            %% T7 收口：归档拒绝（稳定错误码 980）原样透传，不吞成通用失败
            {error, Archived};
        {rollback, unavailable} ->
            {error, unavailable};
        {error, dissolve_org_manager_forbidden} ->
            %% R3-5：与群主路径同一拒绝文案（不区分「非群主」与「非 org
            %% 管理者」，不泄露群/组织存在性）
            {error, <<"只有拥有者才能够解散该群，或者群已解散"/utf8>>};
        {error, {dissolve_authz_unavailable, AuthzMsg}} ->
            %% 授权链 DB 异常 fail-closed（不降级放行）
            {error, AuthzMsg};
        Err ->
            ?ERROR_LOG([dissolve_group_tx_failed, Gid, Uid, Err]),
            {error, <<"解散群组失败"/utf8>>}
    end.

dissolve_pg_tx(Conn, Uid, Gid, G) ->
    Now = elib_dt:now(),
    {ok, Body} = jsone_encode:encode(G, [native_utf8]),
    %% 解散会删除全部成员；先在同一 conv_seq 锁下关闭所有 open 世代，
    %% 防止 generation 残留继续授权历史或破坏 append-only 审计语义。
    ok = group_member_ds:close_group_history_generations(Conn, Gid, <<"dissolve">>),
    % 添加群日志
    case
        group_log_repo:add(
            Conn,
            #{
                type => 101,
                option_uid => Uid,
                group_id => Gid,
                body => Body,
                created_at => Now
            }
        )
    of
        {ok, _} ->
            ok;
        {error, LogReason} ->
            %% R3-6：解散是不可恢复操作，审计行缺失等于不可追溯——
            %% 与"业务数据不物理删除"同级，必须整体回滚而不是留痕后继续。
            throw({abort_tx, {group_log_add_failed, Gid, Uid, LogReason}})
    end,

    % 删除群组
    Tb = group_repo:tablename(),
    Sql = <<"DELETE FROM ", Tb/binary, " WHERE id = $1">>,
    {ok, _} = elib_pg:execute(Conn, Sql, [Gid]),

    %% Q05/F07：接收者快照与成员审计同源——事务内、DELETE 成员前
    %% 读取（member_uids 的 1 小时缓存不再参与投递判定，消除
    %% stale 缓存多收与缓存折空漏发两个窗口）。
    MemberRows =
        case group_member_repo:list_by_gid_tx(Conn, Gid, <<"*">>, 1_000_000) of
            {ok, Rows} ->
                Rows;
            {error, Reason} ->
                %% R3-6：成员列表读失败不能当"没有成员"放过——
                %% 那会删掉群却一条成员审计都不写。
                throw({abort_tx, {group_member_list_failed, Gid, Reason}})
        end,

    % 批量添加成员日志
    case MemberRows of
        [] ->
            ok;
        Li ->
            MemberLogs = [
                #{
                    type => 201,
                    option_uid => Uid,
                    group_id => Gid,
                    body =>
                        case jsone_encode:encode(V, [native_utf8]) of
                            {ok, Encoded} -> Encoded;
                            _ -> <<>>
                        end,
                    created_at => Now
                }
             || V <- Li
            ],
            case group_log_repo:batch_add(Conn, MemberLogs) of
                {ok, _} ->
                    ok;
                {error, BatchReason} ->
                    %% R3-6：同 101 审计——成员变更审计缺失即回滚
                    throw(
                        {abort_tx, {group_log_batch_add_failed, Gid, BatchReason}}
                    )
            end
    end,

    % 删除群成员
    Tb2 = group_member_repo:tablename(),
    Sql2 = <<"DELETE FROM ", Tb2/binary, " WHERE group_id = $1">>,
    {ok, _} = elib_pg:execute(Conn, Sql2, [Gid]),

    %% W04.b（channel-group-ux v2.2 §6.4/J24.b）：同事务置位创建回执
    %% 删除标识——同键重放不泄露内容、不复活对象；receipt 保留已受理
    %% 事实（不把错误改为首次创建）。无回执行时为合法 no-op。
    ok = mark_create_receipts_deleted(Conn, Gid),

    %% 事务成功后按本快照直发解散通知（接收者列表提交给外层 case）
    {ok, [maps:get(<<"user_id">>, V) || V <- MemberRows]}.

verify_journal_dissolve_owner(Conn, Gid, Uid, owner) ->
    Sql = <<"SELECT owner_uid FROM public.\"group\" WHERE id=$1 AND status IN (1,-1)">>,
    case elib_pg:query(Conn, Sql, [Gid]) of
        {ok, [#{<<"owner_uid">> := Uid}]} -> ok;
        {ok, _} -> elib_pg:abort({abort_tx, dissolve_org_manager_forbidden});
        {error, _} -> elib_pg:abort({rollback, unavailable})
    end;
verify_journal_dissolve_owner(_, _, _, org_manager) ->
    ok.

%% Authorization holds the group lock until the bounded Ra call returns.
%% That transaction does not mutate a Journal-owned group in PostgreSQL.
submit_journal_dissolution(Gid, Epoch, Uid) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try imboy_journal:dissolve_group(Tenant, Gid, Epoch, Uid, Timeout) of
                {ok, {ok, Status, _, _, _}, _} when Status =:= committed; Status =:= duplicate ->
                    {ok, journal_dissolution};
                _ ->
                    elib_pg:abort({rollback, unavailable})
            catch
                error:undef -> elib_pg:abort({rollback, unavailable});
                exit:_ -> elib_pg:abort({rollback, unavailable})
            end;
        _ ->
            elib_pg:abort({rollback, unavailable})
    end.

%% W04.b（channel-group-ux v2.2 §6.4/J24.b）：解散事务内标记该群的创建
%% 受理回执为已删除。失败即中止事务（与群日志审计同级）；mark_deleted_
%% by_resource_tx 对无回执行的旧群天然 0 行更新，恒 ok。
-spec mark_create_receipts_deleted(pid(), integer()) -> ok.
mark_create_receipts_deleted(Conn, Gid) ->
    case resource_create_receipt_repo:mark_deleted_by_resource_tx(Conn, <<"create_group">>, Gid) of
        ok ->
            ok;
        {error, Reason} ->
            ?ERROR_LOG([group_dissolve_receipt_mark_failed, Gid, Reason]),
            throw({abort_tx, {receipt_mark_deleted_failed, Gid, Reason}})
    end.

%% G3: group_logic 不应直调 group_repo / thin DS wrappers
-spec find_by_id(integer() | binary(), binary()) -> map() | {error, any()}.
find_by_id(Gid, Column) ->
    group_repo:find_by_id(Gid, Column).

-spec update_owner_tx(any(), integer(), integer(), integer()) -> ok | {error, any()}.
update_owner_tx(Conn, Gid, NewOwnerUid, ExpectedOwnerUid) ->
    group_repo:update_owner_tx(Conn, Gid, NewOwnerUid, ExpectedOwnerUid).

%% G3: group_member_handler 不应直调 group_repo
-spec list_by_ids(list(integer()), binary()) -> {ok, list(map())} | {error, any()}.
list_by_ids(Ids, Column) -> group_repo:list_by_ids(Ids, Column).

%% G3 thin wrappers for adm_group_handler
-spec page(integer(), integer(), map(), binary()) -> {ok, map()} | {error, any()}.
page(Page, Size, Where, OrderBy) -> group_repo:page(Page, Size, Where, OrderBy).

-spec update(map()) -> {ok, non_neg_integer()} | {error, any()}.
update(Data) ->
    case group_repo:update(Data) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

%% @doc 统计用户拥有的有效群组数
%% @return 群组数量
-spec count_by_owner(integer()) -> non_neg_integer().
count_by_owner(OwnerUid) ->
    Tb = group_repo:tablename(),
    elib_pg:pluck_value(Tb, <<"count(*)">>, #{status => 1, owner_uid => OwnerUid}, 0).

%% @doc 判断群组是否存在
%% @return true | false
-spec exists(integer()) -> boolean().
exists(Gid) ->
    Tb = group_repo:tablename(),
    elib_pg:pluck_value(Tb, <<"count(*)">>, #{id => Gid}, 0) > 0.

%% Serialize with cutover and owner transfer. Never fall back to a PG write
%% after an unknown Ra result. The projector can finish a committed request.
-spec set_e2ee_mode(pos_integer(), pos_integer(), 1) -> {ok, integer()} | {error, term()}.
set_e2ee_mode(Gid, Uid, 1) ->
    Result = workspace_guard:write_tx({group, Gid}, fun(Conn) ->
        case msg_journal_c2g_cutover_repo:encryption_target_tx(Conn, Gid, Uid) of
            unowned ->
                group_repo:update_by_id_tx(Conn, Gid, #{e2ee_mode => 1, updated_at => elib_dt:now()});
            {ok, Epoch} ->
                enable_journal_encryption(Gid, Epoch, Uid);
            denied ->
                {error, <<"只有非讨论群的群主才能开启群端到端加密"/utf8>>}
        end
    end),
    case Result of
        {journal, Epoch} ->
            project_encryption(Gid, Epoch);
        {rollback, _} ->
            {error, unavailable};
        Other ->
            Other
    end.

enable_journal_encryption(Gid, Epoch, Uid) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try imboy_journal:enable_group_encryption(Tenant, Gid, Epoch, Uid, Timeout) of
                {ok, {ok, Kind, _, _, _}, _} when Kind =:= committed; Kind =:= duplicate ->
                    {journal, Epoch};
                _ ->
                    {error, unavailable}
            catch
                error:undef -> {error, unavailable};
                exit:_ -> {error, unavailable}
            end;
        _ ->
            {error, unavailable}
    end.

project_encryption(Gid, Epoch) ->
    try
        elib_pg_journal_role:with_journal_role_projection_tx(fun(Conn) ->
            msg_journal_c2g_cutover_repo:project_encryption_tx(Conn, Gid, Epoch)
        end)
    of
        ok -> {ok, 1};
        _ -> {error, unavailable}
    catch
        Class:Reason ->
            ?ERROR_LOG([group_encryption_projection_failed, Gid, Class, Reason]),
            {error, unavailable}
    end.

%% @doc 按 ID 更新群组
%% @return {ok, Count} | {error, Reason}
-spec update_by_id(integer(), map()) -> {ok, integer()} | {error, any()}.
update_by_id(Gid, Data) ->
    %% T7 归档写守卫（P0 收口）：群资料更新（开启加密走 set_e2ee_mode/3）
    %% 与守卫同事务（{group, Gid} → workspace 行锁）；personal 群直通。
    case
        workspace_guard:write_tx({group, Gid}, fun(Conn) ->
            group_repo:update_by_id_tx(Conn, Gid, Data)
        end)
    of
        {rollback, unavailable} -> {error, unavailable};
        Result -> Result
    end.

-spec edit_with_notice(pos_integer(), pos_integer(), map()) -> {ok, map()} | {error, term()}.
edit_with_notice(Uid, Gid, Data) ->
    edit_notice_transaction(Gid, fun(Conn) -> stage_group_edit(Conn, Uid, Gid, Data) end).

%% Caller verifies groups:update and binds Admin to the authenticated session.
-spec edit_by_admin(pos_integer(), pos_integer(), map()) -> {ok, map()} | {error, term()}.
edit_by_admin(Admin, Gid, Data) when is_integer(Admin), Admin > 0, is_integer(Gid), Gid > 0 ->
    edit_notice_transaction(Gid, fun(Conn) ->
        case group_notice_repo:edit_members_tx(Conn, Gid, 0) of
            {ok, Members} -> write_group_edit(Conn, 0, Gid, Data, Members);
            {error, _} = Error -> Error
        end
    end);
edit_by_admin(_, _, _) ->
    {error, invalid_admin_group_edit}.

edit_notice_transaction(Gid, Work) ->
    case
        workspace_guard:write_tx({group, Gid}, fun(Conn) ->
            ok = micro_community_access_repo:lock_group_tx(Conn, Gid),
            Work(Conn)
        end)
    of
        {rollback, Reason} -> {error, Reason};
        {error, {after_commit_failed, {ok, _} = Committed, _}} -> Committed;
        Result -> Result
    end.

stage_group_edit(Conn, Uid, Gid, Data) ->
    case group_notice_repo:edit_members_tx(Conn, Gid, Uid) of
        {ok, Members} ->
            case
                [
                    {Epoch, Version}
                 || #{
                        <<"user_id">> := Actor,
                        <<"role">> := Role,
                        <<"journal_epoch">> := Epoch,
                        <<"journal_member_version">> := Version
                    } <- Members,
                    Actor =:= Uid,
                    ?IS_OWNER_OR_VICE_OWNER(Role)
                ]
            of
                [{Epoch, Version}] ->
                    case msg_journal_c2g_cutover_repo:current_member(Gid, Uid, Epoch, Version) of
                        ok -> write_group_edit(Conn, Uid, Gid, Data, Members);
                        {error, _} = Error -> Error
                    end;
                [] ->
                    {error, <<"只有群主或副群主才能修改群信息"/utf8>>}
            end;
        {error, _} = Error ->
            Error
    end.

write_group_edit(Conn, Uid, Gid, Data, Members) ->
    Updated = (maps:without([group_edit_revision, <<"group_edit_revision">>], Data))#{
        updated_at => elib_dt:now()
    },
    case group_repo:update_by_id_tx(Conn, Gid, Updated) of
        {ok, 1} ->
            {Revision, Payload} = group_edit_snapshot(Conn, Gid),
            case
                maps:with(
                    [title, avatar, introduction, <<"title">>, <<"avatar">>, <<"introduction">>],
                    Updated
                )
            of
                #{} = Fields when map_size(Fields) =:= 0 -> {ok, Payload};
                _ -> stage_group_edit_snapshot(Conn, Uid, Members, Payload, Revision)
            end;
        {ok, 0} ->
            {error, group_not_found};
        {error, _} = Error ->
            Error
    end.

%% The enclosing OA transaction already holds the group lock and authorized the write.
-spec stage_external_edit_notice_tx(pid(), pos_integer()) -> ok.
stage_external_edit_notice_tx(Conn, Gid) ->
    Members = group_edit_value(group_notice_repo:edit_members_tx(Conn, Gid, 0)),
    {Revision, Payload} = group_edit_snapshot(Conn, Gid),
    {ok, _} = stage_group_edit_snapshot(Conn, 0, Members, Payload, Revision),
    ok.

group_edit_snapshot(Conn, Gid) ->
    #{<<"group_edit_revision">> := Revision} =
        Snapshot =
        group_edit_value(group_repo:editable_snapshot_tx(Conn, Gid)),
    {Revision, Snapshot#{
        <<"gid">> => Gid, <<"group_edit_revision">> => integer_to_binary(Revision)
    }}.

stage_group_edit_snapshot(Conn, Uid, Members, Payload, Revision) when Revision > 0 ->
    Key = integer_to_binary(Revision),
    Recipients = [
        {Member, #{
            <<"notice_member_generation">> => Generation + Version - 1,
            <<"group_edit_epoch">> => Epoch,
            <<"group_edit_member_version">> => Version,
            <<"group_edit_standalone">> => Personal andalso Epoch > 0
        }}
     || #{
            <<"user_id">> := Member,
            <<"generation_no">> := Generation,
            <<"journal_epoch">> := Epoch,
            <<"journal_member_version">> := Version,
            <<"personal_unbound">> := Personal
        } <- Members
    ],
    case
        msg_s2c_ds:send_tx(
            Conn,
            Uid,
            Recipients,
            <<"group_edit">>,
            Payload,
            <<"group-edit:", Key/binary>>
        )
    of
        ok -> {ok, Payload};
        {error, Reason} -> throw({abort_tx, Reason})
    end;
stage_group_edit_snapshot(_, _, _, _, _) ->
    throw({abort_tx, group_edit_revision_unavailable}).

group_edit_value({ok, Value}) -> Value;
group_edit_value({error, Reason}) -> throw({abort_tx, Reason}).

%% @doc 插入群组记录
%% @return {ok, _} | {error, Reason}
-spec insert(map()) -> {ok, any()} | {error, any()}.
insert(Data) ->
    Tb = group_repo:tablename(),
    elib_pg:insert(Tb, Data).

%% @doc 分页查询我拥有的群（attr=owner）
%% W07.a（C2 个人群）：可带服务端 q（授权交集内 title ILIKE）；
%% 稳定排序 created_at DESC, id DESC（tie-break，防同刻创建翻页漏重）。
-spec page_by_owner(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_by_owner(OwnerUid, Page, Size) ->
    page_by_owner(OwnerUid, Page, Size, <<>>).

page_by_owner(OwnerUid, Page, Size, Q) ->
    Tb = group_repo:tablename(),
    Where = title_q_where(#{status => 1, owner_uid => OwnerUid}, Q),
    elib_pg:page_with_total(
        Tb, <<"*">>, Where, <<"created_at DESC, id DESC">>, Page, Size
    ).

%% @doc 分页查询我加入的群（attr=join，排除自己是群主的）
-spec page_joined(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_joined(Uid, Page, Size) ->
    page_joined(Uid, Page, Size, <<>>).

page_joined(Uid, Page, Size, Q) ->
    GTb = group_repo:tablename(),
    Tb = joined_groups_from_sql(GTb),
    Where0 = #{
        <<"g.status">> => 1,
        <<"m.status">> => 1,
        <<"m.user_id">> => Uid,
        <<"g.owner_uid">> => {op, <<"!=">>, Uid}
    },
    Where = title_q_where(Where0, Q, <<"g.title">>),
    %% W07.a（C2）：稳定 created_at,id tie-break（原 g.id desc 对同刻创建
    %% 的群翻页会漏/重）。
    elib_pg:page_with_total(Tb, <<"g.*">>, Where, <<"g.created_at DESC, g.id DESC">>, Page, Size).

%% @doc 分页查询我管理的群（attr=manager，群主/副群主/管理员）
-spec page_managed(integer(), pos_integer(), pos_integer()) -> {ok, map()} | {error, any()}.
page_managed(Uid, Page, Size) ->
    page_managed(Uid, Page, Size, <<>>).

page_managed(Uid, Page, Size, Q) ->
    GTb = group_repo:tablename(),
    Tb = joined_groups_from_sql(GTb),
    Where0 = #{
        <<"g.status">> => 1,
        <<"__or">> =>
            [
                #{<<"g.owner_uid">> => Uid},
                #{
                    <<"m.status">> => 1,
                    <<"m.user_id">> => Uid,
                    <<"m.role">> => {op, <<">=">>, 3}
                }
            ]
    },
    Where = title_q_where(Where0, Q, <<"g.title">>),
    elib_pg:page_with_total(Tb, <<"g.*">>, Where, <<"g.created_at DESC, g.id DESC">>, Page, Size).

%% W07.b（C2 个人群 cursor 协议）：id keyset 分页（id 唯一不可变 →
%% 全扫描无漏/重；展示排序仍 created_at DESC, id DESC）。游标协议的
%% 上界由签名游标（list_cursor）承载，DS 只接受已解析的数值上界。
%% WHERE 为常量片段（与 W07.a offset 页同一授权交集）+ 可选 q 片段，
%% 不走通用 Where-map 渲染（build_select 不支持 __or 组合）。
-spec page_by_owner_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_by_owner_keyset(Uid, BeforeId, Limit, Q) ->
    Tb = group_repo:tablename(),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", Tb/binary, " g",
            " WHERE g.status = 1 AND g.owner_uid = $1 AND g.id < $2", QSql/binary,
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

joined_groups_from_sql(GroupTable) ->
    MemberTable = group_member_repo:tablename(),
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"m.group_id">>, <<"m.user_id">>),
    <<GroupTable/binary, " g LEFT JOIN ", MemberTable/binary, " m ON g.id = m.group_id AND ",
        Active/binary>>.

-spec page_joined_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_joined_keyset(Uid, BeforeId, Limit, Q) ->
    GTb = group_repo:tablename(),
    From = joined_groups_from_sql(GTb),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", From/binary,
            " WHERE g.status = 1 AND m.status = 1 AND m.user_id = $1", " AND g.owner_uid <> $1",
            QSql/binary,
            " AND g.id < $2"
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

-spec page_managed_keyset(integer(), integer(), pos_integer(), binary()) ->
    {ok, list(map())} | {error, any()}.
page_managed_keyset(Uid, BeforeId, Limit, Q) ->
    GTb = group_repo:tablename(),
    From = joined_groups_from_sql(GTb),
    {QSql, Params} = q_clause(Q, 4),
    Sql =
        <<"SELECT g.* FROM ", From/binary,
            " WHERE g.status = 1 AND (g.owner_uid = $1 OR (m.status = 1",
            " AND m.user_id = $1 AND m.role >= 3))", QSql/binary,
            " AND g.id < $2"
            " ORDER BY g.created_at DESC, g.id DESC LIMIT $3">>,
    elib_pg:query(Sql, [Uid, BeforeId, Limit | Params]).

%% q 片段：空 q → {<<>>, []}；非空 → {" AND g.title ILIKE $N", [pattern]}
%% （trim/64 截断/escape_like 与 W07.a offset 页同一定义）。
-spec q_clause(binary(), pos_integer()) -> {binary(), [binary()]}.
q_clause(Q, _N) when is_binary(Q), Q =:= <<>> ->
    {<<>>, []};
q_clause(Q, N) when is_binary(Q) ->
    Q2 = elib_str:trunc(string:trim(Q), 64),
    case Q2 of
        <<>> ->
            {<<>>, []};
        _ ->
            Pattern = <<"%", (elib_pg:escape_like(Q2))/binary, "%">>,
            NBin = elib_cnv:safe_to_binary(N),
            {<<" AND g.title ILIKE $", NBin/binary>>, [Pattern]}
    end.

%% W07.a（C2 个人群）：可选服务端搜索词。q 为空原样返回；非空在**授权
%% 交集内**追加 title ILIKE（escape_like 防通配注入）。q 只会缩小结果，
%% 绝不放宽授权。
-spec title_q_where(map(), binary()) -> map().
title_q_where(Where, Q) -> title_q_where(Where, Q, <<"title">>).

-spec title_q_where(map(), binary(), binary()) -> map().
title_q_where(Where, Q, _Col) when is_binary(Q), Q =:= <<>> ->
    Where;
title_q_where(Where, Q, Col) when is_binary(Q) ->
    Q2 = elib_str:trunc(string:trim(Q), 64),
    case Q2 of
        <<>> ->
            Where;
        _ ->
            Pattern = <<"%", (elib_pg:escape_like(Q2))/binary, "%">>,
            Where#{Col => {op, <<"ILIKE">>, Pattern}}
    end.

%% ===================================================================
%% 聚合加载/保存（group_agg 聚合根 I/O 外壳）
%% Q05 盘点确认：生产通知路径不经聚合接线（logic 事务成功后 publish），
%% 本组函数保留为 SERVICE_PATTERN 外壳参考，无生产调用方。
%% SERVICE_PATTERN 的 I/O 外壳：load=读、save=写，经 Repo 层落库。
%% ===================================================================

%% @doc 加载群组聚合根：读 group 行 → 字段映射 → group_agg:rehydrate。
%% 群组不存在（空 map）返回 {error, group_not_found}。
-spec load_aggregate(integer()) -> {ok, group_agg:t()} | {error, group_not_found}.
load_aggregate(Gid) ->
    case group_repo:find_by_id(Gid, <<"id,owner_uid,member_count,type,status">>) of
        Row when is_map(Row), map_size(Row) > 0 ->
            {ok, group_agg:rehydrate(row_to_agg_map(Row))};
        _ ->
            {error, group_not_found}
    end.

%% @doc 保存群组聚合根：聚合状态 → group 更新行 → group_repo:update。
%% DS 层经 Repo 落库，不直调 elib_pg。
-spec save_aggregate(group_agg:t()) ->
    {ok, non_neg_integer()} | {error, any()} | {rollback, term()}.
save_aggregate(Agg) ->
    group_repo:update(agg_to_row(Agg)).

%% ===================================================================
%% Internal Function Definitions
%% ===================================================================

%% @doc 纯映射：group 行 → group_agg:rehydrate 入参（列名归一 + status 码→atom）。
-spec row_to_agg_map(map()) -> map().
row_to_agg_map(Row) ->
    #{
        <<"group_id">> => maps:get(<<"id">>, Row),
        <<"owner">> => maps:get(<<"owner_uid">>, Row, 0),
        <<"member_count">> => maps:get(<<"member_count">>, Row, 0),
        <<"type">> => maps:get(<<"type">>, Row, undefined),
        <<"status">> => status_code_to_atom(maps:get(<<"status">>, Row, 1))
    }.

%% @doc 纯映射：group_agg 聚合 → group 更新行（id 主键 + status atom→码）。
-spec agg_to_row(group_agg:t()) -> map().
agg_to_row(Agg) ->
    #{
        <<"id">> => group_agg:id(Agg),
        <<"owner_uid">> => group_agg:owner(Agg),
        <<"member_count">> => group_agg:member_count(Agg),
        <<"status">> => status_atom_to_code(group_agg:status(Agg))
    }.

%% group 表 status 语义：1=active（有效）/ 0=dissolved（软删除）。
-spec status_code_to_atom(integer() | binary()) -> active | dissolved.
status_code_to_atom(0) -> dissolved;
status_code_to_atom(<<"0">>) -> dissolved;
status_code_to_atom(_) -> active.

-spec status_atom_to_code(active | dissolved) -> 0 | 1.
status_atom_to_code(dissolved) -> 0;
status_atom_to_code(active) -> 1.
