-module(enterprise_group_source_read_guard).
-moduledoc "企业群来源**读**门（R06 改判：org 绑定 + 存在性掩蔽；显式授权依赖已删除）。".
%%%
% enterprise_group_source_read_guard 是 INT-18 群详情 / INT-27 成员列表的
% 读门（logic 层；独立成模块以守住 enterprise_group_logic 的文件
% 行数 ratchet：已超限文件只许缩小）。
%
% 判定（R06 IMBOY_Internal_API_ROOT，契约 §5 显式授权依赖删除）：读权 =
% org 绑定 + 目标一致性——locate_group/members_gate 已按绑定 org 定位，
% 跨 org 目标在定位层即 resource_not_found/group_not_found（与不存在的群
% 字节级同响应，不泄露存在性，AC-I3-2 语义保持）。既有
% enterprise_group_source_grant creator|manage 现查全部移除；
% 历史 Application 域行为现状保持（非 internal 认证可达）——不加断言，ok 直通。
%
% 群定位经 Locator 注入（fun (Conn, GroupId) -> {ok, Group} |
% {error, {binary(), term()}}，enterprise_group_logic:locate_group/2 同形），
% 本模块不复制定位 SQL。
%%%

-export([
    assert_read_tx/4,
    members_gate_tx/4,
    member_page_tx/5
]).

-type scope() :: pos_integer() | {binary(), pos_integer()}.
-type gate() :: ok | {error, {binary(), term()}}.
-type locate_error() :: {error, {binary(), term()}}.

-export_type([scope/0, gate/0]).

%% @doc INT-18 来源读权断言（locate_group 之后调用）：org 绑定定位已由
%% 调用方完成（跨 org 在定位层 404 掩蔽）——本断言 R06 起恒 ok（显式授权
%% 依赖删除，契约 §5）。
-spec assert_read_tx(any(), integer(), pos_integer(), scope()) -> ok.
assert_read_tx(_Conn, _OrgId, _Gid, _Scope) ->
    ok.

%% @doc INT-27 前置门（cursor resolve 之后、成员分页之前调用）：
%% 仅 ibs_ 域做 locate_group + assert_read_tx（不存在/跨 org/无权统一
%% resource_not_found/group_not_found，不泄露存在性）；App 域 ok 直通
%%（现状：无 locate、无断言）。Locator 注入群定位（见模块注释；
%% enterprise_group_logic:locate_group/3 同形）。
-spec members_gate_tx(
    any(),
    map(),
    pos_integer(),
    fun((any(), pos_integer(), pos_integer()) -> {ok, map()} | locate_error())
) ->
    gate().
members_gate_tx(
    Conn,
    #{source_kind := integration_system, organization_id := OrgId} = Ctx,
    GroupId,
    Locator
) ->
    Scope = enterprise_source_scope:from_context(Ctx),
    case Locator(Conn, OrgId, GroupId) of
        {ok, Group} ->
            assert_read_tx(Conn, OrgId, maps:get(<<"id">>, Group), Scope);
        {error, _} = Err ->
            Err
    end;
members_gate_tx(_Conn, _Ctx, _GroupId, _Locator) ->
    ok.

%% ===================================================================
%% INT-27 分页组装（T06 自 enterprise_group_logic 原样迁入：
%% 行集/投影/游标语义零变化；INT-27 的 ibs_ 前置门见 members_gate_tx）
%% ===================================================================

%% @doc 成员分页（limit+1 探测 has_more；升序 keyset 语义不变）+ 信封组装。
-spec member_page_tx(any(), map(), pos_integer(), term(), pos_integer()) ->
    {ok, map()} | {error, {binary(), term()}}.
member_page_tx(Conn, Ctx, GroupId, Pivot, Limit) ->
    case enterprise_group_repo:internal_member_page_tx(Conn, GroupId, Pivot, Limit + 1) of
        {ok, Rows0} when length(Rows0) > Limit ->
            member_page_reply(Conn, Ctx, GroupId, lists:sublist(Rows0, Limit), Limit, true);
        {ok, Rows} ->
            member_page_reply(Conn, Ctx, GroupId, Rows, Limit, false);
        {error, Reason} ->
            {error, {<<"internal_error">>, Reason}}
    end.

-spec member_view_page(map()) -> map().
member_view_page(Row) ->
    #{
        <<"user_id">> => maps:get(<<"user_id">>, Row),
        <<"role">> => maps:get(<<"role">>, Row),
        <<"created_at">> => maps:get(<<"created_at">>, Row)
    }.

-spec member_page_reply(any(), map(), pos_integer(), [map()], pos_integer(), boolean()) ->
    {ok, map()}.
member_page_reply(_Conn, Ctx, GroupId, Rows, Limit, HasMore) ->
    Filter = #{<<"group_id">> => GroupId},
    Next =
        case HasMore andalso Rows =/= [] of
            true ->
                Last = lists:last(Rows),
                %% 升序 family：tie-breaker 是 group_member.id（投影外键，
                %% repo 行未携带时由 SQL 列补——internal_member_page_tx 已选 id）。
                Tuple = {maps:get(<<"created_at">>, Last), maps:get(<<"id">>, Last)},
                case
                    enterprise_internal_read_page:encode(
                        Ctx, <<"group_members">>, Filter, Tuple
                    )
                of
                    {ok, Cursor} -> Cursor;
                    {error, EncodeReason} -> erlang:error({cursor_encode_failed, EncodeReason})
                end;
            false ->
                null
        end,
    {ok, #{
        <<"items">> => [member_view_page(R) || R <- Rows],
        <<"limit">> => Limit,
        <<"has_more">> => HasMore,
        <<"next_cursor">> => Next
    }}.
