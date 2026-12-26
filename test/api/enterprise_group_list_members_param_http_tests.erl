%%% @doc P06b：INT-26 GET /groups（群列表）+ INT-27 GET /groups/{id}/members
%%% （群成员页）参数级真实 HTTP 集成测试（A1-d 缺口两 op 参数矩阵 0）。
%%%
%%% 断言基准 = handler/logic 实际行为（enterprise_group_handler/_logic +
%%% enterprise_internal_read_page 标准骨架）：
%%%  * INT-26（幂等 not_required）：valid 默认 → 200 {items,limit=50,...}
%%%    （item 键 group_id/workspace_id/title/member_count/created_at）；
%%%    **行集定义=本 App 归属群**（inner join enterprise_group_origin
%%%    application_id=$2，BE06 N-5）→ INT-04 建群在列而 harness grp_human
%%%    （无 origin 行）不在列——归属可见性断言；page_size 0/101/与 limit
%%%    同传/垃圾 cursor → 400；
%%%  * INT-27（幂等 not_required）：valid 默认 → 200 items 含 owner
%%%    user_id role=4（item 键 user_id/role/created_at；ASC 家族 status=1
%%%    only）；limit 单传 → 200；page_size 101/垃圾 cursor → 400；**游标
%%%    filter 绑定 group_id：同群复用 → 200，跨群复用 → 400**；未知群 →
%%%    404；非数字段 → 400。
%%%
%%% 载体：setup 经真实 INT-04 建两群——G_A（members=H1+H2，供 INT-27
%%% page_size=1 翻页出 next_cursor）与 G_B（members=H1，供跨群游标负例）。
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=.. INTBE02_INTTEST_PG_PASSWORD=..
%%% make eunit t=enterprise_group_list_members_param_http_tests`。
-module(enterprise_group_list_members_param_http_tests).

-include_lib("eunit/include/eunit.hrl").

-define(PATH_GROUPS, <<"/api/internal/v1/groups">>).

%%%===================================================================
%%% Suite
%%%===================================================================

group_list_members_matrix_test_() ->
    {timeout, 900, {setup, fun setup/0, fun teardown/1, fun build_cases/1}}.

setup() ->
    State0 = intbe02_sso_support:setup_all(),
    GidA =
        create_group(
            State0,
            <<"intapi-p06b-groups-a">>,
            [
                intbe02_http_support:fixture(ext_h1, State0),
                intbe02_http_support:fixture(ext_h2, State0)
            ],
            <<"intapi-p06b-setup-a">>
        ),
    GidB =
        create_group(
            State0,
            <<"intapi-p06b-groups-b">>,
            [intbe02_http_support:fixture(ext_h1, State0)],
            <<"intapi-p06b-setup-b">>
        ),
    State0#{gid_a => GidA, gid_b => GidB}.

teardown(State) ->
    intbe02_http_support:teardown_all(State).

build_cases(State) ->
    ok = intbe02_http_support:cover(<<"INT-26">>, State),
    ok = intbe02_http_support:cover(<<"INT-27">>, State),
    [
        %% ---- INT-26 群列表 ----
        {<<"INT-26-PARAM-001 valid defaults -> 200 limit=50 + page shape">>, fun() ->
            t26_valid(State)
        end},
        {<<"INT-26-PARAM-002 row set = app-owned groups (origin join)">>, fun() ->
            t26_app_owned_scope(State)
        end},
        {<<"INT-26-PARAM-003 page_size 0 -> 400 invalid_request">>, fun() ->
            t26_ps_zero(State)
        end},
        {<<"INT-26-PARAM-004 page_size 101 -> 400 invalid_request">>, fun() ->
            t26_ps_over(State)
        end},
        {<<"INT-26-PARAM-005 page_size + limit together -> 400">>, fun() ->
            t26_alias_combo(State)
        end},
        {<<"INT-26-PARAM-006 garbage cursor -> 400 invalid_request">>, fun() ->
            t26_bad_cursor(State)
        end},

        %% ---- INT-27 群成员页 ----
        {<<"INT-27-PARAM-001 valid defaults -> 200 + owner role=4 row">>, fun() ->
            t27_valid(State)
        end},
        {<<"INT-27-PARAM-002 limit=1 alias -> 200 first page">>, fun() ->
            t27_limit_alias(State)
        end},
        {<<"INT-27-PARAM-003 page_size 101 -> 400 invalid_request">>, fun() ->
            t27_ps_over(State)
        end},
        {<<"INT-27-PARAM-004 garbage cursor -> 400 invalid_request">>, fun() ->
            t27_bad_cursor(State)
        end},
        {<<"INT-27-PARAM-005 same-group cursor reuse -> 200">>, fun() ->
            t27_cursor_same_group(State)
        end},
        {<<"INT-27-PARAM-006 cross-group cursor -> 400 (filter binding)">>, fun() ->
            t27_cursor_cross_group(State)
        end},
        {<<"INT-27-PARAM-007 unknown group -> 404 resource_not_found">>, fun() ->
            t27_unknown(State)
        end},
        {<<"INT-27-PARAM-008 non-numeric group_id -> 400 invalid_request">>, fun() ->
            t27_non_numeric(State)
        end}
    ].

%%%===================================================================
%%% INT-26
%%%===================================================================

t26_valid(State) ->
    R = get_qs(State, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-26-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    lists:foreach(
        fun(Item) ->
            lists:foreach(
                fun(Key) -> ?assert(maps:is_key(Key, Item), {item_field_missing, Key}) end,
                [
                    <<"group_id">>,
                    <<"workspace_id">>,
                    <<"title">>,
                    <<"member_count">>,
                    <<"created_at">>
                ]
            )
        end,
        maps:get(<<"items">>, Json)
    ),
    ok.

t26_app_owned_scope(State) ->
    %% R06 行集=org 域（绑定 org 全量 active workspace-scope 群，与 INT-28
    %% projects 同判）：INT-04 建群 G_A 与 harness grp_human（人类自建）均在列
    GidA = maps:get(gid_a, State),
    HumanGid = intbe02_http_support:fixture(grp_human, State),
    R = get_qs(State, <<"?page_size=100">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-26-PARAM-002">>, r, R}),
    Ids = [maps:get(<<"group_id">>, I) || I <- maps:get(<<"items">>, json(R))],
    ?assert(lists:member(GidA, Ids), {app_group_missing, GidA}),
    ?assert(lists:member(HumanGid, Ids), {human_group_missing, HumanGid}),
    ok.

t26_ps_zero(State) ->
    R = get_qs(State, <<"?page_size=0">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-26-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t26_ps_over(State) ->
    R = get_qs(State, <<"?page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-26-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t26_alias_combo(State) ->
    R = get_qs(State, <<"?page_size=10&limit=20">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-26-PARAM-005">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t26_bad_cursor(State) ->
    R = get_qs(State, <<"?cursor=garbage-cursor-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-26-PARAM-006">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% INT-27
%%%===================================================================

t27_valid(State) ->
    GidA = maps:get(gid_a, State),
    R = members(State, GidA, <<"">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-27-PARAM-001">>, r, R}),
    Json = json(R),
    lists:foreach(
        fun(Key) -> ?assert(maps:is_key(Key, Json), {field_missing, Key}) end,
        [<<"items">>, <<"limit">>, <<"has_more">>, <<"next_cursor">>]
    ),
    ?assertEqual(50, maps:get(<<"limit">>, Json)),
    %% R06 腿迁移：owner=EXT_H1 → PRIN_A（sso 种子映射 ext_h1→prin_a）
    OwnerUid = intbe02_http_support:fixture(prin_a, State),
    [OwnerRow] =
        [
            M
         || M <- maps:get(<<"items">>, Json), maps:get(<<"user_id">>, M) =:= OwnerUid
        ],
    ?assertEqual(4, maps:get(<<"role">>, OwnerRow), {owner_role, OwnerRow}),
    ?assert(maps:is_key(<<"created_at">>, OwnerRow)),
    ok.

t27_limit_alias(State) ->
    GidA = maps:get(gid_a, State),
    R = members(State, GidA, <<"?limit=1">>),
    ?assertEqual(200, maps:get(status, R), {case_id, <<"INT-27-PARAM-002">>, r, R}),
    Json = json(R),
    ?assertEqual(1, maps:get(<<"limit">>, Json)),
    ?assert(length(maps:get(<<"items">>, Json)) =< 1),
    ok.

t27_ps_over(State) ->
    GidA = maps:get(gid_a, State),
    R = members(State, GidA, <<"?page_size=101">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-27-PARAM-003">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t27_bad_cursor(State) ->
    GidA = maps:get(gid_a, State),
    R = members(State, GidA, <<"?cursor=garbage-cursor-not-signed">>),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-27-PARAM-004">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

t27_cursor_same_group(State) ->
    %% G_A 双成员+page_size=1 → next_cursor 必非空；同群复用 → 200
    GidA = maps:get(gid_a, State),
    R1 = members(State, GidA, <<"?page_size=1">>),
    ?assertEqual(200, maps:get(status, R1), {first_page, R1}),
    Json1 = json(R1),
    ?assertEqual(true, maps:get(<<"has_more">>, Json1), {should_have_more, Json1}),
    NC = maps:get(<<"next_cursor">>, Json1),
    ?assert(is_binary(NC) andalso NC =/= <<>>, {cursor_missing, Json1}),
    Enc = qs_encode(NC),
    R2 = members(State, GidA, <<"?page_size=1&cursor=", Enc/binary>>),
    ?assertEqual(200, maps:get(status, R2), {case_id, <<"INT-27-PARAM-005">>, r, R2}),
    ok.

t27_cursor_cross_group(State) ->
    %% 游标 filter 绑定 group_id：G_A 的 cursor 打 G_B → 400（跨群必拒）
    GidA = maps:get(gid_a, State),
    GidB = maps:get(gid_b, State),
    R1 = members(State, GidA, <<"?page_size=1">>),
    ?assertEqual(200, maps:get(status, R1), {first_page, R1}),
    NC = maps:get(<<"next_cursor">>, json(R1)),
    ?assert(is_binary(NC) andalso NC =/= <<>>, {cursor_missing, json(R1)}),
    Enc = qs_encode(NC),
    R2 = members(State, GidB, <<"?page_size=1&cursor=", Enc/binary>>),
    ?assertEqual(400, maps:get(status, R2), {case_id, <<"INT-27-PARAM-006">>, r, R2}),
    ?assertEqual(<<"invalid_request">>, error_code(R2)),
    ok.

t27_unknown(State) ->
    R = members(State, 995300999, <<"">>),
    ?assertEqual(404, maps:get(status, R), {case_id, <<"INT-27-PARAM-007">>, r, R}),
    ?assertEqual(<<"resource_not_found">>, error_code(R)),
    ok.

t27_non_numeric(State) ->
    Headers = intbe02_sso_support:sys_headers(State),
    R =
        intbe02_http_support:http(
            maps:get(port, State),
            <<"GET">>,
            <<?PATH_GROUPS/binary, "/abc/members">>,
            #{},
            Headers
        ),
    ?assertEqual(400, maps:get(status, R), {case_id, <<"INT-27-PARAM-008">>, r, R}),
    ?assertEqual(<<"invalid_request">>, error_code(R)),
    ok.

%%%===================================================================
%%% Helpers
%%%===================================================================

create_group(State, Title, Members, IdemKey) ->
    Body = #{
        <<"workspace_id">> => intbe02_http_support:fixture(ws_a1, State),
        <<"title">> => Title,
        <<"members">> => Members
    },
    Headers = maps:merge(
        intbe02_sso_support:sys_headers(State),
        intbe02_http_support:idem(IdemKey)
    ),
    CR =
        intbe02_http_support:http(
            maps:get(port, State), <<"POST">>, ?PATH_GROUPS, Body, Headers
        ),
    {ok, Json} =
        case maps:get(status, CR) of
            200 -> {ok, jsone:decode(maps:get(body, CR))};
            S -> erlang:error({setup_create_failed, S, maps:get(body, CR)})
        end,
    maps:get(<<"group_id">>, Json).

members(State, GroupId, Qs) ->
    Headers = intbe02_sso_support:sys_headers(State),
    GidBin = integer_to_binary(GroupId),
    Path = <<?PATH_GROUPS/binary, "/", GidBin/binary, "/members", Qs/binary>>,
    intbe02_http_support:http(maps:get(port, State), <<"GET">>, Path, #{}, Headers).

%% 游标值 percent-encode 后拼 query string（unreserved 集合外一律编码）
qs_encode(Bin) ->
    qs_encode(Bin, <<>>).

qs_encode(<<C, Rest/binary>>, Acc) ->
    Enc = qs_char(C),
    qs_encode(Rest, <<Acc/binary, Enc/binary>>);
qs_encode(<<>>, Acc) ->
    Acc.

qs_char(C) when
    (C >= $a andalso C =< $z) orelse
        (C >= $A andalso C =< $Z) orelse
        (C >= $0 andalso C =< $9) orelse
        C =:= $- orelse C =:= $_ orelse C =:= $. orelse C =:= $~
->
    <<C>>;
qs_char(C) ->
    <<$%, (hexdig(C bsr 4)), (hexdig(C band 15))>>.

hexdig(N) when N < 10 ->
    $0 + N;
hexdig(N) ->
    $A + N - 10.

get_qs(State, Qs) ->
    Headers = intbe02_sso_support:sys_headers(State),
    intbe02_http_support:http(
        maps:get(port, State), <<"GET">>, <<?PATH_GROUPS/binary, Qs/binary>>, #{}, Headers
    ).

error_code(R) ->
    Error = maps:get(<<"error">>, jsone:decode(maps:get(body, R))),
    maps:get(<<"code">>, Error).

json(R) ->
    jsone:decode(maps:get(body, R)).
