-module(group_notice_retired_authority_tests).
-include_lib("eunit/include/eunit.hrl").
-include("error_code.hrl").
-export([seed_notice/2, allowed/5, denied/4, admin_allowed/2, admin_denied/3]).

read_authority_preserves_payload_and_denies_retirement_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Notice = #{<<"group_id">> => 101, <<"id">> => 7, <<"body">> => <<"retire-test">>},
        Page = #{total => 1, list => [Notice]},
        Marked = Notice#{<<"read_count">> => 1},
        pure_mock_fixture:with_mocks([
            {group_member_ds, [
                {find_by_gid_and_uid, 3, fun
                    (101, 42, <<"id">>) -> #{<<"id">> => 9};
                    (101, 43, <<"id">>) -> #{}
                end},
                {is_receipt_member, 2, fun(101, 42) -> true end}
            ]},
            {group_notice_ds, [
                {list_by_group_id, 3, fun(101, 1, 20) -> {ok, {1, [Notice]}} end},
                {find_by_id, 1, fun(7) -> {ok, Notice}; (8) -> {error, not_found} end},
                {page, 5, fun(101, _, <<"expired_at desc">>, 1, 20) -> {ok, Page} end},
                {latest_published, 2, fun(101, _) -> {ok, [Notice]} end},
                {mark_as_read, 1, fun(7) -> {ok, Marked} end}
            ]}
        ], fun() ->
            Reads = [
                {fun(U) -> group_notice_logic:list(U, 101, 1, 20) end, {ok, {1, [Notice]}}},
                {fun(U) -> group_notice_logic:detail(U, 7) end, {ok, Notice}},
                {fun(U) -> group_notice_logic:page(U, 101, 1, 20) end, {ok, Page}},
                {fun(U) -> group_notice_logic:latest_published(U, 101) end, {ok, [Notice]}},
                {fun(U) -> group_notice_logic:mark_as_read(U, 7) end, {ok, Marked}}
            ],
            lists:foreach(fun({Read, Expected}) ->
                meck:expect(group_member_ds, is_receipt_member, fun(101, 42) -> true end),
                ?assertEqual(Expected, Read(42)),
                ?assertEqual({error, ?ERR_NOT_GROUP_MEMBER}, Read(43)),
                %% Retained raw member row before PG tombstone; Ra denies.
                meck:expect(group_member_ds, is_receipt_member, fun(101, 42) -> false end),
                ?assertEqual({error, ?ERR_NOT_GROUP_MEMBER}, Read(42)),
                %% Retirement between first authorization and disclosure.
                meck:expect(group_member_ds, is_receipt_member, [101, 42],
                    meck:seq([true, false])),
                ?assertEqual({error, ?ERR_NOT_GROUP_MEMBER}, Read(42))
            end, Reads),
            ?assertEqual(2, meck:num_calls(group_notice_ds, mark_as_read, 1)),
            meck:expect(group_member_ds, is_receipt_member, fun(101, 42) -> true end),
            meck:expect(group_notice_ds, mark_as_read, fun(7) -> skipped end),
            ?assertEqual({ok, Notice}, group_notice_logic:mark_as_read(42, 7)),
            ?assertEqual({error, ?ERR_NOT_FOUND}, group_notice_logic:detail(42, 8)),
            ?assertEqual({error, ?ERR_NOT_FOUND}, group_notice_logic:mark_as_read(42, 8))
        end)
    end).

admin_preserves_role_and_requires_live_group_test_() ->
    pure_mock_fixture:isolated(fun() ->
        pure_mock_fixture:with_mocks([
            {group_member_ds, [
                {get_member_info, 3, fun
                    (101, 42, <<"role">>) -> {ok, #{<<"role">> => 4}};
                    (101, 43, <<"role">>) -> {ok, #{<<"role">> => 1}};
                    (101, 44, <<"role">>) -> {error, not_found}
                end},
                {is_receipt_member, 2, fun(101, 42) -> true end}
            ]},
            {group_notice_ds, [
                {find_by_id, 1, fun(7) -> {ok, #{<<"group_id">> => 101}} end},
                {insert, 1, fun(_) -> {ok, 8} end},
                {update, 2, fun(7, _) -> {ok, 7} end},
                {pin, 1, fun(7) -> ok end},
                {unpin, 1, fun(7) -> ok end},
                {soft_delete, 1, fun(7) -> ok end}
            ]}
        ], fun() ->
            Calls = [
                {fun(U) -> group_notice_logic:insert(U, #{group_id => 101, user_id => U}) end,
                    {ok, 8}, insert, 1},
                {fun(U) -> group_notice_logic:update(U, 7, #{title => <<"changed">>}) end,
                    {ok, 7}, update, 2},
                {fun(U) -> group_notice_logic:pin(U, 7) end, ok, pin, 1},
                {fun(U) -> group_notice_logic:unpin(U, 7) end, ok, unpin, 1},
                {fun(U) -> group_notice_logic:delete(U, 7) end, ok, soft_delete, 1}
            ],
            lists:foreach(fun({Call, Expected, Write, Arity}) ->
                meck:expect(group_member_ds, is_receipt_member, fun(101, 42) -> true end),
                ?assertEqual(Expected, Call(42)),
                ?assertEqual({error, ?ERR_GROUP_PERMISSION_DENIED}, Call(43)),
                ?assertEqual({error, ?ERR_NOT_GROUP_MEMBER}, Call(44)),
                meck:expect(group_member_ds, is_receipt_member, fun(101, 42) -> false end),
                ?assertEqual({error, ?ERR_GROUP_PERMISSION_DENIED}, Call(42)),
                ?assertEqual(1, meck:num_calls(group_notice_ds, Write, Arity))
            end, Calls)
        end)
    end).

%% Invoked in the separate, existing owned marker peer, alongside its
%% signed native roster lifecycle, without another test DB or Journal.
seed_notice(Group, Owner) ->
    {ok, Notice} = group_notice_ds:insert(#{
        group_id => Group, user_id => Owner, title => <<"retired authority">>,
        body => <<"retired-authority-body">>, status => 1,
        expired_at => <<"2099-12-31T23:59:59Z">>, created_at => elib_dt:now()
    }),
    Notice.

%% Real isolated PG and ordinary logic/transactions. Avoid the unrelated
%% HTTP rate limiter when exercising five writes in one test phase.
admin_allowed(Group, Owner) ->
    {ok, Draft} = group_notice_logic:insert(Owner, draft(Group, Owner)),
    {ok, Draft} = group_notice_logic:update(Owner, Draft, #{title => <<"edited draft">>}),
    ok = group_notice_logic:pin(Owner, Draft),
    {ok, #{<<"pinned">> := true, <<"title">> := <<"edited draft">>}} =
        group_notice_ds:find_by_id(Draft),
    ok = group_notice_logic:unpin(Owner, Draft),
    {ok, #{<<"pinned">> := false}} = group_notice_ds:find_by_id(Draft),
    ok = group_notice_logic:delete(Owner, Draft),
    {error, not_found} = group_notice_ds:find_by_id(Draft),
    ok.

admin_denied(Group, Notice, Actor) ->
    Before = notice_rows(Group),
    Calls = [
        fun() -> group_notice_logic:insert(Actor, draft(Group, Actor)) end,
        fun() -> group_notice_logic:update(Actor, Notice, #{title => <<"forbidden edit">>}) end,
        fun() -> group_notice_logic:pin(Actor, Notice) end,
        fun() -> group_notice_logic:unpin(Actor, Notice) end,
        fun() -> group_notice_logic:delete(Actor, Notice) end
    ],
    Expected =
        case group_member_ds:get_member_info(Group, Actor, <<"role">>) of
            {ok, _} -> {error, ?ERR_GROUP_PERMISSION_DENIED};
            {error, not_found} -> {error, ?ERR_NOT_GROUP_MEMBER}
        end,
    lists:foreach(fun(Call) -> ?assertEqual(Expected, Call()) end, Calls),
    ?assertEqual(Before, notice_rows(Group)).

draft(Group, Actor) ->
    #{group_id => Group, user_id => Actor, title => <<"authority draft">>,
        body => <<"draft">>, status => 0, expired_at => <<"2099-12-31T23:59:59Z">>,
        created_at => elib_dt:now()}.

notice_rows(Group) ->
    {ok, Rows} = elib_pg:query(
        <<"SELECT id,title,body,status,pinned,read_count,deleted_at,updated_at,edit_user_id ",
            "FROM public.group_notice WHERE group_id=$1 ORDER BY id">>, [Group]),
    Rows.

allowed(Port, Group, Notice, Headers, Body) ->
    [List, Detail, Page, Latest] = paths(Group, Notice),
    #{<<"items">> := [ListRow]} = payload(Port, List, Headers),
    DetailRow = payload(Port, Detail, Headers),
    #{<<"list">> := [PageRow]} = payload(Port, Page, Headers),
    [LatestRow] = payload(Port, Latest, Headers),
    lists:foreach(fun(Row) -> ?assertEqual(Body, maps:get(<<"body">>, Row)) end,
        [ListRow, DetailRow, PageRow, LatestRow]),
    ?assertEqual(Notice, elib_cnv:safe_to_integer(maps:get(<<"id">>, ListRow))),
    ?assertEqual(Notice, elib_cnv:safe_to_integer(maps:get(<<"id">>, DetailRow))),
    ?assertEqual(Notice, elib_cnv:safe_to_integer(maps:get(<<"notice_id">>, PageRow))),
    ?assertEqual(Notice, elib_cnv:safe_to_integer(maps:get(<<"notice_id">>, LatestRow))),
    Count = read_count(Notice),
    #{status := 200, body := #{<<"code">> := 0, <<"payload">> := Marked}} =
        mark_read(Port, Notice, Headers),
    ?assertEqual(Body, maps:get(<<"body">>, Marked)),
    ?assertEqual(Notice, elib_cnv:safe_to_integer(maps:get(<<"id">>, Marked))),
    ?assertEqual(Count + 1, read_count(Notice)).

denied(Port, Group, Notice, Headers) ->
    Count = read_count(Notice),
    lists:foreach(fun(Path) ->
        assert_denied(request(Port, Path, Headers))
    end, paths(Group, Notice)),
    assert_denied(mark_read(Port, Notice, Headers)),
    ?assertEqual(Count, read_count(Notice)).

assert_denied(#{status := 200, body := Body}) ->
    ?assertMatch(#{<<"code">> := ?ERR_NOT_GROUP_MEMBER}, Body),
    ?assertEqual(#{}, maps:get(<<"payload">>, Body, #{})).

mark_read(Port, Notice, Headers) ->
    rest_client:post(Port, <<"/api/v1/group/notice/mark_read">>,
        #{<<"notice_id">> => integer_to_binary(Notice)}, Headers).

read_count(Notice) ->
    {ok, [#{<<"read_count">> := Count}]} = elib_pg:query(
        <<"SELECT read_count FROM public.group_notice WHERE id=$1">>, [Notice]),
    true = is_integer(Count),
    Count.

paths(Group, Notice) ->
    Gid = integer_to_binary(Group),
    Id = integer_to_binary(Notice),
    [<<"/api/v1/group/notice/list?gid=", Gid/binary>>,
        <<"/api/v1/group/notice/detail?notice_id=", Id/binary>>,
        <<"/api/v1/group_notice/page?gid=", Gid/binary>>,
        <<"/api/v1/group_notice/latest?gid=", Gid/binary>>].

request(Port, Path, Headers) ->
    rest_client:request(Port, <<"GET">>, Path, <<>>, Headers).

payload(Port, Path, Headers) ->
    #{status := 200, body := #{<<"code">> := 0, <<"payload">> := Payload}} =
        request(Port, Path, Headers),
    Payload.
