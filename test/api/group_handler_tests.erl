-module(group_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

qrcode_issue_uses_authenticated_member_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [{method, 1, fun(req0) -> <<"POST">> end}]},
            {auth_ds, [{current_uid, 1, fun(_) -> 7 end}]},
            {elib_param, [{post, 1, fun(req0) -> #{<<"gid">> => <<"101">>} end}]},
            {group_logic, [
                {issue_qrcode_invite, 2, fun(7, 101) ->
                    {ok, #{<<"token">> => <<"server-token">>}}
                end}
            ]},
            {elib_response, [{success, 2, fun(_, Payload) -> Payload end}]}
        ],
        fun() ->
            ?assertEqual(
                #{<<"token">> => <<"server-token">>},
                group_handler:handle_action(qrcode_token, req0, #{})
            )
        end
    ).

qrcode_legacy_token_has_no_join_fallback_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {parse_qs, 1, fun(req0) ->
                    [
                        {<<"id">>, <<"101">>},
                        {<<"tk">>, <<"legacy-checksum">>},
                        {<<"exp">>, <<"4102444800000">>}
                    ]
                end}
            ]},
            {auth_ds, [{current_uid, 1, fun(_) -> 8 end}]},
            {group_logic, [
                {redeem_qrcode_invite, 3, fun(8, 101, <<"legacy-checksum">>) ->
                    {error, {403, <<"invalid invitation">>}}
                end}
            ]},
            {elib_response, [{error, 3, fun(_, _, Code) -> Code end}]}
        ],
        fun() ->
            ?assertEqual(403, group_handler:handle_action(qrcode, req0, #{}))
        end
    ).

action_contract_contains_current_actions_test() ->
    Source = read_group_handler_source(),
    lists:foreach(
        fun(Action) ->
            Pattern = <<"handle_action(", Action/binary, ", Req, State) ->">>,
            ?assert(binary:match(Source, Pattern) =/= nomatch)
        end,
        [
            <<"face2face">>,
            <<"face2face_save">>,
            <<"add">>,
            <<"edit">>,
            <<"dissolve">>,
            <<"detail">>,
            <<"transfer">>,
            <<"page">>,
            <<"msg_page">>,
            <<"qrcode">>
        ]
    ).

action_contract_excludes_legacy_actions_test() ->
    Source = read_group_handler_source(),
    ?assertEqual(nomatch, binary:match(Source, <<"handle_action(create, Req, State) ->">>)),
    ?assertEqual(nomatch, binary:match(Source, <<"handle_action(update, Req, State) ->">>)),
    ?assertEqual(nomatch, binary:match(Source, <<"handle_action(list, Req, State) ->">>)).

page_manager_uses_joined_query_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(req0) -> [{<<"attr">>, <<"manager">>}] end}
            ]},
            {elib_param, [
                {'page', 1, fun(req0) -> {1, 20} end}
            ]},
            {group_repo, [
                %% The real tablename carries the quoted reserved word.
                {'tablename', 0, fun() -> <<"public.\"group\"">> end}
            ]},
            {group_member_repo, [
                {'tablename', 0, fun() -> <<"public.group_member">> end}
            ]},
            {elib_pg, [
                {'page_with_total', 6, fun(Tb, Columns, Where, Order, Page, Size) ->
                    self() ! {page_query, Tb, Columns, Where, Order, Page, Size},
                    {ok, #{total => 1, list => [#{<<"id">> => 1001}]}}
                end}
            ]},
            {group_logic, [
                {'group_transfer', 1, fun(Item) -> Item#{<<"converted">> => true} end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Payload) ->
                    #{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = group_handler:handle_action(page, req0, #{current_uid => 12345}),
            Payload = maps:get(payload, Req),
            [Item] = maps:get(list, Payload),
            ?assertEqual(200, maps:get(response_status, Req)),
            ?assertEqual(true, maps:get(<<"converted">>, Item)),
            receive
                {page_query, Tb, Columns, Where, Order, Page, Size} ->
                    ?assertMatch(
                        {_, _},
                        binary:match(
                            Tb,
                            <<"public.\"group\" g LEFT JOIN public.group_member m ON g.id = m.group_id AND">>
                        )
                    ),
                    %% The active-member JOIN must fence revoked rows by the
                    %% current Journal cutover epoch; do not pin the whole SQL
                    %% fragment to incidental formatting.
                    ?assertMatch(
                        {_, _},
                        binary:match(
                            Tb,
                            <<"NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_revocation rv">>
                        )
                    ),
                    ?assertMatch(
                        {_, _},
                        binary:match(Tb, <<"gc.cutover_epoch=rv.cutover_epoch">>)
                    ),
                    ?assertMatch(
                        {_, _},
                        binary:match(Tb, <<"rv.user_id=m.user_id">>)
                    ),
                    ?assertEqual(<<"g.*">>, Columns),
                    %% W07.a：稳定 created_at,id tie-break 排序契约。
                    ?assertEqual(<<"g.created_at DESC, g.id DESC">>, Order),
                    ?assertEqual(1, Page),
                    ?assertEqual(20, Size),
                    ?assert(maps:is_key(<<"__or">>, Where))
            after 1000 ->
                ?assert(false)
            end
        end
    ).

page_unknown_attr_falls_back_to_owner_test_() ->
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {'parse_qs', 1, fun(req0) -> [{<<"attr">>, <<"unknown">>}] end}
            ]},
            {elib_param, [
                {'page', 1, fun(req0) -> {2, 10} end}
            ]},
            {group_repo, [
                {'tablename', 0, fun() -> <<"public.group">> end}
            ]},
            {elib_pg, [
                %% W07.a：page_with_total/6（Columns+稳定排序 Order 入参）。
                {'page_with_total', 6, fun(Tb, _Columns, Where, Order, Page, Size) ->
                    self() ! {owner_query, Tb, Where, Order, Page, Size},
                    {ok, #{total => 1, list => [#{<<"id">> => 2001}]}}
                end}
            ]},
            {group_logic, [
                {'group_transfer', 1, fun(Item) -> Item#{<<"owner_view">> => true} end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Payload) ->
                    #{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = group_handler:handle_action(page, req0, #{current_uid => 12345}),
            Payload = maps:get(payload, Req),
            [Item] = maps:get(list, Payload),
            ?assertEqual(true, maps:get(<<"owner_view">>, Item)),
            receive
                {owner_query, Tb, Where, Order, Page, Size} ->
                    ?assertEqual(<<"public.group">>, Tb),
                    ?assertEqual(#{status => 1, owner_uid => 12345}, Where),
                    %% W07.a：稳定排序契约。
                    ?assertEqual(<<"created_at DESC, id DESC">>, Order),
                    ?assertEqual(2, Page),
                    ?assertEqual(10, Size)
            after 1000 ->
                ?assert(false)
            end
        end
    ).

msg_page_preserves_atom_list_payload_test_() ->
    ?WITH_MECKS(
        [
            %% 显式放行 T5 边界守卫：本用例测 msg_page 的 to_id/转换语义，不测守卫
            %% （守卫 fail-closed 收口后，未 stub 会走 503 分支）
            {workspace_resolver, [
                {'guard_group_gid', 2, fun(_Uid, _Gid) -> ok end}
            ]},
            {cowboy_req, [
                {'parse_qs', 1, fun(req0) -> [{<<"gid">>, <<"101">>}] end}
            ]},
            {group_member_ds, [
                {'find_by_gid_and_uid', 3, fun(101, 12345, <<"id">>) -> #{<<"id">> => 1} end}
            ]},
            {elib_param, [
                {'int', 3, fun(last_time, req0, 0) -> {ok, 0} end},
                {'page', 1, fun(req0) -> {1, 20} end}
            ]},
            {msg_c2g_repo, [
                {'tablename', 0, fun() -> <<"public.msg_c2g">> end}
            ]},
            {msg_c2g_ds, [
                {'page', 3, fun(Where, Page, Size) ->
                    self() ! {msg_query, <<"public.msg_c2g">>, Where, Page, Size},
                    {ok, #{total => 1, list => [#{<<"msg_id">> => <<"m1">>}]}}
                end}
            ]},
            {group_logic, [
                {'group_transfer', 1, fun(Item) -> Item#{<<"converted">> => true} end}
            ]},
            {elib_response, [
                {'success', 2, fun(_Req, Payload) ->
                    #{response_status => 200, payload => Payload}
                end}
            ]}
        ],
        fun() ->
            Req = group_handler:handle_action(msg_page, req0, #{current_uid => 12345}),
            Payload = maps:get(payload, Req),
            [Item] = maps:get(list, Payload),
            ?assertEqual(true, maps:get(<<"converted">>, Item)),
            receive
                {msg_query, Tb, Where, Page, Size} ->
                    ?assertEqual(<<"public.msg_c2g">>, Tb),
                    %% msg_c2g 的群列是 to_id（历史缺陷：曾误用不存在的 to_groupid
                    %% 导致 SQL 失败被吞、API 恒 total=0）
                    ?assertEqual(#{to_id => 101}, Where),
                    ?assertEqual(1, Page),
                    ?assertEqual(20, Size)
            after 1000 ->
                ?assert(false)
            end
        end
    ).

read_group_handler_source() ->
    {ok, Bin} = file:read_file("src/api/group_handler.erl"),
    Bin.

qrcode_rejoin_card_preserves_exact_wal_generation_test_() ->
    Card = #{
        <<"id">> => 9,
        <<"group_id">> => 101,
        <<"user_id">> => 8,
        <<"journal_member_epoch">> => <<"3">>,
        <<"journal_member_version">> => <<"5">>
    },
    ?WITH_MECKS(
        [
            {cowboy_req, [
                {parse_qs, 1, fun(req0) ->
                    [{<<"id">>, <<"101">>}, {<<"tk">>, <<"signed-ticket">>}]
                end}
            ]},
            {auth_ds, [{current_uid, 1, fun(_) -> 8 end}]},
            {group_logic, [
                {redeem_qrcode_invite, 3, fun(8, 101, <<"signed-ticket">>) ->
                    {ok, journal_rejoined}
                end},
                {find_by_id, 2, fun(101, _) -> #{<<"id">> => 101} end},
                {find_rejoined_qrcode_member, 2, fun(101, 8) -> Card end},
                {group_transfer, 1, fun(Group) -> Group end}
            ]},
            {elib_response, [
                {success, 2, fun(_, Payload) -> Payload end},
                {error, 3, fun(_, _, Code) -> Code end}
            ]}
        ],
        fun() ->
            ?assertMatch(
                #{<<"group_member">> := Card},
                group_handler:handle_action(qrcode, req0, #{})
            ),
            meck:expect(group_logic, find_rejoined_qrcode_member, fun(101, 8) -> #{} end),
            ?assertEqual(503, group_handler:handle_action(qrcode, req0, #{})),
            ?assertEqual(0, meck:num_calls(group_logic, find_member, 2))
        end
    ).
