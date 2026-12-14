%%%-------------------------------------------------------------------
%%% #295 好友删除被拒绝时不得回成功（MOCK，不是围栏权威的证明）。
%%% 真实调用链 handler -> friend_logic -> friend_ds，只 mock friend_ds、
%%% 缓存与请求/响应边界。围栏权威不可用时 friend_ds:delete 回 {error, _}
%%% 且关系未变：接口必须回业务错误，并保留关系缓存，否则客户端本地移除、
%%% 刷新后好友又回来。
%%%-------------------------------------------------------------------
-module(friend_delete_refused_tests).
-include_lib("eunit/include/eunit.hrl").

-define(UID, 12345).
-define(FRIEND, 67890).
-define(UNAVAILABLE,
    {error, <<"service_unavailable">>, <<"服务暂不可用，请稍后重试"/utf8>>}
).
-define(LOGIC_MOCKS, [friend_ds, imboy_cache]).
-define(HANDLER_MOCKS, [elib_param, friend_logic, elib_response]).

refused_delete_test_() ->
    [
        {foreach, fun logic_setup/0, fun cleanup/1, [
            fun refused_delete_returns_business_error/0,
            fun refused_delete_keeps_relationship_cache/0,
            fun committed_delete_invalidates_both_directions/0
        ]},
        {foreach, fun handler_setup/0, fun cleanup/1, [
            fun handler_renders_business_error_for_refused_delete/0,
            fun handler_still_answers_success_without_relationship/0
        ]}
    ].

logic_setup() ->
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, ?LOGIC_MOCKS),
    meck:expect(imboy_cache, invalidate, fun(_Key) -> ok end).

handler_setup() ->
    lists:foreach(fun(M) -> meck:new(M, [no_link]) end, ?HANDLER_MOCKS),
    meck:expect(elib_param, post, fun(_Req) -> #{<<"uid">> => ?FRIEND} end),
    meck:expect(elib_response, success, fun(Req, Payload) -> Req#{result => {success, Payload}} end),
    meck:expect(elib_response, error, fun(Req, Msg, Code, Details) ->
        Req#{result => {error, Msg, Code, Details}}
    end).

cleanup(_) ->
    Mocks = ?LOGIC_MOCKS ++ ?HANDLER_MOCKS,
    Alive = [M || M <- Mocks, lists:member(M, meck:mocked())],
    lists:foreach(fun meck:unload/1, lists:reverse(Alive)).

refused_delete_returns_business_error() ->
    meck:expect(friend_ds, delete, fun(?UID, ?FRIEND) -> {error, journal_tenant_unavailable} end),
    ?assertEqual(?UNAVAILABLE, friend_logic:delete_friend(?UID, ?FRIEND)),
    ?assertEqual(
        ?UNAVAILABLE, friend_logic:delete_friend(?UID, integer_to_binary(?FRIEND))
    ).

refused_delete_keeps_relationship_cache() ->
    meck:expect(friend_ds, delete, fun(?UID, ?FRIEND) -> {error, {rollback, unavailable}} end),
    _ = friend_logic:delete_friend(?UID, ?FRIEND),
    ?assertEqual(0, meck:num_calls(imboy_cache, invalidate, '_')).

%% {ok, false}（没有关系可删）在 DS 层折叠为 ok：幂等成功保持不变。
committed_delete_invalidates_both_directions() ->
    meck:expect(friend_ds, delete, fun(?UID, ?FRIEND) -> ok end),
    ?assertEqual(ok, friend_logic:delete_friend(?UID, ?FRIEND)),
    ?assert(meck:called(imboy_cache, invalidate, [{is_friend, ?UID, ?FRIEND}])),
    ?assert(meck:called(imboy_cache, invalidate, [{is_friend, ?FRIEND, ?UID}])).

handler_renders_business_error_for_refused_delete() ->
    meck:expect(friend_logic, delete_friend, fun(?UID, ?FRIEND) -> ?UNAVAILABLE end),
    {ok, Resp, _} = friend_handler:init(request(), #{action => delete_friend, current_uid => ?UID}),
    ?assertEqual(
        {error, <<"service_unavailable">>, 1, #{<<"field">> => <<"服务暂不可用，请稍后重试"/utf8>>}},
        maps:get(result, Resp)
    ),
    ?assertNot(meck:called(elib_response, success, '_')).

handler_still_answers_success_without_relationship() ->
    meck:expect(friend_logic, delete_friend, fun(?UID, ?FRIEND) -> ok end),
    {ok, Resp, _} = friend_handler:init(request(), #{action => delete_friend, current_uid => ?UID}),
    ?assertEqual({success, #{}}, maps:get(result, Resp)),
    ?assertNot(meck:called(elib_response, error, '_')).

request() ->
    #{method => <<"POST">>, path => <<"/api/v1/friend">>}.
