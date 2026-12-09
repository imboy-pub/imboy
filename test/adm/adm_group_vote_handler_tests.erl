-module(adm_group_vote_handler_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

init_vote_close_race_returns_conflict_without_audit_test_() ->
    ?WITH_MECKS(
        [
            {imboy_feature, [{ensure_enabled, 2, fun(_Req, group_vote) -> ok end}]},
            {adm_acl, [{'ensure_permission', 3, fun(_, _, _) -> ok end}]},
            {elib_param, [{'post', 1, fun(_) -> #{<<"vote_id">> => <<"vote_1">>} end}]},
            {group_vote_ds, [
                {'find_by_vote_id', 1, fun(_) ->
                    {ok, #{<<"status">> => 1, <<"group_id">> => 66}}
                end},
                {'update_vote_status', 2, fun(<<"vote_1">>, 2) -> {ok, 0} end}
            ]},
            {user_log_repo, [{'add', 1, fun(_) -> error(must_not_audit_lost_close) end}]},
            {elib_response, [{'error', 3, fun(Req, Msg, Code) ->
                Req#{msg => Msg, error_code => Code}
            end}]}
        ],
        fun() ->
            {ok, Resp, _} = adm_group_vote_handler:init(#{method => <<"POST">>},
                #{action => vote_close, adm_user_id => 9001}),
            ?assertEqual(409, maps:get(error_code, Resp)),
            ?assertEqual("投票状态已变化，请刷新后重试", maps:get(msg, Resp)),
            ?assertEqual(0, meck:num_calls(user_log_repo, add, 1))
        end
    ).

