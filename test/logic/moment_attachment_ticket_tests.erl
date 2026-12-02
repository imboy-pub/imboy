-module(moment_attachment_ticket_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

moment_ticket_rechecks_visibility_before_signing_test_() ->
    [moment_ticket_case(Key) || Key <- [<<"u1001/moment/image.png">>, <<"/legacy/image.png">>]].

moment_ticket_case(Key) ->
    State = atomics:new(1, []),
    atomics:put(State, 1, 1),
    ?WITH_MECKS(
        [
            {attachment_ds, [
                {'find_by_path', 1, fun(K) when K =:= Key ->
                    {ok, #{
                        <<"scope">> => <<"moment">>,
                        <<"scope_ref">> => <<"555">>,
                        <<"status">> => 1,
                        <<"url">> => <<"https://synthetic-signed">>
                    }}
                end}
            ]},
            {moment_ds, [
                {'get_post', 1, fun(555) -> #{<<"status">> => atomics:get(State, 1)} end},
                {'can_view_post', 2, fun(1001, Post) -> maps:get(<<"status">>, Post) =:= 1 end}
            ]},
            {elib_oss, [
                {'presign_get_for_key', 3, fun(_, K, _) when K =:= Key ->
                    %% A5-P03-2：presign_get_for_key 收敛为 {ok, Url} 合同
                    {ok, <<"https://synthetic-signed">>}
                end}
            ]}
        ],
        fun() ->
            %% V3 下载直连（B01 §1/§2）：view_url = 一次 mint（authorize 全量
            %% 重验），moment 可见才签 presigned GET；不再签 gateway 票据
            %% （attachment_download_ticket:issue 全仓零调用方）。
            ?assertEqual({ok, <<"https://synthetic-signed">>}, attach_logic:view_url(1001, Key)),
            atomics:put(State, 1, -1),
            ?assertEqual({error, forbidden}, attach_logic:view_url(1001, Key)),
            ExpectedSigns =
                case Key of
                    <<"/", _/binary>> -> 0;
                    _ -> 1
                end,
            ?assertEqual(ExpectedSigns, meck:num_calls(elib_oss, presign_get_for_key, '_'))
        end
    ).
