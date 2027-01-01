-module(attachment_group_view_projection_tests).
-moduledoc "View URL may wait once for a known Journal group attachment, never grant from a reservation".
-include_lib("eunit/include/eunit.hrl").

projection_wait_test_() ->
    [
        {"native pending→anchor", pure_mock_fixture:isolated(fun() ->
            check(native, initial(), pending, anchored(), true, 2, 1, 1)
        end)},
        {"web pending→anchor", pure_mock_fixture:isolated(fun() ->
            check(web, initial(), pending, anchored(), true, 2, 1, 1)
        end)},
        {"projection won lookup race", pure_mock_fixture:isolated(fun() ->
            check(native, initial(), committed, anchored(), true, 2, 1, 1)
        end)},
        {"known pending remains unanchored", pure_mock_fixture:isolated(fun() ->
            check(native, initial(), pending, initial(), false, 2, 1, 0)
        end)},
        {"member is revoked during wait", pure_mock_fixture:isolated(fun() ->
            check(web, initial(), pending, anchored(), false, 2, 1, 0)
        end)},
        {"foreign or replaced attachment", pure_mock_fixture:isolated(fun() ->
            check(native, initial(), committed, (anchored())#{<<"id">> => 999}, true, 2, 1, 0),
            check(native, initial(), committed, (anchored())#{<<"scope_ref">> => <<"99">>},
                true, 2, 1, 0)
        end)},
        {"unknown pending, no extra lookup", pure_mock_fixture:isolated(fun() ->
            check(native, initial(), none, anchored(), false, 1, 1, 0)
        end)},
        {"ordinary committed denial, no pending probe", pure_mock_fixture:isolated(fun() ->
            check(native, anchored(), none, anchored(), false, 1, 0, 0),
            check(web, (initial())#{<<"status">> => 0}, none, anchored(), false, 1, 0, 0),
            check(native, (initial())#{<<"scope">> => <<"private">>}, none, anchored(),
                false, 1, 0, 0)
        end)}
    ].

%% Exercise the real Repo helper, including the exact current Journal member
%% version gate, independently of the view orchestration mocks above.
projection_current_member_test_() ->
    pure_mock_fixture:isolated(fun() ->
        Pending = #{
            <<"state">> => <<"pending">>, <<"group_id">> => 19,
            <<"journal_epoch">> => 2, <<"journal_member_version">> => 3
        },
        state_check({ok, [Pending]}, ok, pending, 1),
        state_check({ok, [Pending#{<<"state">> => <<"committed">>}]}, ok, committed, 1),
        state_check({ok, [Pending]}, {error, denied}, none, 1),
        state_check({ok, [Pending]}, {error, {storage_unavailable, timeout}}, none, 1),
        state_check({ok, [Pending#{<<"journal_epoch">> => 0}]}, ok, none, 0),
        state_check({ok, [Pending, Pending]}, ok, none, 0),
        state_check({ok, []}, ok, none, 0),
        state_check({error, db_timeout}, ok, none, 0)
    end).

state_check(QueryReply, MemberReply, Expected, Calls) ->
    Key = <<"group-object">>,
    MemberSql = msg_journal_c2g_cutover_repo:current_member_sql(<<"gmg.group_id">>, <<"gmg.user_id">>),
    %% Explicit isolated delivery profile. Its existing micro-community
    %% predicate short-circuits channel-feature lookup; no DB config fetch.
    Profile = phase1_delivery,
    pure_mock_fixture:with_mocks([
        {elib_pg, [{query, 2, fun
            (Q, [K, 7, 11, <<"19">>]) when K =:= Key ->
                ?assertEqual(attachment_repo:group_view_projection_sql(<<"public.attachment">>), Q),
                QueryReply
        end}]},
        {msg_journal_c2g_cutover_repo, [
            {current_member, 4, fun(19, 7, 2, 3) -> MemberReply end},
            {current_member_sql, 2, fun(<<"gmg.group_id">>, <<"gmg.user_id">>) -> MemberSql end}
        ]},
        {config_ds, [
            {env, 1, fun(sql_driver) -> pgsql end},
            {env, 2, fun(product_profile, standard) -> Profile end},
            {get, 2, fun(<<"product_profile">>, P) when P =:= Profile -> Profile end}
        ]}
    ], fun() ->
        ?assertEqual(Expected, attachment_repo:group_view_projection_state(Key, 11, <<"19">>, 7)),
        ?assertEqual(1, meck:num_calls(elib_pg, query, 2)),
        ?assertEqual(Calls, meck:num_calls(msg_journal_c2g_cutover_repo, current_member, 4))
    end).

initial() ->
    #{
        <<"id">> => 11, <<"path">> => <<"group-object">>,
        <<"scope">> => <<"group">>, <<"scope_ref">> => <<"19">>,
        <<"status">> => 1, <<"lifecycle_state">> => <<"live">>,
        <<"storage_driver">> => <<"garage">>,
        <<"anchor_conv_seq">> => null, <<"group_file_id">> => null
    }.

anchored() ->
    (initial())#{<<"anchor_conv_seq">> => 42}.

check(Surface, First, Hint, Second, FinalAllowed, Lookups, Probes, Mints) ->
    Key = <<"group-object">>,
    Location = #{
        driver => garage, key => <<"physical-object">>, container => <<"bucket">>,
        garage_config => #{}
    },
    Configs = [
        {attachment_ds, [
            {find_by_path, 1, fun
                (K) when K =:= Key ->
                    N = case get(lookups) of undefined -> 0; V -> V end,
                    put(lookups, N + 1),
                    {ok, case N of 0 -> First; _ -> Second end}
            end},
            {group_view_projection_state, 4, fun
                (K, 11, <<"19">>, 7) when K =:= Key -> Hint
            end}
        ]},
        {attach_logic, [{authorize, 2, fun
            (7, _) -> get(lookups) =:= 2 andalso FinalAllowed
        end}]},
        {attachment_storage, [{frozen_location, 2, fun
            (K, #{<<"anchor_conv_seq">> := 42}) when K =:= Key -> {ok, Location}
        end}]},
        {elib_s3_sign, [{client_endpoint, 1, fun(#{}) -> {ok, <<"endpoint">>} end}]},
        {web_attachment_targets, [{matches_garage, 3, fun
            (<<"endpoint">>, <<"bucket">>, <<"physical-object">>) -> true
        end}]},
        {attachment_client_presign, [{presign_frozen, 2, fun
            (L, 120) when L =:= Location -> {ok, <<"signed">>, 1000}
        end}]}
    ],
    try
        pure_mock_fixture:with_mocks(Configs, fun() ->
            Actual = case Surface of
                native -> attach_download_logic:view_url_with_expiry(7, Key);
                web -> attach_download_logic:web_view_url_with_expiry(7, Key)
            end,
            Expected = case Mints of
                1 -> {ok, <<"signed">>, 1000};
                0 -> {error, forbidden}
            end,
            ?assertEqual(Expected, Actual),
            ?assertEqual(Lookups, meck:num_calls(attachment_ds, find_by_path, 1)),
            ?assertEqual(Probes, meck:num_calls(attachment_ds, group_view_projection_state, 4)),
            ?assertEqual(Mints, meck:num_calls(attachment_client_presign, presign_frozen, 2))
        end)
    after
        erase(lookups)
    end.
