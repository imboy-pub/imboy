%% These legacy downstream tests intentionally exercise an enabled deployment.
%% Simulate only the compiled E2EE bit and the authoritative policy snapshot;
%% keep the actual ingress policy and WAL/relay path under test. The RC default
%% OFF and its no-side-effect tests are not changed.
e2ee_enabled_frame_mecks(Mode) ->
    [
        {imboy_feature, [
            {'compiled', 1, fun
                (e2ee) -> true;
                (Feature) -> meck:passthrough([Feature])
            end}
        ]},
        {config_ds, [
            {'cached_policy_values', 0, fun() ->
                {ok, #{
                    <<"product_profile">> => standard,
                    <<"capabilities">> => #{storage_mode => archived, e2ee_mode => Mode},
                    <<"features">> => #{e2ee => true}
                }}
            end}
        ]}
    ].

assert_e2ee_enabled_frame_fixture() ->
    ?assertEqual(ok, imboy_policy:validate_e2ee_frame(<<"text">>, <<>>, #{})),
    ?assertEqual(ok, imboy_policy:validate_e2ee_frame(
        <<"e2ee_room_key">>, <<"e2ee_room_key">>, null
    )).
