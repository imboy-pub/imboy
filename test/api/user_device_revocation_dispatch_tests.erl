-module(user_device_revocation_dispatch_tests).
-include_lib("eunit/include/eunit.hrl").

%% A pure policy seam; no app, request authentication or DB is started.
target_bearing_delete_refuses_legacy_dispatch_test_() ->
    Values = [<<"AABBCCDDEEFF00112233445566778899">>, <<>>, null, 7, #{}, []],
    [
        ?_assertEqual(
            stale_target,
            user_device_handler:delete_dispatch(true, #{
                <<"did">> => <<"synthetic-device">>, <<"revocation_target">> => Value
            })
        )
     || Value <- Values
    ].

target_bearing_does_not_override_web_restriction_test_() ->
    [
        ?_assertEqual(
            invalid_web_device,
            user_device_handler:delete_dispatch(false, #{
                <<"did">> => <<"synthetic-device">>, <<"revocation_target">> => <<"fixture-ref">>
            })
        ),
        ?_assertEqual(
            invalid_web_device,
            user_device_handler:delete_dispatch(false, #{
                <<"did">> => <<"synthetic-device">>
            })
        )
    ].

legacy_shape_dispatch_unchanged_test_() ->
    [
        ?_assertEqual(
            legacy_delete,
            user_device_handler:delete_dispatch(true, #{
                <<"did">> => <<"synthetic-device">>
            })
        ),
        ?_assertEqual(
            legacy_delete,
            user_device_handler:delete_dispatch(true, #{
                <<"did">> => <<"synthetic-device">>, <<"legacy_extra">> => <<"fixture">>
            })
        )
    ].
