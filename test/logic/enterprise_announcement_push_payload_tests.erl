-module(enterprise_announcement_push_payload_tests).

-include_lib("eunit/include/eunit.hrl").

announcement_push_payload_test() ->
    Mods = [push_token_repo, push_provider_jpush],
    lists:foreach(fun(Module) -> ok = meck:new(Module, [passthrough, no_link]) end, Mods),
    try
        ok = meck:expect(push_token_repo, list_by_uid, fun(901) ->
            {ok, [#{<<"platform">> => <<"jpush">>, <<"token">> => <<"synthetic-receiver">>}]}
        end),
        ok = meck:expect(push_provider_jpush, send, fun(
            <<"synthetic-receiver">>, <<"企业公告"/utf8>>, <<"打开 IMBoy 查看公告"/utf8>>, Data
        ) ->
            ?assertEqual(
                #{
                    <<"notify_type">> => <<"organization_announcement">>,
                    <<"organization_id">> => <<"902">>,
                    <<"message_id">> => <<"903">>
                },
                Data
            ),
            ok
        end),
        ?assertEqual(
            skipped,
            push_notification_ds:send_organization_announcement(
                901, 902, 903, fun() -> false end
            )
        ),
        ?assertEqual(0, meck:num_calls(push_provider_jpush, send, 4)),
        ?assertEqual(
            provider_accepted,
            push_notification_ds:send_organization_announcement(
                901, 902, 903, fun() -> true end
            )
        ),
        ?assertEqual(1, meck:num_calls(push_provider_jpush, send, 4))
    after
        lists:foreach(fun meck:unload/1, Mods)
    end.
