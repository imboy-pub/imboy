-module(organization_direct_forward_guard_tests).

-include_lib("eunit/include/eunit.hrl").

%% Hermetic guard: a message resolved with conversation_kind set is refused
%% before any forward copy can be created, even for a valid friend target.
organization_direct_message_is_not_forwardable_test() ->
    meck:new(msg_c2c_ds, [passthrough, no_link]),
    meck:new(friend_ds, [passthrough, no_link]),
    meck:new(msg_c2c_logic, [passthrough, no_link]),
    meck:expect(msg_c2c_ds, find_msg_by_id, 1, fun(<<"org-msg">>) ->
        {ok, #{
            <<"from_id">> => 123,
            <<"to_id">> => 456,
            <<"msg_type">> => <<"text">>,
            <<"payload">> => <<"{\"text\":\"secret\"}">>,
            <<"conversation_kind">> => <<"organization_direct">>,
            <<"conversation_id">> => 777
        }}
    end),
    meck:expect(friend_ds, check_relationship, 2, fun(_ToId, _FromUid) ->
        {true, false}
    end),
    meck:expect(msg_c2c_logic, c2c, 3, fun(_MsgId, _FromUid, _Data) ->
        error(org_message_forwarded)
    end),
    try
        Result = msg_forward_logic:forward([<<"org-msg">>], 123, 789, <<"c2c">>),
        ?assertMatch({error, {permission_denied, _}}, Result),
        ?assertEqual(0, meck:num_calls(msg_c2c_logic, c2c, 3))
    after
        meck:unload([msg_c2c_ds, friend_ds, msg_c2c_logic])
    end.
