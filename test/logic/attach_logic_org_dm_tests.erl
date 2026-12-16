-module(attach_logic_org_dm_tests).
-moduledoc """
Hermetic tests for the T25 organization direct attachment scope.

`org_dm` upload and read authorization is exercised through the real
attach_logic branches; only the organization access gate, conversation peer
lookup, attachment timestamp lookup and forward fallback are mocked.
""".

-include_lib("eunit/include/eunit.hrl").

-define(UID, 101).
-define(REF, <<"org_dm:9001:424242">>).
-define(PATH, <<"u101/org_dm/20261215/file.bin">>).

org_dm_upload_active_member_test() ->
    with_mocks(fun() ->
        ?assertEqual(ok, attach_logic:can_upload(?UID, <<"org_dm">>, ?REF))
    end).

org_dm_upload_revoked_member_denied_test() ->
    with_mocks(fun() ->
        put(member_result, {error, revoked}),
        ?assertEqual({error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, ?REF))
    end).

org_dm_upload_non_participant_denied_test() ->
    with_mocks(fun() ->
        put(peer_result, not_found),
        ?assertEqual({error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, ?REF))
    end).

org_dm_upload_never_visible_denied_test() ->
    with_mocks(fun() ->
        put(member_result, {ok, #{visible_since => never}}),
        ?assertEqual({error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, ?REF))
    end).

org_dm_upload_malformed_ref_denied_test() ->
    with_mocks(fun() ->
        ?assertEqual(
            {error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, undefined)
        ),
        ?assertEqual(
            {error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, <<"org_dm:1">>)
        ),
        ?assertEqual(
            {error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, <<"org_dm:1:0">>)
        ),
        ?assertEqual(
            {error, forbidden}, attach_logic:can_upload(?UID, <<"org_dm">>, <<"org_dm:a:2">>)
        )
    end).

org_dm_read_active_member_unbounded_test() ->
    with_mocks(fun() ->
        ?assert(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_suspended_member_denied_test() ->
    with_mocks(fun() ->
        put(member_result, {error, revoked}),
        ?assertNot(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_non_participant_denied_test() ->
    with_mocks(fun() ->
        put(peer_result, not_found),
        ?assertNot(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_rehire_old_attachment_denied_test() ->
    with_mocks(fun() ->
        put(member_result, {ok, #{visible_since => {since, 10_000}}}),
        put(created_result, {ok, 9_999}),
        ?assertNot(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_rehire_new_attachment_allowed_test() ->
    with_mocks(fun() ->
        put(member_result, {ok, #{visible_since => {since, 10_000}}}),
        put(created_result, {ok, 10_000}),
        ?assert(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_missing_created_at_denied_test() ->
    with_mocks(fun() ->
        put(member_result, {ok, #{visible_since => {since, 10_000}}}),
        put(created_result, {error, not_found}),
        ?assertNot(attach_logic:authorize(?UID, rec()))
    end).

org_dm_read_malformed_ref_or_missing_path_denied_test() ->
    with_mocks(fun() ->
        ?assertNot(
            attach_logic:authorize(?UID, (rec())#{<<"scope_ref">> => <<"org_dm:1">>})
        ),
        ?assertNot(attach_logic:authorize(?UID, maps:remove(<<"path">>, rec())))
    end).

org_dm_read_forward_fallback_cannot_bypass_test() ->
    with_mocks(fun() ->
        put(member_result, {error, revoked}),
        ?assertNot(attach_logic:authorize(?UID, rec()))
    end).

rec() ->
    #{
        <<"scope">> => <<"org_dm">>,
        <<"scope_ref">> => ?REF,
        <<"path">> => ?PATH,
        <<"status">> => 1,
        <<"lifecycle_state">> => <<"live">>
    }.

with_mocks(Fun) ->
    Mods = [
        {organization_direct_conversation_access_ds, [non_strict, no_link]},
        {organization_direct_conversation_repo, [non_strict, no_link]},
        {attachment_ds, [non_strict, no_link]},
        {forward_attachment_repo, [non_strict, no_link]}
    ],
    lists:foreach(fun({M, _}) -> _ = code:ensure_loaded(M) end, Mods),
    lists:foreach(fun({M, Opts}) -> meck:new(M, Opts) end, Mods),
    try
        put(member_result, {ok, #{visible_since => unbounded}}),
        put(peer_result, {ok, 202}),
        put(created_result, {ok, 20_000}),
        meck:expect(organization_direct_conversation_access_ds, attachment_member, fun(_Org, _Uid) ->
            get(member_result)
        end),
        meck:expect(organization_direct_conversation_repo, conversation_peer, fun(
            _Org, _Conv, _Uid
        ) ->
            get(peer_result)
        end),
        meck:expect(attachment_ds, find_created_at_ms, fun(_Path) ->
            get(created_result)
        end),
        meck:expect(forward_attachment_repo, authorize, fun(_Key, _Uid) -> false end),
        Fun()
    after
        lists:foreach(fun({M, _}) -> catch meck:unload(M) end, Mods),
        lists:foreach(
            fun(K) -> erase(K) end,
            [member_result, peer_result, created_result]
        )
    end.
