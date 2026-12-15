-module(organization_direct_conversation_olm_claim_tests).
-moduledoc """
Olm key claim authorization for organization colleagues.

A caller who is not a friend and shares no group may still claim the target's
key when both are active members of one active organization; otherwise the
claim stays unauthorized.
""".

-include_lib("eunit/include/eunit.hrl").

organization_colleague_may_claim_test() ->
    with_mocks(
        true,
        fun() ->
            ?assertEqual(
                {error, <<"device_not_registered">>},
                olm_identity_logic:claim_keys(11, 22, <<"device-22">>)
            ),
            ?assertEqual(1, meck:num_calls(olm_identity_ds, find_identity, '_'))
        end
    ).

stranger_still_rejected_test() ->
    with_mocks(
        false,
        fun() ->
            ?assertEqual(
                {error, <<"claim_not_authorized">>},
                olm_identity_logic:claim_keys(11, 22, <<"device-22">>)
            ),
            ?assertEqual(0, meck:num_calls(olm_identity_ds, find_identity, '_'))
        end
    ).

with_mocks(SameOrg, Fun) ->
    Mods = [
        friend_ds,
        elib_pg,
        olm_identity_ds,
        elib_metric,
        organization_direct_conversation_repo
    ],
    lists:foreach(fun(Mod) -> _ = code:ensure_loaded(Mod) end, Mods),
    lists:foreach(fun(Mod) -> meck:new(Mod, [non_strict, no_link]) end, Mods),
    meck:expect(friend_ds, is_friend, fun(_, _) -> false end),
    meck:expect(elib_pg, query, fun(_, _) -> {ok, []} end),
    meck:expect(olm_identity_ds, find_identity, fun(_, _) -> {ok, not_found} end),
    meck:expect(elib_metric, increment, fun(_) -> ok end),
    meck:expect(
        organization_direct_conversation_repo,
        shared_active_organization,
        fun(_, _) -> SameOrg end
    ),
    try
        Fun()
    after
        lists:foreach(fun(Mod) -> catch meck:unload(Mod) end, Mods)
    end.
