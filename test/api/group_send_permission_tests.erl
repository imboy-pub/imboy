-module(group_send_permission_tests).

-include_lib("eunit/include/eunit.hrl").

-define(GID, 18014398509481997).
-define(UID, 18014398509482001).

permission_cases_test_() ->
    [
        {Name, fun() -> verify(Surface, Flag, Method, Group, Check, Guard, Expected) end}
     || {Name, Surface, Flag, Method, Group, Check, Guard, Expected} <- [
            {"native joins as active member", native, <<"1">>, <<"GET">>, 1, member, ok, true},
            {"Web opts in as active member", web_human, <<"1">>, <<"GET">>, 1, member, ok, true},
            {"muted member", native, <<"1">>, <<"GET">>, 1, muted, ok, false},
            {"removed member", web_human, <<"1">>, <<"GET">>, 1, not_member, ok, false},
            {"dissolved group", native, <<"1">>, <<"GET">>, -1, unused, ok, false},
            {"unknown group status", web_human, <<"1">>, <<"GET">>, null, unused, ok, false},
            {"permission exception fails closed", native, <<"1">>, <<"GET">>, 1, fails, ok, false},
            {"legacy projection unchanged", native, undefined, <<"GET">>, 1, unused, ok, absent},
            {"invalid flag unchanged", web_human, <<"true">>, <<"GET">>, 1, unused, ok, absent},
            {"non-GET unchanged", native, <<"1">>, <<"POST">>, 1, unused, ok, absent},
            {"workspace denial remains authoritative", web_human, <<"1">>, <<"GET">>, 1, unused,
                workspace_denied, denied},
            {"discussion denial remains authoritative", native, <<"1">>, <<"GET">>, 1, unused,
                discussion_denied, denied}
        ]
    ].

verify(Surface, Flag, Method, Group, Check, Guard, Expected) ->
    Modules = [
        cowboy_req,
        workspace_resolver,
        imboy_error,
        micro_community_access_logic,
        group_logic,
        group_member_logic,
        elib_response
    ],
    meck:new(Modules, [passthrough, no_link]),
    try
        GidParam = integer_to_binary(?GID),
        Qs = [{<<"gid">>, GidParam}, {<<"self_uid">>, <<"99">>}],
        meck:expect(cowboy_req, parse_qs, fun(req) ->
            [{<<"include_send_permission">>, Flag} | Qs]
        end),
        meck:expect(cowboy_req, method, fun(req) -> Method end),
        meck:expect(cowboy_req, set_resp_header, fun(<<"cache-control">>, <<"no-store">>, req) ->
            req
        end),
        meck:expect(workspace_resolver, guard_group_gid, fun(?UID, Gid) when Gid =:= GidParam ->
            guard(workspace_denied, Guard)
        end),
        meck:expect(imboy_error, validate_id, fun(req, Gid) when Gid =:= GidParam -> {ok, ?GID} end),
        meck:expect(micro_community_access_logic, guard_group_detail, fun(?UID, ?GID) ->
            guard(discussion_denied, Guard)
        end),
        Detail = #{<<"id">> => ?GID, <<"status">> => Group, <<"title">> => <<"QA group">>},
        meck:expect(group_logic, find_by_id, fun(?GID, _Columns) -> Detail end),
        meck:expect(group_member_logic, send_precheck, fun(?GID, ?UID) ->
            case Check of
                fails -> erlang:error(qa_permission_read_failed);
                _ -> Check
            end
        end),
        meck:expect(elib_response, success, fun(req, Payload, "success.") -> {ok, Payload} end),
        meck:expect(elib_response, error, fun(req, <<"qa denied">>, 403) -> forbidden end),
        Result = group_handler:handle_action(detail, req, #{current_uid => ?UID, surface => Surface}),
        ?assertEqual(expected(Detail, Expected), Result),
        ?assertEqual(
            case Flag =:= <<"1">> andalso Method =:= <<"GET">> of
                true -> 1;
                false -> 0
            end,
            meck:num_calls(cowboy_req, set_resp_header, ['_', '_', '_'])
        ),
        ?assertEqual(
            case Check of
                unused -> 0;
                _ -> 1
            end,
            meck:num_calls(group_member_logic, send_precheck, '_')
        )
    after
        meck:unload(Modules)
    end.

guard(Kind, Kind) -> {error, {403, <<"qa denied">>}};
guard(_, _) -> ok.

expected(_Detail, denied) ->
    forbidden;
expected(Detail, absent) ->
    {ok, Detail};
expected(Detail, Allowed) ->
    {ok, Detail#{
        <<"send_permission">> => #{
            <<"gid">> => ?GID, <<"self_uid">> => ?UID, <<"send_allowed">> => Allowed
        }
    }}.
