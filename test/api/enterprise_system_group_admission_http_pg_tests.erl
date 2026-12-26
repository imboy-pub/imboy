-module(enterprise_system_group_admission_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(SIGNED, enterprise_announcement_group_http_pg_tests).

system_group_admission_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {"signed system cannot create or add unsupported workspace members", fun() ->
                member_admission_case(State)
            end}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

member_admission_case(#{conn := Conn, port := Port} = State) ->
    Org = ?H:fixture(org_a, State),
    Workspace = ?H:fixture(ws_a1, State),
    Owner = ?H:fixture(h_a1, State),
    Guest = ?H:fixture(alice, State),
    OwnerExt = <<"admission-owner">>,
    GuestExt = <<"admission-guest">>,
    {System, {ExternalOrg, Credential} = Source} = ?SIGNED:source(
        Conn, Org, <<"signed-admission">>
    ),
    Ctx = #{
        authentication => hmac,
        source_kind => integration_system,
        source_id => System,
        organization_id => Org,
        principal_user_id => null
    },
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(Conn, Ctx, OwnerExt, Owner),
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(Conn, Ctx, GuestExt, Guest),
    ok = ?H:sql_exec(
        Conn,
        <<
            "INSERT INTO workspace_member (workspace_id,user_id,role,status,joined_at)"
            " VALUES ($1,$2,'guest','active',now())"
        >>,
        [Workspace, Guest]
    ),
    CreatePath = <<"/api/internal/v1/groups">>,
    Params = #{
        <<"workspace_id">> => Workspace,
        <<"title">> => <<"system-admission-control">>,
        <<"members">> => [OwnerExt]
    },
    #{status := 200, body := Accepted} = ?SIGNED:signed(
        State, Source, CreatePath, Params, <<"admission-control">>
    ),
    #{<<"group_id">> := Group} = jsone:decode(Accepted),
    Before = ?H:one(
        Conn,
        <<"SELECT count(*) AS total FROM public.\"group\" WHERE workspace_id=$1">>,
        [Workspace]
    ),
    CreateDenied = ?SIGNED:signed(
        State,
        Source,
        CreatePath,
        Params#{<<"members">> => [OwnerExt, GuestExt]},
        <<"admission-create-denied">>
    ),
    assert_admission_denied(CreateDenied),
    ?assertEqual(
        Before,
        ?H:one(
            Conn,
            <<"SELECT count(*) AS total FROM public.\"group\" WHERE workspace_id=$1">>,
            [Workspace]
        )
    ),
    AddPath = <<"/api/internal/v1/groups/", (integer_to_binary(Group))/binary, "/members">>,
    Body = jsone:encode(#{<<"external_user_ids">> => [GuestExt]}),
    Headers = #{
        <<"content-type">> => <<"application/json">>,
        <<"x-imboy-organization">> => ExternalOrg,
        <<"idempotency-key">> => <<"admission-add-denied">>
    },
    Wire = ?H:signed_headers(Credential, <<"PUT">>, AddPath, Body, Headers, sha256),
    assert_admission_denied(?H:http(Port, <<"PUT">>, AddPath, Body, Wire)),
    ?assertMatch(
        #{<<"total">> := 0},
        ?H:one(
            Conn,
            <<"SELECT count(*) AS total FROM group_member WHERE group_id=$1 AND user_id=$2">>,
            [Group, Guest]
        )
    ),
    ?assertMatch(
        #{<<"role">> := <<"guest">>, <<"status">> := <<"active">>},
        ?H:one(
            Conn,
            <<"SELECT role,status FROM workspace_member WHERE workspace_id=$1 AND user_id=$2">>,
            [Workspace, Guest]
        )
    ),
    Allowed = ?H:fixture(h_a2, State),
    AllowedExt = <<"admission-eligible">>,
    {ok, _} = enterprise_identity_logic:bind_mapping_tx(Conn, Ctx, AllowedExt, Allowed),
    AllowedBody = jsone:encode(#{<<"external_user_ids">> => [AllowedExt]}),
    AllowedHeaders = Headers#{<<"idempotency-key">> => <<"admission-add-control">>},
    AllowedWire = ?H:signed_headers(
        Credential, <<"PUT">>, AddPath, AllowedBody, AllowedHeaders, sha256
    ),
    #{status := 200, body := AllowedResult} = ?H:http(
        Port, <<"PUT">>, AddPath, AllowedBody, AllowedWire
    ),
    ?assertMatch(#{<<"added">> := 1}, jsone:decode(AllowedResult)),
    ?assertMatch(
        #{<<"total">> := 1},
        ?H:one(
            Conn,
            <<"SELECT count(*) AS total FROM group_member WHERE group_id=$1 AND user_id=$2">>,
            [Group, Allowed]
        )
    ).

assert_admission_denied(#{status := Status, body := Body}) ->
    ?assertMatch(
        {400, #{<<"error">> := #{<<"code">> := <<"invalid_request">>}}},
        {Status, jsone:decode(Body)}
    ).
