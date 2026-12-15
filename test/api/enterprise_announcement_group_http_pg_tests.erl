-module(enterprise_announcement_group_http_pg_tests).
-export([source/3, signed/5]).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).

system_group_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {"signed system group send is isolated by grant and revocation", fun() ->
                send_cases(State)
            end}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

send_cases(#{conn := C} = State) ->
    Org = ?H:fixture(org_a, State),
    Group = ?H:fixture(grp_human, State),
    {System, Source} = source(C, Org, <<"t10-source-one">>),
    {_, Other} = source(C, Org, <<"t10-source-two">>),
    Path = <<"/api/internal/v1/groups/", (integer_to_binary(Group))/binary, "/messages">>,
    Params = #{
        <<"sender_mode">> => <<"system">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"T10 signed announcement">>
    },
    Before = count_messages(C, Group),
    #{status := 403} = signed(State, Source, Path, Params, <<"no-grant">>),
    ?assertEqual(Before, count_messages(C, Group)),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, [{group, Group}]),
    #{status := 403} = signed(State, Other, Path, Params, <<"another-system">>),
    #{status := 400} = signed(
        State,
        Source,
        Path,
        Params#{<<"sender_display_name">> => <<"forged">>},
        <<"spoof">>
    ),
    ?assertEqual(Before, count_messages(C, Group)),
    #{status := 200, body := Accepted} = signed(State, Source, Path, Params, <<"accepted">>),
    ?assertMatch(
        #{<<"integration_system_id">> := System, <<"sender_kind">> := <<"system">>},
        jsone:decode(Accepted)
    ),
    ?assertEqual(Before + 1, count_messages(C, Group)),
    #{status := 200, body := Accepted} = signed(State, Source, Path, Params, <<"accepted">>),
    ?assertEqual(Before + 1, count_messages(C, Group)),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, []),
    ok = meck:new(enterprise_webhook_logic, [passthrough, no_link]),
    try
        #{status := 403} = signed(State, Source, Path, Params, <<"revoked">>),
        ?assertEqual(0, meck:num_calls(enterprise_webhook_logic, emit_event_failed, 4))
    after
        meck:unload(enterprise_webhook_logic)
    end,
    ?assertEqual(Before + 1, count_messages(C, Group)).

source(C, Org, Name) ->
    {ok, #{<<"id">> := System}} = enterprise_integration_ops:create_system_tx(C, Name, Name, null),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, System, 1, <<"active">>),
    Secret = binary:encode_hex(crypto:strong_rand_bytes(32), lowercase),
    {ok, #{credential := Credential}} =
        enterprise_integration_ops:issue_key_tx(C, System, Secret, undefined, null),
    ok = ?H:sql_exec(
        C,
        <<
            "INSERT INTO enterprise_integration_org_binding"
            " (system_id,external_organization_id,organization_id,enabled) VALUES($1,$2,$3,true)"
        >>,
        [System, Name, Org]
    ),
    {System, {Name, Credential}}.

count_messages(C, Group) ->
    #{<<"total">> := Total} = ?H:one(
        C, <<"SELECT count(*) AS total FROM msg_c2g WHERE to_id=$1">>, [Group]
    ),
    Total.

signed(#{port := Port}, {ExternalOrg, Credential}, Path, Params, Key) ->
    Body = jsone:encode(Params),
    Headers = #{
        <<"content-type">> => <<"application/json">>,
        <<"x-imboy-organization">> => ExternalOrg,
        <<"idempotency-key">> => Key
    },
    Wire = ?H:signed_headers(Credential, <<"POST">>, Path, Body, Headers, sha256),
    ?H:http(Port, <<"POST">>, Path, Body, Wire).
