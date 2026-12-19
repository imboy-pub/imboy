%% Real HTTP message authorization against disposable PostgreSQL.
%% R08（IMBOY_Internal_API_ROOT）：ibs_ 系统腿的 sender 边界检查——human 代发
%% （ext_h1→PRIN_A 995014，active Human 校验）与 system 发送（影子账号 from_id、
%% 零 Human 字段）双路径 × direct/group 两目标；附件归属系统槽位（eis/）并
%% 验证跨系统/跨组织/跨来源（eoa 应用槽位）三负例零副作用。
-module(enterprise_message_authorization_http_checks).
-export([run/0, run/1]).
-include_lib("eunit/include/eunit.hrl").
-define(H, intbe02_http_support).

message_authorization_test_() -> {timeout, 300, fun run/0}.

run() ->
    S = intbe02_sso_support:setup_all(),
    try
        run(S)
    after
        intbe02_sso_support:teardown_all(S),
        inttest_marker_db:release(S)
    end.

run(#{conn := C} = S) ->
    R = send(S, <<"/api/internal/v1/groups">>, #{
        <<"workspace_id">> => 995201,
        <<"title">> => <<"sender boundary fixture">>,
        <<"members">> => [<<"intbe02-ext-h1">>, <<"intbe02-ext-h2">>]
    }),
    ?assertEqual(200, maps:get(status, R)),
    Gid = maps:get(<<"group_id">>, jsone:decode(maps:get(body, R))),
    Group = <<"/api/internal/v1/groups/", (integer_to_binary(Gid))/binary, "/messages">>,
    %% system 态群目标需当前源系统的目标 grant（R08 ibs_ 腿）
    SysId = maps:get(system_id, maps:get(sso, S)),
    OrgA = ?H:fixture(org_a, S),
    ok = enterprise_announcement_target_grant_repo:replace_tx(
        C, SysId, OrgA, [{group, Gid}]
    ),
    Files = files(C, S),
    lists:foreach(
        fun(Path) ->
            lists:foreach(
                fun(Mode) ->
                    Body = body(Mode),
                    sent(S, Path, Body),
                    inactive_sender(S, Path, Mode, Body),
                    file_boundaries(S, Path, Body, Files)
                end,
                [<<"human">>, <<"system">>]
            )
        end,
        [<<"/api/internal/v1/messages/direct">>, Group]
    ),
    io:format("MESSAGE_AUTHORIZATION_HTTP=PASS active=4 inactive=4 files=12~n"),
    ok.

inactive_sender(#{conn := C} = S, Path, <<"human">>, Body) ->
    %% 停用发送者 Human → resolve_active_identity active Human 校验 → 422
    ok = ?H:sql_exec(C, <<"UPDATE \"user\" SET status=0 WHERE id=$1">>, [995014]),
    try
        deny(S, Path, Body, 422, <<"identity_not_mapped">>)
    after
        ok = ?H:sql_exec(C, <<"UPDATE \"user\" SET status=1 WHERE id=$1">>, [995014])
    end;
inactive_sender(S, Path, <<"system">>, Body) ->
    %% system 态零 Human 字段（BE08）：出现 sender_user_id 即拒且零副作用
    deny(S, Path, Body#{<<"sender_user_id">> => <<"intbe02-ext-h1">>}, 400, <<"invalid_request">>).

file_boundaries(S, Path, Body, [Own | Others]) ->
    File = maps:remove(<<"content">>, Body#{<<"msg_type">> => <<"file">>}),
    sent(S, Path, File#{<<"object_key">> => Own}),
    lists:foreach(
        fun(Key) ->
            deny(S, Path, File#{<<"object_key">> => Key}, 404, <<"resource_not_found">>)
        end,
        Others
    ).

sent(#{conn := C} = S, Path, Body) ->
    R = send(S, Path, Body),
    ?assertEqual(200, maps:get(status, R)),
    Result = jsone:decode(maps:get(body, R)),
    MsgId = maps:get(<<"msg_id">>, Result),
    Mode = maps:get(<<"sender_mode">>, Body),
    Uid = sender_uid(C, S, Mode),
    ?assertEqual(Mode, maps:get(<<"sender_kind">>, Result)),
    Table =
        case Path of
            <<"/api/internal/v1/messages/direct">> -> <<"msg_c2c">>;
            _ -> <<"msg_c2g">>
        end,
    Row = ?H:one(
        C,
        [
            <<"SELECT from_id,payload::text FROM ">>,
            Table,
            <<" WHERE msg_id=$1">>
        ],
        [MsgId]
    ),
    ?assertEqual(Uid, maps:get(<<"from_id">>, Row)),
    Payload = jsone:decode(maps:get(<<"payload">>, Row)),
    assert_origin(C, S, MsgId, Mode, Uid),
    assert_payload(C, Body, Payload).

sender_uid(_C, _S, <<"human">>) ->
    %% EXT_H1 在本源映射 PRIN_A
    995014;
sender_uid(C, S, <<"system">>) ->
    SysId = maps:get(system_id, maps:get(sso, S)),
    Row = ?H:one(
        C,
        <<"SELECT id FROM \"user\" WHERE account=$1">>,
        [<<"esys_", (integer_to_binary(SysId))/binary>>]
    ),
    maps:get(<<"id">>, Row).

assert_origin(C, S, MsgId, Mode, Uid) ->
    SysId = maps:get(system_id, maps:get(sso, S)),
    Origin = ?H:one(
        C,
        <<
            "SELECT sender_kind,sender_user_id,application_id,integration_system_id"
            " FROM enterprise_message_origin WHERE msg_id=$1"
        >>,
        [MsgId]
    ),
    ?assertEqual(Mode, maps:get(<<"sender_kind">>, Origin)),
    OriginUid =
        case Mode of
            <<"human">> -> Uid;
            _ -> null
        end,
    ?assertEqual(OriginUid, maps:get(<<"sender_user_id">>, Origin)),
    ?assertEqual(null, maps:get(<<"application_id">>, Origin)),
    ?assertEqual(SysId, maps:get(<<"integration_system_id">>, Origin)).

assert_payload(C, Body, Payload) ->
    case maps:find(<<"object_key">>, Body) of
        {ok, Key} ->
            File = maps:get(<<"file">>, Payload),
            ?assertEqual(Key, maps:get(<<"object_key">>, File)),
            Att = ?H:one(C, <<"SELECT id FROM attachment WHERE path=$1">>, [Key]),
            ?assertEqual(maps:get(<<"id">>, Att), maps:get(<<"file_id">>, File));
        error ->
            ?assertEqual(maps:get(<<"content">>, Body), maps:get(<<"content">>, Payload))
    end.

deny(#{conn := C} = S, Path, Body, Status, Code) ->
    Before = snapshot(C),
    R = send(S, Path, Body),
    ?assertEqual(Status, maps:get(status, R)),
    ?assertEqual(
        Code, maps:get(<<"code">>, maps:get(<<"error">>, jsone:decode(maps:get(body, R))))
    ),
    ?assertEqual(Before, snapshot(C)).

snapshot(C) ->
    [
        maps:get(
            <<"n">>,
            ?H:one(C, [
                <<"SELECT COALESCE(jsonb_agg(to_jsonb(t) ORDER BY to_jsonb(t)::text), '[]'::jsonb)::text AS n FROM ">>,
                Table,
                <<" t">>
            ])
        )
     || Table <- [
            <<"msg_c2c">>,
            <<"msg_c2g">>,
            <<"enterprise_message_origin">>,
            <<"enterprise_audit_event">>,
            <<"attachment">>,
            <<"enterprise_application_usage">>
        ]
    ].

body(<<"human">>) ->
    #{
        <<"sender_mode">> => <<"human">>,
        <<"sender_user_id">> => <<"intbe02-ext-h1">>,
        <<"recipient_user_id">> => <<"intbe02-ext-h2">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"synthetic authorization message">>
    };
body(<<"system">>) ->
    #{
        <<"sender_mode">> => <<"system">>,
        <<"recipient_user_id">> => <<"intbe02-ext-h2">>,
        <<"msg_type">> => <<"text">>,
        <<"content">> => <<"synthetic authorization message">>
    }.

send(S, Path, Body) ->
    Key = <<"sender-boundary-", (integer_to_binary(erlang:unique_integer([positive])))/binary>>,
    Headers = maps:merge(intbe02_sso_support:sys_headers(S), ?H:idem(Key)),
    ?H:http(maps:get(port, S), <<"POST">>, Path, Body, Headers).

%% Confirmed metadata fixtures: object bytes are outside the sending ACL boundary.
%% 返回 [Own, OtherSystem, OtherOrg, AppSource]（Own 为本系统槽位）。
files(C, S) ->
    SysId = maps:get(system_id, maps:get(sso, S)),
    {ok, OtherSysMap} = enterprise_integration_ops:create_system_tx(
        C, <<"sender-boundary-other-sys">>, <<"sender boundary other sys">>, null
    ),
    OtherSys = maps:get(<<"id">>, OtherSysMap),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, OtherSys, 1, <<"active">>),
    [
        confirmed(C, integration_system, 995101, SysId),
        confirmed(C, integration_system, 995101, OtherSys),
        confirmed(C, integration_system, 995102, SysId),
        confirmed(C, application, 995101, maps:get(app_a, S))
    ].

confirmed(C, Kind, Org, Subj) ->
    Ref = enterprise_asset_repo:scope_ref(Kind, Org, Subj),
    Prefix = enterprise_asset_repo:object_key_prefix(Kind, Org, Subj),
    Key = <<Prefix/binary, "20261002/synthetic/fixture.txt">>,
    {ok, _, _} = enterprise_asset_repo:confirm_save_tx(C, Key, <<"text/plain">>, 3, #{
        scope_ref => Ref
    }),
    ok =
        case Kind of
            application ->
                {ok, _} = enterprise_asset_repo:find_confirmed_kind_tx(C, Kind, Org, Subj, Key),
                ok;
            integration_system ->
                {ok, _} = enterprise_asset_repo:find_confirmed_system_tx(C, Org, Subj, Key),
                ok
        end,
    Key.
