-module(enterprise_system_group_origin_migration_pg_tests).
-moduledoc "Real PG migration 419: typed group system origins and safe rollback.".

-include_lib("eunit/include/eunit.hrl").
-include_lib("epgsql/include/epgsql.hrl").

-define(BEFORE, 418).
-define(AFTER, 419).
-define(ORG, 419810).
-define(USER, 419811).
-define(APP, 419812).
-define(SYS, 419813).
-define(SHADOW, 419814).
-define(GROUP, 419815).

system_group_origin_migration_test_() ->
    %% A timeout on the two-case group does not replace EUnit's separate
    %% default 5s leaf timer; both fresh strict migration scenarios do I/O.
    {timeout, 900, {inorder, [
        {"fresh_419_accepts_only_typed_group_system_origin",
            {timeout, 120, ?_test(with_db(?AFTER, fun fresh/2))}},
        {"upgrade_and_rollback_preserve_historical_and_system_rows",
            {timeout, 120, ?_test(with_db(?BEFORE, fun upgrade/2))}}
    ]}}.

with_db(Target, Scenario) ->
    State = inttest_marker_db:provision(#{
        env_prefix => <<"SYSTEM_GROUP_ORIGIN419">>,
        migration_target => Target
    }),
    C = maps:get(conn, State),
    Config = #{conn => C, dir => imboy_migrate:get_scripts_path(), strict => true},
    try
        ?assertEqual({ok, Target, false}, erlang_migrate:version(Config)),
        seed(C),
        Scenario(C, Config)
    after
        inttest_marker_db:release(State)
    end.

fresh(C, _Config) ->
    previous_rows(C),
    previous_negatives(C),
    new_origin(C, 12),
    new_negatives(C),
    ?assertEqual(1, count_id(C, 12)).

upgrade(C, Config) ->
    previous_rows(C),
    previous_negatives(C),
    OldCheck = predicate(C),
    ?assertMatch({error, #error{code = <<"23514">>}}, insert_system_group(C, 12)),
    ok = erlang_migrate:up(Config, 1),
    ?assertEqual({ok, ?AFTER, false}, erlang_migrate:version(Config)),
    NewCheck = predicate(C),
    ?assertNotEqual(OldCheck, NewCheck),
    ?assertEqual(5, count_all(C)),
    %% No accepted system row yet: down succeeds with exact previous predicate.
    ok = erlang_migrate:down(Config, 1),
    ?assertEqual({ok, ?BEFORE, false}, erlang_migrate:version(Config)),
    ?assertEqual(OldCheck, predicate(C)),
    ?assertEqual(5, count_all(C)),
    ok = erlang_migrate:up(Config, 1),
    ?assertEqual({ok, ?AFTER, false}, erlang_migrate:version(Config)),
    ?assertEqual(NewCheck, predicate(C)),
    new_origin(C, 12),
    new_negatives(C),
    %% The original committed system row is append-only. Refuse the actual
    %% migration down rather than fabricating a human, removing it or forcing.
    ?assertMatch({error, _}, erlang_migrate:down(Config, 1)),
    ?assertEqual({ok, ?AFTER, true}, erlang_migrate:version(Config)),
    ?assertEqual(NewCheck, predicate(C)),
    ?assertEqual(6, count_all(C)),
    ?assertEqual(1, count_id(C, 12)).

seed(C) ->
    ok = exec(C, <<"INSERT INTO \"user\" (id,password,account,reg_ip,reg_cosv) "
        "VALUES(419811,'x','origin419_owner','127.0.0.1','x')">>),
    ok = exec(C, <<"INSERT INTO organization(id,name,owner_id,status,branding,settings,created_at,updated_at) "
        "VALUES(419810,'origin419_org',419811,'active','{}'::jsonb,'{}'::jsonb,now(),now())">>),
    ok = exec(C, <<"INSERT INTO enterprise_application(id,organization_id,application_key,name) "
        "VALUES(419812,419810,'origin419_legacy','origin419 legacy')">>),
    ok = exec(C, <<"INSERT INTO enterprise_integration_system(id,name,display_name,status) "
        "VALUES(419813,'origin419_system','origin419 system','active')">>).

previous_rows(C) ->
    %% Direct old projected human + system, group/channel projected human,
    %% nonprojected system. Origin source and human/shadow identity untouched.
    ok = accepted(insert(C, 1, <<"direct">>, <<"human">>, ?USER, ?APP, null,
        <<"enterprise_application">>, true, ?USER, ?GROUP)),
    ok = accepted(insert(C, 2, <<"direct">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, true, ?SHADOW, ?USER)),
    ok = accepted(insert(C, 3, <<"group">>, <<"human">>, ?USER, null, ?SYS,
        <<"integration_system">>, true, ?USER, ?GROUP)),
    ok = accepted(insert(C, 4, <<"channel">>, <<"human">>, ?USER, ?APP, null,
        <<"enterprise_application">>, true, ?USER, ?GROUP)),
    ok = accepted(insert(C, 5, <<"group">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, false, null, null)).

previous_negatives(C) ->
    check_rejected(insert(C, 6, <<"direct">>, <<"human">>, ?USER, ?APP, null,
        <<"enterprise_application">>, true, ?USER, ?USER)),
    check_rejected(insert(C, 7, <<"group">>, <<"human">>, ?USER, null, ?SYS,
        <<"integration_system">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 8, <<"channel">>, <<"human">>, ?USER, ?APP, null,
        <<"enterprise_application">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 9, <<"group">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, false, ?SHADOW, ?GROUP)).

new_origin(C, Id) ->
    ok = accepted(insert_system_group(C, Id)),
    ?assertEqual({<<"group">>, <<"system">>, <<"integration_system">>, null,
        null, ?SYS, true, ?SHADOW, ?GROUP}, origin_row(C, Id)).

new_negatives(C) ->
    check_rejected(insert(C, 13, <<"channel">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 14, <<"group">>, <<"system">>, null, ?APP, null,
        <<"enterprise_application">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 15, <<"group">>, <<"system">>, ?USER, null, ?SYS,
        <<"integration_system">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 16, <<"group">>, <<"system">>, null, null, null,
        <<"integration_system">>, true, ?SHADOW, ?GROUP)),
    check_rejected(insert(C, 17, <<"group">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, true, 0, ?GROUP)),
    ?assertMatch({error, #error{code = <<"23503">>}}, insert(C, 18, <<"group">>,
        <<"system">>, null, null, 419999, <<"integration_system">>, true, ?SHADOW, ?GROUP)).

insert_system_group(C, Id) ->
    insert(C, Id, <<"group">>, <<"system">>, null, null, ?SYS,
        <<"integration_system">>, true, ?SHADOW, ?GROUP).

insert(C, Id, Conv, Sender, User, App, Sys, Kind, Projected, From, To) ->
    epgsql:equery(C, <<"INSERT INTO enterprise_message_origin "
        "(id,conversation_kind,organization_id,application_id,sender_kind,sender_user_id,"
        "msg_row_id,msg_id,origin_kind,integration_system_id,journal_projected,journal_from_id,journal_to_id) "
        "VALUES ($1,$2,$3,$4,$5,$6,$1,$7,$8,$9,$10,$11,$12)">>,
        [Id, Conv, ?ORG, App, Sender, User, <<"origin419-", (integer_to_binary(Id))/binary>>,
            Kind, Sys, Projected, From, To]).

accepted({ok, 1}) -> ok.

check_rejected(Result) ->
    ?assertMatch({error, #error{code = <<"23514">>}}, Result).

exec(C, Sql) ->
    {ok, 1} = epgsql:equery(C, Sql, []),
    ok.

count_id(C, Id) ->
    {ok, _, [{N}]} = epgsql:equery(C, <<"SELECT count(*) FROM enterprise_message_origin WHERE id=$1">>, [Id]),
    N.

count_all(C) ->
    {ok, _, [{N}]} = epgsql:equery(C, <<"SELECT count(*) FROM enterprise_message_origin WHERE organization_id=$1">>, [?ORG]),
    N.

predicate(C) ->
    {ok, _, [{Def}]} = epgsql:equery(C, <<"SELECT pg_get_constraintdef(oid) FROM pg_constraint "
        "WHERE conrelid='public.enterprise_message_origin'::regclass AND conname='ck_emo_journal_origin'">>, []),
    Def.

origin_row(C, Id) ->
    {ok, _, [Row]} = epgsql:equery(C, <<"SELECT conversation_kind,sender_kind,origin_kind,sender_user_id,"
        "application_id,integration_system_id,journal_projected,journal_from_id,journal_to_id "
        "FROM enterprise_message_origin WHERE id=$1">>, [Id]),
    Row.
