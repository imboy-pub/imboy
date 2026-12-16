-module(organization_direct_conversation_migration_pg_tests).
-moduledoc """
Migration 385 up / down / up on a disposable database: the conversation keys,
the visibility table, its backfill and its trigger come and go together, and
membership rows keep accepting writes.
""".

-include_lib("eunit/include/eunit.hrl").

-define(VERSION, 385).

roundtrip_test_() ->
    {timeout, 900, {setup, fun setup/0, fun inttest_marker_db:release/1, fun roundtrip/1}}.

setup() ->
    inttest_marker_db:provision(#{
        env_prefix => <<"INTBE04_INTTEST">>,
        connect_extra => #{codecs => [{epgsql_codec_rfc3339_bin, []}]}
    }).

roundtrip(State) ->
    [?_test(up_down_up(State))].

up_down_up(#{conn := Conn}) ->
    Head = inttest_marker_db:migration_head(),
    ?assert(Head >= ?VERSION),
    Config = #{conn => Conn, dir => "priv/migrations", strict => true},
    %% Later migrations of other lanes are not this test's business.
    ok =
        case Head > ?VERSION of
            true -> erlang_migrate:goto(Config, ?VERSION);
            false -> ok
        end,
    ?assertMatch({ok, ?VERSION, false}, erlang_migrate:version(Config)),
    present(Conn),

    Previous = previous_version(),
    ok = erlang_migrate:goto(Config, Previous),
    ?assertMatch({ok, Previous, false}, erlang_migrate:version(Config)),
    absent(Conn),

    %% Rows that exist before the upgrade are backfilled by status.
    #{org := Org, owner := Owner, active := Active, suspended := Suspended} = seed(Conn),
    ok = erlang_migrate:goto(Config, ?VERSION),
    present(Conn),
    ?assertEqual(unbounded, visible_since(Conn, Org, Owner)),
    ?assertEqual(unbounded, visible_since(Conn, Org, Active)),
    ?assertEqual(never, visible_since(Conn, Org, Suspended)),

    %% Membership writes keep working with the trigger in place.
    ok = exec(
        Conn,
        <<"UPDATE public.organization_member SET role='admin' WHERE organization_id=$1 AND user_id=$2">>,
        [
            Org, Active
        ]
    ),
    ?assertEqual(unbounded, visible_since(Conn, Org, Active)),
    ok = exec(
        Conn,
        <<"UPDATE public.organization_member SET status='removed' WHERE organization_id=$1 AND user_id=$2">>,
        [
            Org, Active
        ]
    ),
    ?assertEqual(never, visible_since(Conn, Org, Active)),
    ok = exec(
        Conn,
        <<"UPDATE public.organization_member SET status='active' WHERE organization_id=$1 AND user_id=$2">>,
        [Org, Active]
    ),
    ?assertMatch({since, _}, visible_since(Conn, Org, Active)),
    ok = exec(
        Conn,
        <<"DELETE FROM public.organization_member WHERE organization_id=$1 AND user_id=$2">>,
        [
            Org, Suspended
        ]
    ),
    ?assertEqual(never, visible_since(Conn, Org, Suspended)).

present(Conn) ->
    ?assertEqual(
        6,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_attribute a",
                " JOIN pg_catalog.pg_class c ON c.oid=a.attrelid",
                " JOIN pg_catalog.pg_namespace n ON n.oid=c.relnamespace",
                " WHERE n.nspname='public'",
                " AND c.relname IN ('msg_store_staging','msg_c2c','msg_store')",
                " AND a.attname IN ('conversation_kind','conversation_id') AND NOT a.attisdropped"
            >>
        )
    ),
    ?assert(
        scalar(
            Conn,
            <<"SELECT to_regclass('public.organization_direct_conversation_visibility') IS NOT NULL">>
        ) =:= true
    ),
    ?assert(
        scalar(
            Conn,
            <<"SELECT to_regprocedure('public.fn_organization_direct_conversation_visibility()') IS NOT NULL">>
        ) =:= true
    ),
    ?assertEqual(
        1,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_trigger WHERE tgname=",
                "'trg_organization_direct_conversation_visibility' AND NOT tgisinternal"
            >>
        )
    ),
    ?assertEqual(
        2,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_indexes WHERE schemaname='public'",
                " AND indexname IN ('i_msg_c2c_orgdm','i_msg_store_orgdm')"
            >>
        )
    ),
    ?assertEqual(
        3,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_constraint WHERE conname IN",
                "('ck_msg_store_staging_conversation','ck_msg_c2c_conversation','ck_msg_store_conversation')"
            >>
        )
    ).

absent(Conn) ->
    ?assertEqual(
        0,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_attribute a",
                " JOIN pg_catalog.pg_class c ON c.oid=a.attrelid",
                " JOIN pg_catalog.pg_namespace n ON n.oid=c.relnamespace",
                " WHERE n.nspname='public'",
                " AND c.relname IN ('msg_store_staging','msg_c2c','msg_store')",
                " AND a.attname IN ('conversation_kind','conversation_id') AND NOT a.attisdropped"
            >>
        )
    ),
    ?assert(
        scalar(
            Conn,
            <<"SELECT to_regclass('public.organization_direct_conversation_visibility') IS NOT NULL">>
        ) =:= false
    ),
    ?assert(
        scalar(
            Conn,
            <<"SELECT to_regprocedure('public.fn_organization_direct_conversation_visibility()') IS NOT NULL">>
        ) =:= false
    ),
    ?assertEqual(
        0,
        scalar(
            Conn,
            <<
                "SELECT count(*) FROM pg_catalog.pg_trigger WHERE tgname=",
                "'trg_organization_direct_conversation_visibility'"
            >>
        )
    ).

%% One organization (its owner row is created by the schema), one more active
%% member and one suspended member.
seed(Conn) ->
    Org = 9_000_000_000_000 + erlang:unique_integer([positive, monotonic]),
    Owner = Org + 1,
    Active = Org + 2,
    Suspended = Org + 3,
    lists:foreach(
        fun(U) ->
            ok = exec(
                Conn,
                <<
                    "INSERT INTO public.\"user\"(id,password,account,nickname,avatar,email,mobile,reg_ip,reg_cosv)",
                    " VALUES ($1,'x',$2,$3,'',NULL,NULL,'127.0.0.1','x')"
                >>,
                [U, <<"orgdm-seed-", (integer_to_binary(U))/binary>>, <<"seed">>]
            )
        end,
        [Owner, Active, Suspended]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization(id,name,owner_id,status) VALUES ($1,'orgdm-seed',$2,'active')">>,
        [Org, Owner]
    ),
    ok = exec(
        Conn,
        <<"INSERT INTO public.organization_member(organization_id,user_id,role,status) VALUES ($1,$2,'member','active'),($1,$3,'member','suspended')">>,
        [Org, Active, Suspended]
    ),
    #{org => Org, owner => Owner, active => Active, suspended => Suspended}.

previous_version() ->
    Versions = [
        Version
     || Path <- filelib:wildcard("priv/migrations/*.up.sql"),
        Version <- [list_to_integer(string:substr(filename:basename(Path), 1, 8))],
        Version < ?VERSION
    ],
    lists:max(Versions).

visible_since(Conn, Org, User) ->
    {ok, _, [{Blocked, Unbounded, SinceMs}]} = epgsql:equery(
        Conn,
        <<
            "SELECT visible_since = 'infinity'::timestamptz,",
            " visible_since = '-infinity'::timestamptz,",
            " CASE WHEN visible_since IN ('infinity'::timestamptz,'-infinity'::timestamptz)",
            " THEN NULL ELSE floor(extract(epoch FROM visible_since)*1000)::bigint END",
            " FROM public.organization_direct_conversation_visibility",
            " WHERE organization_id=$1 AND user_id=$2"
        >>,
        [Org, User]
    ),
    case {Blocked, Unbounded} of
        {true, _} -> never;
        {_, true} -> unbounded;
        _ -> {since, SinceMs}
    end.

exec(Conn, Sql, Params) ->
    {ok, _} = epgsql:equery(Conn, Sql, Params),
    ok.

scalar(Conn, Sql) ->
    {ok, _, [{Value}]} = epgsql:equery(Conn, Sql),
    Value.

scalar(Conn, Sql, Params) ->
    {ok, _, [{Value}]} = epgsql:equery(Conn, Sql, Params),
    Value.
