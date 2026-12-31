%% Two independent Unix-socket sessions. Never fall back to the application pool.
-module(msg_journal_projection_pg).
-include_lib("kernel/include/file.hrl").
%% epgsql types host/ as an address or a hostname but hands it unchanged to gen_tcp:connect/2, which
%% also opens a Unix socket for {local, Path}. Dialyzer cannot know that; exempt only the two callers.
-dialyzer({nowarn_function, projection_connections/0}).
-dialyzer({nowarn_function, open/4}).
-export([projection_connections/0]).

projection_connections() ->
    true = self() =:= whereis(msg_journal_projection_supply),
    {ok, #{socket := Path, database := Db, writer := {W, WF}, reader := {R, RF}}} =
        application:get_env(imboy, projection_pg),
    absolute = filename:pathtype(Path),
    true = iolist_to_binary(W) =/= iolist_to_binary(R) andalso WF =/= RF,
    Base = #{host => {local, Path}, port => 0, database => Db, timeout => 2000},
    Writer = open(Base, W, WF, "imboy_journal_decision_coordinator"),
    try
        Reader = open(Base, R, RF, "imboy_journal_decision_reader"),
        {ok, Writer, Reader}
    catch
        _:_ ->
            epgsql:close(Writer),
            error(projection_reader_unavailable)
    end.

open(Base, Login, File, Role) ->
    Password = password(File),
    {ok, P} = epgsql:connect(Base#{username => Login, password => fun() -> Password end}),
    try
        {ok, _, []} = epgsql:squery(P, "SET search_path TO pg_catalog, public"),
        %% NOINHERIT login with exactly one SET grant, no admin delegation.
        Sql =
            "SELECT session_user::text FROM pg_catalog.pg_roles r "
            "JOIN pg_catalog.pg_auth_members m ON m.member=r.oid "
            "WHERE r.rolname=session_user AND NOT (r.rolsuper OR r.rolinherit OR r.rolcreatedb "
            "OR r.rolcreaterole OR r.rolreplication OR r.rolbypassrls OR m.admin_option "
            "OR m.inherit_option) AND m.set_option AND m.roleid=$1::text::regrole "
            "AND SYSTEM_USER='scram-sha-256:'||session_user::text "
            "AND NOT EXISTS (SELECT FROM pg_catalog.pg_auth_members x "
            "WHERE x.member=r.oid AND x.roleid<>m.roleid) "
            "AND NOT EXISTS (SELECT FROM pg_catalog.pg_auth_members x WHERE x.member=m.roleid) "
            "AND NOT EXISTS (SELECT FROM pg_catalog.pg_class c "
            "WHERE c.relnamespace='public'::regnamespace AND c.relkind IN ('r','p') "
            "AND left(c.relname,12)='msg_journal_' AND ("
            "has_table_privilege(r.oid,c.oid,'INSERT,UPDATE,DELETE,TRUNCATE') OR "
            "has_table_privilege(m.roleid,c.oid,'INSERT,UPDATE,DELETE,TRUNCATE') OR "
            "has_any_column_privilege(r.oid,c.oid,'INSERT,UPDATE') OR "
            "has_any_column_privilege(m.roleid,c.oid,'INSERT,UPDATE')))",
        {ok, _, [{User}]} = epgsql:equery(P, Sql, [list_to_binary(Role)]),
        User = iolist_to_binary(Login),
        {ok, _, []} = epgsql:squery(P, "SET ROLE " ++ Role),
        ok =
            case Role of
                "imboy_journal_decision_reader" ->
                    {ok, _, []} = epgsql:squery(P, "SET default_transaction_read_only=on"),
                    ok;
                _ ->
                    ok
            end,
        P
    catch
        _:_ ->
            epgsql:close(P),
            error(projection_login_rejected)
    end.

password(Path) ->
    try
        absolute = filename:pathtype(Path),
        {ok, #file_info{type = regular, inode = Id}} = file:read_link_info(Path),
        {ok, F} = file:open(Path, [raw, binary, read]),
        read_password(F, Id)
    catch
        _:_ -> error(projection_credential_unavailable)
    end.

read_password(F, Id) ->
    try
        {ok, #file_info{type = regular, inode = Id, mode = M, links = 1, size = N}} = file:read_file_info(
            F
        ),
        0 = M band 8#177,
        true = N > 0 andalso N =< 1024,
        {ok, <<B:N/binary>>} = file:read(F, N + 1),
        nomatch = binary:match(B, [<<0>>, <<"\r">>, <<"\n">>]),
        B
    after
        file:close(F)
    end.
