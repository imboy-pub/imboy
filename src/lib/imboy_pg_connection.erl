-module(imboy_pg_connection).

-moduledoc "PostgreSQL 连接建立封装 —— epgsql:connect 后统一设置 statement_timeout。".
-export([connect/1, connect_role_projector/1, role_projector_ready/0]).

-include_lib("epgsql/include/epgsql.hrl").

-define(DEFAULT_STATEMENT_TIMEOUT_MS, 15000).

-spec connect(map()) -> {ok, pid()} | {error, term()}.
connect(Options) ->
    case epgsql:connect(Options) of
        {ok, Conn} ->
            Timeout = statement_timeout_ms(),
            Sql = [<<"SET statement_timeout TO ">>, integer_to_binary(Timeout)],
            case epgsql:squery(Conn, Sql) of
                {ok, _, _} ->
                    warm_search_dictionary(Conn);
                {error, Reason} ->
                    ok = epgsql:close(Conn),
                    {error, {statement_timeout_setup_failed, Reason}}
            end;
        Error ->
            Error
    end.

%% Validate the dedicated database capability when a pool member starts.
%% Keep the successful observation through a PostgreSQL outage on this VM.
connect_role_projector(#{username := Username} = Options) ->
    Pool = whereis(pgsql_journal_role),
    case connect(Options) of
        {ok, Conn} -> verify_role_projector(Conn, {Username, Pool});
        {error, _} = Error -> Error
    end.

role_projector_ready() ->
    case application:get_env(imboy, journal_role_pg_conf) of
        {ok, #{username := Username}} ->
            case whereis(pgsql_journal_role) of
                Pool when is_pid(Pool) -> role_projector_ready(Username, Pool);
                _ -> false
            end;
        _ ->
            false
    end.

role_projector_ready(Username, Pool) ->
    Key = {?MODULE, role_projector},
    case persistent_term:get(Key, undefined) =:= {Username, Pool} of
        true ->
            true;
        false ->
            %% A pool that booted while PG was down may only refill on checkout.
            _ = elib_pg_journal_role:with_journal_role_projection_tx(fun(_) -> ok end),
            persistent_term:get(Key, undefined) =:= {Username, Pool}
    end.

verify_role_projector(Conn, Capability) ->
    Sql =
        <<"SELECT pg_has_role(current_user, 'imboy_journal_role_projector', 'USAGE') ",
            "AND NOT rolsuper AND NOT rolcreaterole ", "AND has_function_privilege(current_user, ",
            "'public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer)', 'EXECUTE') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'SELECT') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'INSERT') ",
            "AND has_table_privilege(current_user, 'public.msg_journal_projector_checkpoint', 'UPDATE') ",
            "AND NOT has_column_privilege(current_user, 'public.group', 'owner_uid', 'UPDATE') ",
            "AND NOT has_column_privilege(current_user, 'public.group_member', 'role', 'UPDATE') ",
            "FROM pg_catalog.pg_roles WHERE rolname=current_user">>,
    try epgsql:squery(Conn, Sql) of
        {ok, _, [{<<"t">>}]} ->
            persistent_term:put({?MODULE, role_projector}, Capability),
            {ok, Conn};
        {ok, _, _} ->
            close_invalid_role_projector(
                Conn, Capability, journal_role_projection_privilege_mismatch
            );
        {error, Reason} ->
            case imboy_dependency_guard:postgres_failure({error, Reason}) of
                true ->
                    close_role_projector(Conn, journal_role_projection_connection_lost);
                false ->
                    close_invalid_role_projector(
                        Conn, Capability, journal_role_projection_privilege_check_failed
                    )
            end
    catch
        exit:_ -> close_role_projector(Conn, journal_role_projection_connection_lost)
    end.

close_invalid_role_projector(Conn, Capability, Reason) ->
    Key = {?MODULE, role_projector},
    case persistent_term:get(Key, undefined) of
        Capability -> persistent_term:erase(Key);
        _ -> ok
    end,
    close_role_projector(Conn, Reason).

close_role_projector(Conn, Reason) ->
    try
        epgsql:close(Conn)
    catch
        exit:_ -> ok
    end,
    {error, Reason}.

%% Initialise Jieba in this PostgreSQL backend before a message holds its
%% acceptance locks. The catalog lookup returns no row if Jieba is absent.
warm_search_dictionary(Conn) ->
    Sql =
        <<"SELECT pg_catalog.to_tsvector(c.oid::pg_catalog.regconfig, '消息搜索初始化') "/utf8,
            "FROM pg_catalog.pg_ts_config AS c JOIN pg_catalog.pg_namespace AS n ",
            "ON n.oid = c.cfgnamespace WHERE n.nspname = 'public' AND c.cfgname = 'jiebacfg'">>,
    try epgsql:squery(Conn, Sql) of
        {ok, _, _} ->
            connected(Conn);
        {error, #error{code = <<"08", _/binary>>} = Reason} ->
            warmup_connection_failed(Conn, Reason);
        {error, #error{severity = error}} ->
            %% An optional warm-up can time out under the configured statement
            %% limit. The standalone statement leaves a live session usable.
            connected(Conn);
        {error, Reason} ->
            warmup_connection_failed(Conn, Reason)
    catch
        exit:Reason -> warmup_connection_failed(Conn, Reason)
    end.

connected(Conn) ->
    case is_process_alive(Conn) of
        true -> {ok, Conn};
        false -> {error, {search_warmup_connection_failed, closed}}
    end.

warmup_connection_failed(Conn, Reason) ->
    _ = epgsql:close(Conn),
    {error, {search_warmup_connection_failed, Reason}}.

statement_timeout_ms() ->
    case config_ds:env(statement_timeout_ms, ?DEFAULT_STATEMENT_TIMEOUT_MS) of
        Value when is_integer(Value), Value >= 100, Value =< 300000 -> Value;
        _ -> ?DEFAULT_STATEMENT_TIMEOUT_MS
    end.
