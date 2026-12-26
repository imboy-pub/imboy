%% Private fixture module, compiled outside the release. Only the local
%% controller can publish plans. No plan or key is accepted over RPC.
-module(pg30_slot_authority).
-behaviour(gen_server).
-export([start_link/0, sync/0, init/1, handle_call/3, handle_cast/2, format_status/1]).

start_link() -> gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).
sync() -> gen_server:call(?MODULE, sync, 65000).

init([]) ->
    {ok, File} = application:get_env(imboy, projection_fixture_file),
    {ok, [#{node := Node, root := Root}]} = file:consult(File),
    Node = atom_to_list(node()),
    {ok, Root} = application:get_env(imboy_journal, projection_authority),
    {ok, File}.

handle_call({projection_context, Root, Pid, Instance}, {Caller, _}, File) ->
    Reply =
        try
            Caller = whereis(msg_journal_grant_coordinator),
            Pid = whereis(msg_journal_projector),
            #{instance := Instance} = msg_journal_projector:status(),
            {ok, [#{root := Root, key := Key, port := Port, writer := W, reader := R}]} = file:consult(
                File
            ),
            Writer = connect(Port, "pg30_owner_writer", W),
            Reader = connect(Port, "pg30_owner_reader", R),
            {ok, [], []} = epgsql:squery(Writer, "SET ROLE imboy_journal_decision_coordinator"),
            {ok, [], []} = epgsql:squery(Reader, "SET ROLE imboy_journal_decision_reader"),
            {ok, [], []} = epgsql:squery(Reader, "SET default_transaction_read_only=on"),
            {ok, #{
                authority => Root,
                server => remote,
                reader => Reader,
                writer => Writer,
                sign => fun(Data) -> crypto:sign(eddsa, none, Data, [Key, ed25519]) end
            }}
        catch
            _:_ -> {error, controller_context_rejected}
        end,
    {reply, Reply, File};
handle_call(sync, _, File) ->
    Reply =
        try
            {ok, [#{root := Root, node := N}]} = file:consult(File),
            {ok, [{N, K, Prev, #{authority := Root, instance := I} = Next}]} = file:consult(
                File ++ ".plan"
            ),
            N = atom_to_list(node()),
            #{managed := true, instance := I} = msg_journal_projector:status(),
            ok = msg_journal_grant_coordinator:install(K, Prev, Next, 600000),
            ok
        catch
            _:_ -> {error, plan_rejected}
        end,
    {reply, Reply, File};
handle_call(_, _, File) ->
    {reply, {error, unauthorized}, File}.

connect(Port, User, Password) ->
    {ok, Conn} = epgsql:connect(
        "127.0.0.1",
        User,
        Password,
        #{port => Port, database => "imboy_pg30_isolated", timeout => 5000}
    ),
    Conn.

handle_cast(_, File) -> {noreply, File}.
format_status(_) -> #{}.
