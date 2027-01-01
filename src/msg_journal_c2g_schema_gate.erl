-module(msg_journal_c2g_schema_gate).
-moduledoc "Typed C2G attachment writing requires the Journal reader-cohort admission floor.".

-export([attachments_enabled/0, reader_binding/0, system_reader_binding/0,
    bootstrap_embedded_reader/0, install_embedded_system_reader_floor/3, embedded_system_reader_binding/0]).

-ifdef(TEST).
-export([await_embedded_reader_floor/5, system_reader_modules/0]).
-endif.

-spec attachments_enabled() -> boolean().
attachments_enabled() ->
    Timeout = application:get_env(imboy_journal, default_timeout, 5000),
    try
        true = is_integer(Timeout) andalso Timeout > 0,
        case msg_journal_route_dispatch:mode() of
            remote -> msg_journal_route_group_read:c2g_attachment_write_ready(Timeout) =:= true;
            local -> embedded_ready(Timeout)
        end
    catch
        _:_ -> false
    end.

embedded_ready(Timeout) ->
    %% A local single Journal has no remote ordinary read path. Require the
    %% Backend single-node topology and its actual loaded reader identities;
    %% the Journal independently verifies its physical topology before
    %% committing its irreversible reader floor.
    [] = application:get_env(imboy, cluster_nodes, []),
    ready = application:get_env(imboy, lifecycle, starting),
    Digest = reader_digest(),
    imboy_journal:ensure_embedded_reader_floor(Digest, Timeout) =:= true.

%% Trusted deployment controller RPC; the authenticated remote peer returns its
%% actual certificate fingerprint, rather than inferring it from a key path.
-spec reader_binding() ->
    {ok, binary(), binary(), legacy | {active, pos_integer()} | {inactive, pos_integer()}}
    | {error, unavailable}.
reader_binding() ->
    try
        remote = msg_journal_route_dispatch:mode(),
        Lifecycle = application:get_env(imboy, lifecycle, starting),
        true = (Lifecycle =:= starting orelse Lifecycle =:= ready),
        true = is_pid(whereis(msg_journal_transport_client)),
        {ok, Fingerprint, Admission} = msg_journal_route_group_read:c2g_attachment_reader_identity(
            5000
        ),
        true = is_binary(Fingerprint) andalso byte_size(Fingerprint) =:= 64,
        {ok, Fingerprint, reader_digest(), Admission}
    catch
        _:_ -> {error, unavailable}
    end.

%% Trusted rollout inventory only: separate domain tag, same actual loaded
%% reader hashes. A v4 receipt cannot authorize the new schema-5 floor.
%% No embedded auto-install or production controller action here.
-spec system_reader_binding() ->
    {ok, binary(), binary(), legacy | {active, pos_integer()} | {inactive, pos_integer()}}
    | {error, unavailable}.
system_reader_binding() ->
    try
        remote = msg_journal_route_dispatch:mode(),
        Lifecycle = application:get_env(imboy, lifecycle, starting),
        true = (Lifecycle =:= starting orelse Lifecycle =:= ready),
        true = is_pid(whereis(msg_journal_transport_client)),
        {ok, Fingerprint, Admission} = msg_journal_route_group_read:c2g_attachment_reader_identity(5000),
        true = is_binary(Fingerprint) andalso byte_size(Fingerprint) =:= 64,
        {ok, Fingerprint, reader_digest(c2g_reader_v5, system_reader_modules()), Admission}
    catch
        _:_ -> {error, unavailable}
    end.

%% Versioned explicit local controller inventory. Identity independently
%% validates actual module bytes and the local single-member topology.
-spec embedded_system_reader_binding() -> {ok,binary(),binary(),term()} | {error,unavailable}.
embedded_system_reader_binding() ->
    try
        local=msg_journal_route_dispatch:mode(),
        []=application:get_env(imboy,cluster_nodes,[]),
        single=application:get_env(imboy_journal,mode,single),
        []=imboy_journal_sup:transport_children(),
        undefined=whereis(imboy_journal_transport),
        {ok,[Member],Member}=imboy_journal:health(),
        true=element(2,Member)=:=node(),
        {ok,Fingerprint,Digest}=imboy_journal_embedded_reader:identity(system_reader_modules()),
        {ok,Floor,_}=imboy_journal:c2g_reader_floor_status(5000),
        {ok,Fingerprint,Digest,Floor}
    catch
        Class:_ ->
            logger:warning("Embedded system reader binding unavailable class=~p", [Class]),
            {error,unavailable}
    end.

%% No auto upgrade during startup. Existing floor5 must match actual loaded
%% reader bundle; legacy/schema4 keeps the existing ordinary startup.
bootstrap_embedded_reader() ->
    case {msg_journal_route_dispatch:mode(), application:get_env(imboy_journal, mode, single)} of
        {remote,_} -> ok;
        {local,disabled} -> ok;
        {local,cluster} ->
            %% A fresh non-seed has published its bootstrap offer, but its
            %% Journal server_id is still member_not_ready until the seed has
            %% synchronized and activated the Ra member. Keep this OTP app
            %% starting (no listeners) while the independently running
            %% Journal cluster elects a leader and admits a consistent query.
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            Budget = application:get_env(imboy_journal, cluster_bootstrap_timeout, 60000),
            case is_integer(Timeout) andalso Timeout > 0 andalso is_integer(Budget) andalso Budget > 0 of
                true ->
                    Clock = fun() -> erlang:monotonic_time(millisecond) end,
                    Deadline = Clock() + Budget,
                    Floor = await_embedded_reader_floor(
                        Deadline, Timeout,
                        fun imboy_journal:c2g_reader_floor_status/1, Clock, fun timer:sleep/1
                    ),
                    case Deadline - Clock() of
                        Left when Left > 0 -> apply_embedded_reader_floor(Floor, erlang:min(Timeout, Left));
                        _ -> erlang:error(embedded_reader_floor_unknown)
                    end;
                false ->
                    erlang:error(embedded_reader_floor_unknown)
            end;
        {local,_} ->
            Timeout=application:get_env(imboy_journal,default_timeout,5000),
            apply_embedded_reader_floor(imboy_journal:c2g_reader_floor_status(Timeout), Timeout)
    end.

apply_embedded_reader_floor({ok,legacy,_}, _) -> ok;
apply_embedded_reader_floor({ok,#{schema:=4},_}, _) -> ok;
apply_embedded_reader_floor({ok,#{schema:=5},_}, Timeout) ->
    case imboy_journal:register_embedded_system_reader(system_reader_modules(),Timeout) of
        ok -> ok;
        {error,Reason} -> erlang:error({embedded_reader_admission_failed,Reason})
    end;
apply_embedded_reader_floor(_, _) -> erlang:error(embedded_reader_floor_unknown).

%% Never infer a floor from a timeout or from local uncommitted state.
%% Budget and per-query timeout are both monotonic and bounded; any unsupported
%% non-transient reply terminates startup. No floor installation is reachable.
await_embedded_reader_floor(Deadline, Timeout, Query, Clock, Sleep) ->
    Remaining = Deadline - Clock(),
    case Remaining > 0 of
        false -> erlang:error(embedded_reader_floor_unknown);
        true ->
            Reply = Query(erlang:min(Timeout, Remaining)),
            Left = Deadline - Clock(),
            case Left > 0 of
                false -> erlang:error(embedded_reader_floor_unknown);
                true ->
                    case retry_reader_floor(Reply) of
                        true ->
                            Sleep(erlang:min(100, Left)),
                            await_embedded_reader_floor(Deadline, Timeout, Query, Clock, Sleep);
                        false -> Reply
                    end
            end
    end.

retry_reader_floor({error,member_not_ready}) -> true;
retry_reader_floor({error,no_leader}) -> true;
retry_reader_floor({error,timeout}) -> true;
retry_reader_floor({error,{journal_unavailable,_}}) -> true;
retry_reader_floor({timeout,_}) -> true;
retry_reader_floor(_) -> false.

%% Explicit deployment-controller call, never on normal read/send/start.
-spec install_embedded_system_reader_floor(pos_integer(), [binary()], binary()) -> term().
install_embedded_system_reader_floor(Epoch, Retiring, Receipt) ->
    try
        local=msg_journal_route_dispatch:mode(),
        []=application:get_env(imboy,cluster_nodes,[]),
        Lifecycle=application:get_env(imboy,lifecycle,starting),
        true=(Lifecycle=:=starting orelse Lifecycle=:=draining),
        Timeout=application:get_env(imboy_journal,default_timeout,5000),
        case imboy_journal:install_embedded_system_reader_floor(
            Epoch,system_reader_modules(),Retiring,Receipt,Timeout) of
            {ok,ok,_}=Success ->
                case imboy_journal:install_enterprise_group_member_control_floor(
                    Epoch,Receipt,Timeout) of
                    {ok,ok,_}->Success;
                    MarkerError->MarkerError
                end;
            FloorError->FloorError
        end
    catch
        Class:_ ->
            logger:warning("Embedded system reader controller precondition failed class=~p", [Class]),
            {error,reader_controller_precondition_failed}
    end.

reader_digest() -> reader_digest(c2g_reader_v4, attachment_reader_modules()).
attachment_reader_modules() -> [
    msg_journal_c2g_event,msg_journal_c2g_projection,msg_journal_c2g_delivery,msg_journal_c2g_offline].
%% Bind the same exact schema-5 manifest to membership control and the
%% workspace-human removal/rejoin producer, facade, receipt and parent-grant
%% contract. Do not change the earlier attachment-only schema-4 identity.
system_reader_modules() -> attachment_reader_modules() ++ [
    imboy_journal_enterprise_group_member_event,
    enterprise_group_system_mutation_projector,
    msg_journal_c2g_control_projection,
    msg_journal_c2c_projector_callback,
    imboy_journal_group_removal,
    imboy_journal_member_receipt,
    imboy_journal,
    imboy_journal_group_auth,
    workspace_qr_rejoin_authority,
    group_journal_rejoin_logic].

reader_digest(Domain, Readers) ->
    Digests = [
        begin
            {module, M} = code:ensure_loaded(M),
            Loaded = M:module_info(md5),
            {M, Bytes, _} = code:get_object_code(M),
            {ok, {M, Loaded}} = beam_lib:md5(Bytes),
            {M, Loaded}
        end
     || M <- Readers
    ],
    crypto:hash(sha256, term_to_binary({Domain, Digests}, [deterministic])).
