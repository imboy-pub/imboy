-module(msg_journal_c2g_schema_gate).
-moduledoc "Typed C2G attachment writing requires the Journal reader-cohort admission floor.".

-export([attachments_enabled/0, reader_binding/0]).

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

reader_digest() ->
    Readers = [
        msg_journal_c2g_event,
        msg_journal_c2g_projection,
        msg_journal_c2g_delivery,
        msg_journal_c2g_offline
    ],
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
    crypto:hash(sha256, term_to_binary({c2g_reader_v4, Digests}, [deterministic])).
