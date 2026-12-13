-module(msg_journal_enterprise_idempotency).
-moduledoc """
Request identity and committed response bytes for enterprise message idempotency.
The caller must claim the scope and save the receipt in one Ra transition
with the message write. This module does not allocate or commit a message.
""".

-export([
    prepare/5,
    committed_receipt/5,
    lookup/3,
    prepare_pg_receipt/1,
    prepare_pg_occupancy/1,
    external_request/1
]).
-export_type([request/0]).

-define(MAX_INT, 16#7fffffffffffffff).
-define(MAX_RESPONSE_BYTES, 1048576).
-define(MAX_WAL_RESPONSE_BYTES, 4096).
-define(KEY_PREFIX, "enterprise-message-idempotency:v1:").

-type request() :: #{
    key := binary(),
    digest := <<_:256>>,
    ttl_ms := pos_integer()
}.

-type response() :: #{
    resource_id := pos_integer() | null,
    response_code := 200..299,
    response_body := binary()
}.

-spec prepare(map(), binary(), binary(), binary(), binary() | map() | list()) ->
    {ok, request()} | {error, invalid_request | non_canonical}.
prepare(Ctx, Key, Method, Path, Body) when is_binary(Method), is_binary(Path) ->
    case {scope(Ctx), enterprise_internal_idempotency:valid_key(Key)} of
        {{ok, Org, Kind, Source}, true} ->
            case enterprise_internal_idempotency:request_digest(Method, Path, Body) of
                {ok, Digest} ->
                    {ok, #{
                        key => scope_key(Org, Kind, Source, Key),
                        digest => binary:decode_hex(Digest),
                        ttl_ms => enterprise_internal_idempotency:ttl_seconds() * 1000
                    }};
                Error ->
                    Error
            end;
        _ ->
            {error, invalid_request}
    end;
prepare(_, _, _, _, _) ->
    {error, invalid_request}.

-spec external_request(map()) -> {ok, request()} | {error, invalid_request}.
external_request(#{
    organization_id := Org,
    source_kind := Kind,
    source_id := Source,
    idempotency_key := Key,
    digest := <<_:32/binary>> = Digest
}) when
    is_integer(Org),
    Org > 0,
    Org =< ?MAX_INT,
    is_integer(Source),
    Source > 0,
    Source =< ?MAX_INT,
    (Kind =:= application orelse Kind =:= integration_system)
->
    case enterprise_internal_idempotency:valid_key(Key) of
        true ->
            {ok, #{
                key => scope_key(Org, Kind, Source, Key),
                digest => Digest,
                ttl_ms => enterprise_internal_idempotency:ttl_seconds() * 1000
            }};
        false ->
            {error, invalid_request}
    end;
external_request(_) ->
    {error, invalid_request}.

scope_key(Org, Kind, Source, Key) ->
    ScopeBytes = term_to_binary({Org, Kind, Source, Key}, [deterministic]),
    <<?KEY_PREFIX, (crypto:hash(sha256, ScopeBytes))/binary>>.

%% Convert a completed PG receipt selected from a write-fenced snapshot.
%% The database reader supplies the historical absolute expiry, not a new TTL.
%% Response bytes remain opaque, including whitespace and field ordering.
-spec prepare_pg_receipt(map()) -> {ok, map()} | {error, invalid_receipt}.
prepare_pg_receipt(
    #{
        <<"resource_type">> := Type,
        <<"resource_id">> := Id,
        <<"response_code">> := Code,
        <<"response_body">> := Body
    } = Row
) when
    (Type =:= <<"enterprise_message">> orelse Type =:= <<"enterprise_channel_message">>),
    is_integer(Code),
    Code >= 200,
    Code < 300,
    is_binary(Body),
    byte_size(Body) > 0,
    byte_size(Body) =< ?MAX_WAL_RESPONSE_BYTES
->
    case {pg_identity(Row), encode_resource_id(Id)} of
        {{ok, Identity}, {ok, _}} ->
            {ok, Identity#{
                response => #{resource_id => Id, response_code => Code, response_body => Body}
            }};
        _ ->
            {error, invalid_receipt}
    end;
prepare_pg_receipt(_) ->
    {error, invalid_receipt}.

%% Non-messaging routes share the same PG key constraint but keep their
%% response data in PG. Never include their response in a WAL occupancy record.
-spec prepare_pg_occupancy(map()) -> {ok, map()} | {error, invalid_receipt}.
prepare_pg_occupancy(#{<<"resource_type">> := Type} = Row) when
    is_binary(Type),
    byte_size(Type) > 0,
    Type =/= <<"enterprise_message">>,
    Type =/= <<"enterprise_channel_message">>
->
    case pg_identity(Row) of
        {ok, Identity} -> {ok, Identity#{occupancy => external_route}};
        Error -> Error
    end;
prepare_pg_occupancy(_) ->
    {error, invalid_receipt}.

pg_identity(#{
    <<"organization_id">> := Org,
    <<"source_kind">> := SourceKind,
    <<"source_id">> := Source,
    <<"idempotency_key">> := Key,
    <<"request_digest">> := Digest,
    <<"expires_at_ms">> := Expires
}) when
    is_integer(Org),
    Org > 0,
    Org =< ?MAX_INT,
    is_integer(Source),
    Source > 0,
    Source =< ?MAX_INT,
    is_binary(Digest),
    byte_size(Digest) =:= 64,
    is_integer(Expires),
    Expires > 0,
    Expires < ?MAX_INT
->
    case {pg_source_kind(SourceKind), enterprise_internal_idempotency:valid_key(Key)} of
        {{ok, Kind}, true} ->
            try binary:decode_hex(Digest) of
                Raw ->
                    case binary:encode_hex(Raw, lowercase) of
                        Digest ->
                            {ok, #{
                                key => scope_key(Org, Kind, Source, Key),
                                digest => Raw,
                                expires_at_ms => Expires
                            }};
                        _ ->
                            {error, invalid_receipt}
                    end
            catch
                error:badarg -> {error, invalid_receipt}
            end;
        _ ->
            {error, invalid_receipt}
    end;
pg_identity(_) ->
    {error, invalid_receipt}.

pg_source_kind(<<"application">>) -> {ok, application};
pg_source_kind(<<"integration_system">>) -> {ok, integration_system};
pg_source_kind(_) -> error.

scope(#{organization_id := Org} = Ctx) when is_integer(Org), Org > 0, Org =< ?MAX_INT ->
    %% Same domain split as the PostgreSQL primary key. Do not key by the
    %% actor, credential, endpoint, or resource. The latter two affect digest.
    case maps:get(source_kind, Ctx, application) of
        application -> source(Org, application, maps:get(application_id, Ctx, undefined));
        integration_system -> source(Org, integration_system, maps:get(source_id, Ctx, undefined));
        _ -> {error, invalid_request}
    end;
scope(_) ->
    {error, invalid_request}.

source(Org, Kind, Id) when is_integer(Id), Id > 0, Id =< ?MAX_INT ->
    {ok, Org, Kind, Id};
source(_, _, _) ->
    {error, invalid_request}.

%% AcceptedAt is the replicated clock of the successful message transition,
%% not a request timestamp. Status and body are the original response.
-spec committed_receipt(request(), pos_integer(), pos_integer() | null, 200..299, binary()) ->
    {ok, binary()} | {error, invalid_receipt}.
committed_receipt(
    #{
        key := <<?KEY_PREFIX, Scope:32/binary>>,
        digest := <<Digest:32/binary>>,
        ttl_ms := Ttl
    },
    AcceptedAt,
    ResourceId,
    Status,
    Body
) when
    is_integer(AcceptedAt),
    AcceptedAt > 0,
    AcceptedAt =< ?MAX_INT,
    is_integer(Ttl),
    Ttl > 0,
    Ttl =< ?MAX_INT - AcceptedAt,
    is_integer(Status),
    Status >= 200,
    Status < 300,
    is_binary(Body),
    byte_size(Body) > 0,
    byte_size(Body) =< ?MAX_RESPONSE_BYTES
->
    case encode_resource_id(ResourceId) of
        {ok, Id} ->
            ExpiresAt = AcceptedAt + Ttl,
            {ok,
                <<1, Scope/binary, Digest/binary, AcceptedAt:64, ExpiresAt:64, Id:64, Status:16,
                    Body/binary>>};
        Error ->
            Error
    end;
committed_receipt(_, _, _, _, _) ->
    {error, invalid_receipt}.

encode_resource_id(null) -> {ok, 0};
encode_resource_id(Id) when is_integer(Id), Id > 0, Id =< ?MAX_INT -> {ok, Id};
encode_resource_id(_) -> {error, invalid_receipt}.

%% The request may use a different configured TTL on retry. The original
%% receipt's replicated expiry determines when its key becomes reusable.
-spec lookup(request(), missing | binary(), pos_integer()) ->
    new | {replay, response()} | {error, digest_conflict | invalid_receipt}.
lookup(#{key := <<?KEY_PREFIX, _:32/binary>>, digest := <<_:256>>}, missing, Now) when
    is_integer(Now), Now > 0, Now =< ?MAX_INT
->
    new;
lookup(
    #{key := <<?KEY_PREFIX, Scope:32/binary>>, digest := <<Digest:32/binary>>},
    <<1, Scope:32/binary, StoredDigest:32/binary, AcceptedAt:64, ExpiresAt:64, ResourceId:64,
        Status:16, Body/binary>>,
    Now
) when
    is_integer(Now),
    Now >= AcceptedAt,
    Now =< ?MAX_INT,
    AcceptedAt > 0,
    ExpiresAt > AcceptedAt,
    ExpiresAt =< ?MAX_INT,
    ResourceId =< ?MAX_INT,
    Status >= 200,
    Status < 300,
    byte_size(Body) > 0,
    byte_size(Body) =< ?MAX_RESPONSE_BYTES
->
    if
        Now > ExpiresAt ->
            new;
        StoredDigest =/= Digest ->
            {error, digest_conflict};
        true ->
            Id =
                case ResourceId of
                    0 -> null;
                    _ -> ResourceId
                end,
            {replay, #{resource_id => Id, response_code => Status, response_body => Body}}
    end;
lookup(_, _, _) ->
    {error, invalid_receipt}.
