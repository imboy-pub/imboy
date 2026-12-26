-module(eb_asset_stub_confirmation).

%% Only the in-memory object-store contract uses this adapter. No direct
%% receipts are created. Garage cases always use the production store.
-export([confirm/2, head_content/3, winner_proof_ok/3]).
-export([
    fetch_asset/3,
    confirm_asset/3,
    fetch_message/3,
    fetch_conversation/3,
    fetch_identity/3,
    list_active_holds/2
]).

confirm(Org, Params) ->
    {ok, stub} = application:get_env(imboy, eb_asset_object_store),
    enterprise_business_facade:confirm_asset(Org, Params#{asset => ?MODULE, store => ?MODULE}).

fetch_asset(Org, Ws, Id) -> eb_asset_store:fetch_asset(Org, Ws, Id).
confirm_asset(Org, Ws, Id) -> eb_asset_store:confirm_asset(Org, Ws, Id).
fetch_message(Org, Ws, Id) -> eb_pg_store:fetch_message(Org, Ws, Id).
fetch_conversation(Org, Ws, Id) -> eb_pg_store:fetch_conversation(Org, Ws, Id).
fetch_identity(Org, Ws, Id) -> eb_pg_store:fetch_identity(Org, Ws, Id).
list_active_holds(Org, Ws) -> eb_pg_store:list_active_holds(Org, Ws).

head_content(Org, Ws, Id) ->
    Key = eb_pg_asset_meta:object_key(Org, Ws, Id),
    case eb_asset_object_stub:get(Key, eb_asset_object_stub:key_prefix(Org, Ws)) of
        {ok, #{size := Size}} -> {ok, #{size => Size}};
        Error -> Error
    end.

%% Compare actual stored bytes to the upload declaration, including
%% same-length overwrites. Refuse missing, out-of-scope and stale objects.
winner_proof_ok(Org, Ws, Key) ->
    Prefix = eb_asset_object_stub:key_prefix(Org, Ws),
    case eb_asset_object_stub:get(Key, Prefix) of
        {ok, #{bytes := Bytes}} ->
            Digest = eb_asset_content:sha256_hex(Bytes),
            Size = byte_size(Bytes),
            Id = elib_cnv:safe_to_integer(lists:last(binary:split(Key, <<"/">>, [global]))),
            case fetch_asset(Org, Ws, Id) of
                {ok, #{object_key := Key, object_hash := Digest, size_bytes := Size}} -> ok;
                _ -> {error, not_confirmed}
            end;
        _ ->
            {error, not_confirmed}
    end.
