-module(enterprise_internal_request).
-moduledoc "HMAC authenticated OA integration with live business attribution checks.".
-export([read_body/2, params/1, message_input/1, signed_message_fingerprint/1]).

read_body(#{enterprise_internal_body := Body} = Req, _Options) ->
    {ok, Body, Req};
read_body(Req, Options) ->
    cowboy_req:read_body(Req, Options).

params(#{enterprise_internal_body := <<>>}) ->
    #{};
params(#{enterprise_internal_body := Body}) ->
    try jsone:decode(Body) of
        Map when is_map(Map) -> Map;
        _ -> #{}
    catch
        _:_ -> #{}
    end;
params(Req) ->
    elib_param:post(Req).

%% Keep the same accepted and explicitly forbidden message fields without
%% allocating atoms from caller-provided keys.
-spec message_input(map()) -> map().
message_input(Params) when is_map(Params) ->
    Fields = [
        sender_mode,
        sender_user_id,
        recipient_user_id,
        msg_type,
        content,
        object_key,
        width,
        height,
        title,
        description,
        thumb,
        url,
        action_type,
        action_params,
        as_user_id,
        actor_user_id,
        display_name,
        sender_display_name,
        sender_name,
        system_display_name,
        system_name
    ],
    maps:from_list([
        {Field, Value}
     || Field <- Fields,
        {ok, Value} <- [maps:find(atom_to_binary(Field), Params)]
    ]).

%% Stable across signature/nonce retries; only meaningful when returned
%% from the reader after HMAC verification. Keep exact wire bytes covered.
-spec signed_message_fingerprint(map()) -> {ok, binary()} | {error, invalid_request}.
signed_message_fingerprint(#{
    method := Method, path := Path, query := Query, body := Body, headers := Headers
}) when
    is_binary(Method), is_binary(Path), is_binary(Query), is_binary(Body), is_map(Headers)
->
    Organization = maps:get(<<"x-imboy-organization">>, Headers, undefined),
    ContentType = maps:get(<<"content-type">>, Headers, <<>>),
    Idempotency = maps:get(<<"idempotency-key">>, Headers, <<>>),
    case
        (is_binary(Organization) orelse Organization =:= undefined) andalso
            is_binary(ContentType) andalso is_binary(Idempotency)
    of
        true ->
            Wire =
                {enterprise_signed_message, Method, Path, Query, crypto:hash(sha256, Body),
                    Organization, ContentType, Idempotency},
            {ok, crypto:hash(sha256, term_to_binary(Wire, [deterministic, {minor_version, 2}]))};
        false ->
            {error, invalid_request}
    end;
signed_message_fingerprint(_) ->
    {error, invalid_request}.
