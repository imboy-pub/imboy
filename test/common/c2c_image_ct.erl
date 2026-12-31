-module(c2c_image_ct).
-export([confirmed/2, confirmed_file/2]).

confirmed(From, To) ->
    {Key, Size, _} = upload(From, To, image),
    {Key, Size}.

confirmed_file(From, To) ->
    upload(From, To, file).

upload(From, To, Kind) ->
    #{endpoint := Endpoint, bucket := Bucket} = application:get_env(imboy, garage, #{}),
    <<"http://127.0.0.1:", Port/binary>> = Endpoint,
    true = binary_to_integer(Port) > 0,
    Endpoint = list_to_binary(os:getenv("W202_GARAGE_ENDPOINT")),
    Bucket = list_to_binary(os:getenv("W202_GARAGE_BUCKET")),
    Registry = attachment_storage:registry(),
    Before = application:get_env(imboy, attachment_storage_registry),
    Ns = <<"ct-image">>,
    Root = #{driver => <<"garage">>, namespace => Ns, endpoint => Endpoint, container => Bucket},
    try
        ok = application:set_env(imboy, attachment_storage_registry, Registry#{
            roots => (maps:get(roots, Registry, #{}))#{Ns => Root},
            upload_namespaces => (maps:get(upload_namespaces, Registry, #{}))#{<<"c2c">> => Ns}
        }),
        {ok, Conv} = conv_key_vo:c2c(From, To),
        upload_asset(From, To, conv_key_vo:value(Conv), Endpoint, Kind)
    after
        case Before of
            undefined -> application:unset_env(imboy, attachment_storage_registry);
            {ok, Prev} -> application:set_env(imboy, attachment_storage_registry, Prev)
        end
    end.

fixture(file) ->
    {<<"sample.txt">>, <<"application/octet-stream">>, <<"attachment">>, <<"ct plain file">>};
fixture(image) ->
    Body = base64:decode(
        <<"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=">>
    ),
    {<<"pixel.png">>, <<"image/png">>, <<"message">>, Body}.

upload_asset(From, To, Scope, Endpoint, Kind) ->
    {Name, Mime, Purpose, Body} = fixture(Kind),
    Size = byte_size(Body),
    Sha = binary:encode_hex(crypto:hash(sha256, Body), lowercase),
    {ok, #{object_key := Key}} = attach_direct_logic:register(
        From, <<"c2c">>, Scope, undefined, Name, #{<<"purpose">> => Purpose}
    ),
    false = attachment_ds:confirmed_chat_attachment(Key, From, To, Size, image),
    ok = attach_direct_logic:declare(Key, Sha, Size, Mime),
    {ok, #{grant := Grant, attempt_id := Attempt}} = attach_direct_logic:grant(Key, Sha),
    #{url := Url, required_headers := Headers} = Grant,
    {0, _} = binary:match(Url, <<Endpoint/binary, "/">>),
    Checksum = proplists:get_value(<<"x-amz-checksum-sha256">>, Headers),
    Request = {
        binary_to_list(Url),
        [{"x-amz-checksum-sha256", binary_to_list(Checksum)}],
        binary_to_list(Mime),
        Body
    },
    {ok, {{_, 200, _}, _, _}} = httpc:request(
        put, Request, [{autoredirect, false}, {timeout, 5000}], []
    ),
    {ok, #{state := <<"CONFIRMED">>}} = attach_direct_logic:finalize(Key, Attempt),
    {ok, #{confirmed := true}} = attach_direct_logic:confirm(Key, From),
    IsImage = Kind =:= image,
    IsImage = attachment_ds:confirmed_chat_attachment(Key, From, To, Size, image),
    {ok, Att} = attachment_ds:find_by_path(Key),
    true = attach_logic:authorize(To, Att),
    {Key, Size, Sha}.
