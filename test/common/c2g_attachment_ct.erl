-module(c2g_attachment_ct).
-moduledoc "Real owned Garage fixture for a group attachment message reference.".
-export([confirmed/4, with_confirmed/5]).

%% Run only in the caller's prevalidated owned PG/Garage QA stack. The
%% caller supplies a real active group and message ID, then sends the
%% returned descriptor using the authenticated, capability-ready socket.
confirmed(From, Group, MsgId, Kind) ->
    with_confirmed(From, Group, MsgId, Kind, fun(Body, Sha) -> {Body, Sha} end).

with_confirmed(From, Group, MsgId, Kind, Check) ->
    #{endpoint := Endpoint, bucket := Bucket} = application:get_env(imboy, garage, #{}),
    <<"http://127.0.0.1:", Port/binary>> = Endpoint,
    true = binary_to_integer(Port) > 0,
    Endpoint = list_to_binary(os:getenv("W202_GARAGE_ENDPOINT")),
    Bucket = list_to_binary(os:getenv("W202_GARAGE_BUCKET")),
    Registry = attachment_storage:registry(),
    Before = application:get_env(imboy, attachment_storage_registry),
    Ns = <<"ct-group-attachment">>,
    Root = #{driver => <<"garage">>, namespace => Ns, endpoint => Endpoint, container => Bucket},
    try
        ok = application:set_env(imboy, attachment_storage_registry, Registry#{
            roots => (maps:get(roots, Registry, #{}))#{Ns => Root},
            upload_namespaces => (maps:get(upload_namespaces, Registry, #{}))#{<<"group">> => Ns}
        }),
        {Body, Sha} = upload_asset(From, Group, MsgId, Kind, Endpoint),
        Check(Body, Sha)
    after
        case Before of
            undefined -> application:unset_env(imboy, attachment_storage_registry);
            {ok, Prev} -> application:set_env(imboy, attachment_storage_registry, Prev)
        end
    end.

fixture(file, _) ->
    {<<"sample.bin">>, <<"application/octet-stream">>, #{<<"purpose">> => <<"attachment">>},
        binary:copy(<<"synthetic group attachment">>, 1024)};
fixture(file_message, MsgId) ->
    {<<"sample.bin">>, <<"application/octet-stream">>,
        #{<<"purpose">> => <<"message">>, <<"anchor_msg_id">> => MsgId},
        binary:copy(<<"synthetic group attachment">>, 1024)};
fixture(image, MsgId) ->
    {<<"pixel.png">>, <<"image/png">>,
        #{<<"purpose">> => <<"message">>, <<"anchor_msg_id">> => MsgId},
        base64:decode(
            <<"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=">>
        )}.

upload_asset(From, Group, MsgId, Kind, Endpoint) ->
    {Name, Mime, Options, Body} = fixture(Kind, MsgId),
    Size = byte_size(Body),
    Sha = binary:encode_hex(crypto:hash(sha256, Body), lowercase),
    {ok, #{object_key := Key}} = attach_direct_logic:register(
        From, <<"group">>, integer_to_binary(Group), undefined, Name, Options
    ),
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
    Descriptor = #{<<"uri">> => Key, <<"size">> => Size, <<"name">> => Name, <<"text">> => Name},
    case Kind of
        FileKind when FileKind =:= file; FileKind =:= file_message ->
            {Descriptor#{<<"file_hash256">> => Sha, <<"mime_type">> => Mime}, Sha};
        image ->
            {Descriptor#{<<"width">> => 1, <<"height">> => 1, <<"file_hash256">> => Sha}, Sha}
    end.
