-module(imboy_dependency_http).
-moduledoc "Shared HTTP failure classification and remaining dependency deadline.".

-export([run/2, timeout/2, await_body/4, failure/1]).

-define(MAX_PUSH_RESPONSE_BYTES, 1048576).

run(Name, Fun) ->
    imboy_dependency_guard:run(
        Name,
        fun(Deadline) ->
            try
                Fun(Deadline)
            catch
                error:dependency_deadline_expired -> {error, timeout}
            end
        end,
        fun failure/1
    ).

timeout(Deadline, Budget) ->
    case imboy_dependency_guard:remaining_ms(Deadline) of
        0 -> error(dependency_deadline_expired);
        Remaining -> min(Budget, Remaining)
    end.

%% Gun await_body/3 resets its timeout after every nofin chunk. Enabled
%% dependency policies instead use one absolute body deadline and a bounded
%% accumulator, so a slow stream cannot retain its admission indefinitely.
%% Keep the legacy path when dependency protection is explicitly disabled.
await_body(Conn, Stream, infinity, Budget) ->
    gun:await_body(Conn, Stream, Budget);
await_body(Conn, Stream, Deadline, Budget) ->
    BodyDeadline = min(
        Deadline, erlang:monotonic_time(millisecond) + timeout(Deadline, Budget)
    ),
    await_body(Conn, Stream, BodyDeadline, [], 0).

await_body(Conn, Stream, Deadline, Acc, Size) ->
    case imboy_dependency_guard:remaining_ms(Deadline) of
        0 ->
            {error, timeout};
        Remaining ->
            case gun:await(Conn, Stream, Remaining) of
                {data, Fin, Data} when is_binary(Data) ->
                    NextSize = Size + byte_size(Data),
                    case NextSize =< ?MAX_PUSH_RESPONSE_BYTES of
                        false ->
                            {error, response_too_large};
                        true when Fin =:= fin ->
                            {ok, iolist_to_binary(lists:reverse([Data | Acc]))};
                        true when Fin =:= nofin ->
                            await_body(Conn, Stream, Deadline, [Data | Acc], NextSize)
                    end;
                {trailers, _} ->
                    {ok, iolist_to_binary(lists:reverse(Acc))};
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, invalid_push_response}
            end
    end.

failure({ok, Code}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({ok, Code, _}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({ok, Code, _, _}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({ok, {Code, _, _}}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({ok, {{_, Code, _}, _, _}}) ->
    Code >= 500 andalso Code =< 599;
failure({error, Code, _}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({error, {Code, _}}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({error, {http_status, Code}}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({error, {storage_status, Code}}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({error, {fcm_token_error, Code}}) when is_integer(Code) -> Code >= 500 andalso Code =< 599;
failure({error, stream_total_timeout}) ->
    true;
failure({error, stream_timeout}) ->
    true;
failure({error, response_too_large}) ->
    true;
failure({error, {down, normal}}) ->
    true;
failure({error, {failed_connect, _}}) ->
    true;
failure({error, {tls_alert, _}}) ->
    true;
failure({error, {error, {badmatch, Result}}}) ->
    failure(Result);
failure({error, {Wrapper, Reason}}) when
    Wrapper =:= connect;
    Wrapper =:= recv;
    Wrapper =:= send;
    Wrapper =:= tls_connect;
    Wrapper =:= down;
    Wrapper =:= connection_error;
    Wrapper =:= stream_error;
    Wrapper =:= gun_await_up_failed;
    Wrapper =:= gun_open_failed
->
    failure({error, Reason});
failure(Result) ->
    imboy_dependency_guard:transport_failure(Result).
