-module(imboy_degradation).
-moduledoc "Explicit fallback for optional public discovery; never used for durable writes or authentication.".

-export([validate_config/0, run/4]).
-export_type([result/0]).

-type result() :: {ok, map()} | {degraded, map(), map()} | {error, binary()}.

validate_config() ->
    _ = disabled_features(),
    ok.

-spec run(
    group_discovery | channel_discovery, map(), fun(() -> {ok, map()} | {error, term()}), binary()
) ->
    result().
run(Feature, Empty, Fun, ErrorMessage) ->
    case lists:member(Feature, disabled_features()) of
        true ->
            fallback(Feature, Empty, <<"feature_disabled">>);
        false ->
            case Fun() of
                {ok, _} = Result ->
                    Result;
                {error, Reason} ->
                    case unavailable(Reason) of
                        true -> fallback(Feature, Empty, <<"dependency_unavailable">>);
                        false -> {error, ErrorMessage}
                    end
            end
    end.

disabled_features() ->
    case application:get_env(imboy, degraded_features, []) of
        Features when is_list(Features) ->
            case Features -- [group_discovery, channel_discovery] of
                [] -> Features;
                _ -> error({invalid_config, degraded_features})
            end;
        _ ->
            error({invalid_config, degraded_features})
    end.

unavailable({Reason, pgsql}) when
    Reason =:= circuit_open;
    Reason =:= dependency_unavailable;
    Reason =:= dependency_timeout;
    Reason =:= dependency_overloaded
->
    true;
unavailable(no_connection) ->
    true;
unavailable(Reason) ->
    imboy_dependency_guard:postgres_failure({error, Reason}).

fallback(Feature, Empty, Reason) ->
    Meta = #{
        <<"degraded">> => true,
        <<"feature">> => atom_to_binary(Feature),
        <<"reason">> => Reason,
        <<"source">> => <<"empty_fallback">>,
        <<"retry_after_ms">> => 30000
    },
    _ =
        try
            telemetry:execute(
                [imboy, degradation],
                #{count => 1},
                #{feature => Feature, reason => Reason}
            )
        catch
            _:_ -> ok
        end,
    {degraded, Empty, Meta}.
