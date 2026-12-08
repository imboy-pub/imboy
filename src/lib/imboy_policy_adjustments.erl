-module(imboy_policy_adjustments).
-moduledoc "产品能力策略调整计算 / capability policy adjustment derivation.".

-export([capability_adjustments/2]).

-spec capability_adjustments(map(), map()) -> map().
capability_adjustments(SavedCapabilities, EffectiveCapabilities) ->
    lists:foldl(
        fun(Key, Acc) ->
            case capability_adjustment(Key, SavedCapabilities, EffectiveCapabilities) of
                {ok, Adjustment} ->
                    Acc#{Key => Adjustment};
                error ->
                    Acc
            end
        end,
        #{},
        [<<"message_search">>, <<"message_export">>, <<"audit_mode">>]
    ).

-spec capability_adjustment(binary(), map(), map()) -> {ok, map()} | error.
capability_adjustment(Key, SavedCapabilities, EffectiveCapabilities) ->
    case maps:find(Key, SavedCapabilities) of
        {ok, SavedValue} ->
            EffectiveValue = maps:get(Key, EffectiveCapabilities, SavedValue),
            case SavedValue =:= EffectiveValue of
                true ->
                    error;
                false ->
                    {ok, #{
                        saved => SavedValue,
                        effective => EffectiveValue,
                        reason => constraint,
                        caused_by => capability_adjustment_caused_by(Key, EffectiveCapabilities)
                    }}
            end;
        error ->
            error
    end.

-spec capability_adjustment_caused_by(binary(), map()) -> map().
capability_adjustment_caused_by(Key, EffectiveCapabilities) when
    Key =:= <<"message_search">>; Key =:= <<"audit_mode">>
->
    constraint_cause_map(
        [{<<"storage_mode">>, <<"secure_e2ee">>}, {<<"e2ee_mode">>, <<"required">>}],
        EffectiveCapabilities
    );
capability_adjustment_caused_by(<<"message_export">>, EffectiveCapabilities) ->
    constraint_cause_map([{<<"storage_mode">>, <<"secure_e2ee">>}], EffectiveCapabilities);
capability_adjustment_caused_by(_, _EffectiveCapabilities) ->
    #{}.

-spec constraint_cause_map([{binary(), term()}], map()) -> map().
constraint_cause_map(Candidates, EffectiveCapabilities) ->
    maps:from_list([
        {Key, ExpectedValue}
     || {Key, ExpectedValue} <- Candidates,
        maps:get(Key, EffectiveCapabilities, undefined) =:= ExpectedValue
    ]).
