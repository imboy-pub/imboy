-module(imboy_policy_plugin_constraints).
-moduledoc "产品插件依赖及能力约束 / plugin dependency and capability constraints.".

%% Native fixed-point disablement and public adjustment explanations share one
%% rule evaluator. The policy core retains public API and all encryption/lease
%% admission decisions; this module only evaluates existing plugin manifests.
-export([resolve_plugin_constraints/2, plugin_constraint_adjustment/3, plugin_enabled_in_public_map/2]).

-spec effective_plugins(map()) -> map().
effective_plugins(Features) ->
    maps:map(
        fun(_Name, Manifest) ->
            Enabled = lists:any(
                fun(FeatureKey) ->
                    maps:get(FeatureKey, Features, false)
                end,
                maps:get(feature_keys, Manifest, [])
            ),
            Manifest#{enabled => Enabled}
        end,
        imboy_plugin_registry:manifests()
    ).

-spec resolve_plugin_constraints(map(), map()) -> {map(), map()}.
resolve_plugin_constraints(Features, Capabilities) ->
    Plugins = effective_plugins(Features),
    DisabledFeatureKeys = plugin_constrained_feature_keys(Plugins, Capabilities),
    ForcedFeatures = disable_feature_keys(Features, DisabledFeatureKeys),
    case ForcedFeatures =:= Features of
        true ->
            {Features, Plugins};
        false ->
            resolve_plugin_constraints(ForcedFeatures, Capabilities)
    end.

-spec plugin_constrained_feature_keys(map(), map()) -> [atom()].
plugin_constrained_feature_keys(Plugins, Capabilities) ->
    lists:usort(
        lists:append([
            maps:get(feature_keys, Manifest, [])
         || {_PluginName, Manifest} <- maps:to_list(Plugins),
            maps:get(enabled, Manifest, false),
            plugin_constraint_violation_native(Manifest, Plugins, Capabilities) =/= none
        ])
    ).

-spec disable_feature_keys(map(), [atom()]) -> map().
disable_feature_keys(Features, FeatureKeys) ->
    lists:foldl(
        fun(FeatureKey, Acc) ->
            maps:put(FeatureKey, false, Acc)
        end,
        Features,
        FeatureKeys
    ).

-spec plugin_constraint_violation_native(map(), map(), map()) ->
    none | {dependency, [term()]} | {capability_constraint, map()}.
plugin_constraint_violation_native(Manifest, Plugins, Capabilities) ->
    case
        unsatisfied_plugin_dependencies_native(
            maps:get(depends_on_plugins, Manifest, []),
            Plugins
        )
    of
        [] ->
            case
                unmet_capability_requirements_native(
                    maps:get(requires_capabilities, Manifest, []),
                    Capabilities
                )
            of
                Requirements when map_size(Requirements) =:= 0 ->
                    none;
                Requirements ->
                    {capability_constraint, Requirements}
            end;
        Dependencies ->
            {dependency, Dependencies}
    end.

-spec unsatisfied_plugin_dependencies_native(term(), map()) -> [term()].
unsatisfied_plugin_dependencies_native(Dependencies, Plugins) ->
    [
        Dependency
     || Dependency <- normalize_dependency_list(Dependencies),
        not plugin_enabled_in_native_map(Dependency, Plugins)
    ].

-spec unmet_capability_requirements_native(term(), map()) -> map().
unmet_capability_requirements_native(Requirements, Capabilities) ->
    maps:from_list([
        {Key, Expected}
     || {Key, Expected} <- normalize_required_capabilities(Requirements),
        not capability_requirement_met(Expected, native_capability_value(Key, Capabilities))
    ]).

-spec normalize_dependency_list(term()) -> [term()].
normalize_dependency_list(Dependencies) when is_list(Dependencies) ->
    Dependencies;
normalize_dependency_list(_) ->
    [].

-spec normalize_required_capabilities(term()) -> [{term(), term()}].
normalize_required_capabilities(Requirements) when is_map(Requirements) ->
    maps:to_list(Requirements);
normalize_required_capabilities(Requirements) when is_list(Requirements) ->
    lists:foldl(
        fun(Item, Acc) ->
            case Item of
                {Key, Expected} ->
                    [{Key, Expected} | Acc];
                Key ->
                    [{Key, true} | Acc]
            end
        end,
        [],
        Requirements
    );
normalize_required_capabilities(_) ->
    [].

-spec plugin_enabled_in_native_map(term(), map()) -> boolean().
plugin_enabled_in_native_map(PluginRef, Plugins) ->
    case maps:find(normalize_plugin_ref(PluginRef), Plugins) of
        {ok, Manifest} ->
            maps:get(enabled, Manifest, false);
        error ->
            false
    end.

-spec native_capability_value(term(), map()) -> term().
native_capability_value(Key, Capabilities) ->
    maps:get(normalize_capability_ref(Key), Capabilities, undefined).

-spec capability_requirement_met(term(), term()) -> boolean().
capability_requirement_met(Expected, Actual) when is_list(Expected) ->
    case imboy_policy_codec:is_charlist(Expected) of
        true ->
            capability_requirement_met(checked_chars_to_binary(Expected), Actual);
        false ->
            lists:any(fun(Option) -> capability_requirement_met(Option, Actual) end, Expected)
    end;
capability_requirement_met(true, Actual) ->
    capability_truthy(Actual);
capability_requirement_met(false, Actual) ->
    Actual =:= false;
capability_requirement_met(Expected, Actual) ->
    normalize_requirement_value(Expected) =:= normalize_requirement_value(Actual).

-spec capability_truthy(term()) -> boolean().
capability_truthy(undefined) ->
    false;
capability_truthy(null) ->
    false;
capability_truthy(false) ->
    false;
capability_truthy(0) ->
    false;
capability_truthy(<<"false">>) ->
    false;
capability_truthy("false") ->
    false;
capability_truthy(_) ->
    true.

-spec normalize_requirement_value(term()) -> term().
normalize_requirement_value(Value) when is_list(Value) ->
    case imboy_policy_codec:is_charlist(Value) of
        true ->
            checked_chars_to_binary(Value);
        false ->
            [normalize_requirement_value(Item) || Item <- Value]
    end;
normalize_requirement_value(Value) ->
    Value.

%% Callers have already validated this list with is_charlist/1.
checked_chars_to_binary(Value) ->
    unicode:characters_to_binary(checked_chars(Value)).

-spec checked_chars(term()) -> unicode:charlist().
checked_chars([]) ->
    [];
checked_chars([Char | Rest]) when is_integer(Char), Char >= 0, Char =< 16#10FFFF ->
    [Char | checked_chars(Rest)].

-spec normalize_plugin_ref(term()) -> atom() | undefined.
normalize_plugin_ref(Key) when is_atom(Key) ->
    Key;
normalize_plugin_ref(Key) when is_binary(Key) ->
    try
        binary_to_existing_atom(Key, utf8)
    catch
        error:badarg ->
            undefined
    end;
normalize_plugin_ref(Key) when is_list(Key) ->
    case imboy_policy_codec:unicode_binary(Key) of
        {ok, Binary} -> normalize_plugin_ref(Binary);
        invalid_encoding -> undefined
    end;
normalize_plugin_ref(_) ->
    undefined.

-spec normalize_capability_ref(term()) -> atom() | undefined.
normalize_capability_ref(Key) when is_atom(Key) ->
    Key;
normalize_capability_ref(Key) when is_binary(Key) ->
    try
        binary_to_existing_atom(Key, utf8)
    catch
        error:badarg ->
            undefined
    end;
normalize_capability_ref(Key) when is_list(Key) ->
    case imboy_policy_codec:unicode_binary(Key) of
        {ok, Binary} -> normalize_capability_ref(Binary);
        invalid_encoding -> undefined
    end;
normalize_capability_ref(_) ->
    undefined.

-spec plugin_constraint_adjustment(term(), map(), map()) -> {ok, map()} | error.
plugin_constraint_adjustment(PluginRef, EffectivePlugins, EffectiveCapabilities) ->
    case plugin_manifest_by_public_ref(PluginRef) of
        undefined ->
            error;
        Manifest ->
            case
                unsatisfied_plugin_dependencies_public(
                    maps:get(depends_on_plugins, Manifest, []),
                    EffectivePlugins
                )
            of
                [] ->
                    case
                        unmet_capability_requirements_public(
                            maps:get(requires_capabilities, Manifest, []),
                            EffectiveCapabilities
                        )
                    of
                        Requirements when map_size(Requirements) =:= 0 ->
                            error;
                        Requirements ->
                            {ok, #{
                                reason => capability_constraint,
                                requires_capabilities => Requirements
                            }}
                    end;
                Dependencies ->
                    {ok, #{
                        reason => dependency,
                        depends_on_plugins => Dependencies
                    }}
            end
    end.

-spec unsatisfied_plugin_dependencies_public(term(), map()) -> [term()].
unsatisfied_plugin_dependencies_public(Dependencies, EffectivePlugins) ->
    [
        Dependency
     || Dependency <- normalize_dependency_list(Dependencies),
        not plugin_enabled_in_public_map(Dependency, EffectivePlugins)
    ].

-spec unmet_capability_requirements_public(term(), map()) -> map().
unmet_capability_requirements_public(Requirements, EffectiveCapabilities) ->
    maps:from_list([
        {Key, Expected}
     || {Key, Expected} <- normalize_required_capabilities(Requirements),
        not capability_requirement_met(
            Expected, maps:get(imboy_policy_codec:public_key(Key), EffectiveCapabilities, undefined)
        )
    ]).

-spec plugin_enabled_in_public_map(term(), map()) -> boolean().
plugin_enabled_in_public_map(PluginRef, EffectivePlugins) ->
    case maps:find(imboy_policy_codec:public_key(PluginRef), EffectivePlugins) of
        {ok, PluginState} when is_map(PluginState) ->
            imboy_policy_normalize:to_boolean(
                maps:get(<<"enabled">>, PluginState, maps:get(enabled, PluginState, false)),
                false
            );
        _ ->
            false
    end.

-spec plugin_manifest_by_public_ref(term()) -> map() | undefined.
plugin_manifest_by_public_ref(PluginRef) ->
    case normalize_plugin_ref(PluginRef) of
        undefined ->
            undefined;
        PluginName ->
            imboy_plugin_registry:manifest(PluginName)
    end.
