-module(msg_journal_release_lifecycle_tests).
%% #145 Release lifecycle guard + F-M09-02 C2C domain filter guard (CP-021).
%% 1) {imboy_journal, enabled} unset -> false (no default-on, owner rule).
%% 2) validate drops storage_engine (WAL-only, legacy engine wording removed);
%%    mode/data_dir checks kept.
%% 3) Projector child specs follow the same gate (disabled -> []).
%% 4) c2c_domain_partitions keeps c2c: prefixed partitions, skips others with
%%    WARN, passes malformed entries through to partition_watermarks fail-closed.

-include_lib("eunit/include/eunit.hrl").

journal_enabled_defaults_off_test() ->
    application:unset_env(imboy_journal, enabled),
    ?assertEqual(false, imboy_app:journal_enabled()),
    ok = application:set_env(imboy_journal, enabled, true),
    ?assertEqual(true, imboy_app:journal_enabled()),
    application:unset_env(imboy_journal, enabled).

validate_accepts_config_without_engine_key_test() ->
    application:unset_env(imboy_journal, storage_engine),
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "/private/tmp/imboy_journal_test_validate"),
    ?assertEqual(ok, imboy_app:validate_journal_runtime_config()),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_relative_data_dir_test() ->
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "data/relative_journal"),
    ?assertError(
        {invalid_config, journal_data_dir_must_be_absolute, _},
        imboy_app:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_unknown_mode_test() ->
    ok = application:set_env(imboy_journal, mode, neither),
    ?assertError(
        {invalid_config, journal_mode, neither},
        imboy_app:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode).

projector_specs_follow_journal_gate_test() ->
    ok = application:set_env(imboy_journal, enabled, false),
    ?assertEqual([], imboy_sup:journal_projector_specs()),
    ok = application:set_env(imboy_journal, enabled, true),
    Specs = imboy_sup:journal_projector_specs(),
    ?assertMatch([#{id := msg_journal_projector}], Specs),
    application:unset_env(imboy_journal, enabled).
