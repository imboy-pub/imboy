-module(msg_journal_release_lifecycle_tests).
-include_lib("eunit/include/eunit.hrl").

validate_accepts_config_without_engine_key_test() ->
    application:unset_env(imboy_journal, storage_engine),
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "/private/tmp/imboy_journal_test_validate"),
    ?assertEqual(ok, imboy_journal_boot:validate_journal_runtime_config()),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_relative_data_dir_test() ->
    ok = application:set_env(imboy_journal, mode, single),
    ok = application:set_env(imboy_journal, data_dir, "data/relative_journal"),
    ?assertError(
        {invalid_config, journal_data_dir_must_be_absolute, _},
        imboy_journal_boot:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode),
    application:unset_env(imboy_journal, data_dir).

validate_rejects_unknown_mode_test() ->
    ok = application:set_env(imboy_journal, mode, neither),
    ?assertError(
        {invalid_config, journal_mode, neither},
        imboy_journal_boot:validate_journal_runtime_config()
    ),
    application:unset_env(imboy_journal, mode).

projector_specs_always_include_journal_test() ->
    ?assertMatch([#{id := msg_journal_projector}], imboy_sup:journal_projector_specs()).
