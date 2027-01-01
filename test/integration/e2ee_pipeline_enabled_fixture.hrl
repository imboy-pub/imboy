%% Existing integration foreach has already booted the application and owns
%% WAL devices. Do not boot again or modify any runtime/DB policy settings.
-include("../logic/msg_e2ee_enabled_fixture.hrl").

%% EUnit owns the setup/teardown, including when the test body times out.
%% No pre-existing mock may be replaced; an incomplete setup cleans its own mocks.
enabled_e2ee_pipeline_test(TestFun) ->
    {setup,
        fun() ->
            Mocks = e2ee_enabled_frame_mecks(optional),
            Modules = [Module || {Module, _} <- Mocks],
            ?assertEqual([], Modules -- (Modules -- meck:mocked())),
            try
                lists:foreach(
                    fun({Module, Expectations}) ->
                        {ok, Module} = meck_helper:setup_mock(Module, Expectations)
                    end,
                    Mocks
                ),
                Modules
            catch
                Class:Reason:Stack ->
                    cleanup_e2ee_pipeline_mocks(Modules),
                    erlang:raise(Class, Reason, Stack)
            end
        end,
        fun cleanup_e2ee_pipeline_mocks/1,
        fun(_) -> ?_test(TestFun()) end}.

cleanup_e2ee_pipeline_mocks(Modules) ->
    lists:foreach(fun meck_helper:cleanup_mock/1, lists:reverse(Modules)),
    ?assertEqual([], Modules -- (Modules -- meck:mocked())).
