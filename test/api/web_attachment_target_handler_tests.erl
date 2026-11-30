-module(web_attachment_target_handler_tests).
-include_lib("eunit/include/eunit.hrl").

native_web_acl_boundary_test() ->
    Modules = [cowboy_req, auth_ds, attach_logic, config_ds, elib_response],
    lists:foreach(fun(M) -> meck:new(M, [passthrough, no_link]) end, Modules),
    Saved = application:get_env(imboy, garage),
    try
        application:set_env(imboy, garage, #{public_endpoint => <<"https://s3.test">>}),
        meck:expect(cowboy_req, method, fun(_) -> <<"GET">> end),
        meck:expect(cowboy_req, parse_qs, fun(_) -> [{<<"object_key">>, <<"u1/x">>}] end),
        meck:expect(auth_ds, current_uid, fun(_) -> 1 end),
        meck:expect(config_ds, env, fun
            (base_url, _) -> <<"https://api.test">>;
            (edge_base_url, _) -> <<"https://edge.test/edge">>;
            (_, Default) -> Default
        end),
        meck:expect(elib_response, success, fun(R, P, _) -> R#{payload => P} end),
        meck:expect(elib_response, error, fun(R, _, _) -> R#{denied => true} end),
        %% V3 下载直连：两 surface 均为直签 mint 信封 {url, expires_at, method}。
        NativeUrl = <<"https://s3.test/bucket/u1/x?X-Amz-Signature=n">>,
        meck:expect(attach_logic, view_url_with_expiry, fun(1, <<"u1/x">>) ->
            {ok, NativeUrl, erlang:system_time(second) + 120}
        end),
        WebUrl = <<"https://s3.test/bucket/u1/x?X-Amz-Signature=w">>,
        meck:expect(attach_logic, web_view_url_with_expiry, fun(1, <<"u1/x">>) ->
            {ok, WebUrl, erlang:system_time(second) + 120}
        end),
        {ok, Native, _} = attach_handler:init(#{}, #{action => view_url}),
        NativePayload = maps:get(payload, Native),
        ?assertEqual(NativeUrl, maps:get(<<"url">>, NativePayload)),
        ?assertEqual(<<"GET">>, maps:get(<<"method">>, NativePayload)),
        ?assert(is_integer(maps:get(<<"expires_at">>, NativePayload))),
        {ok, Web, _} = attach_handler:init(#{}, #{action => view_url, surface => web_human}),
        ?assertEqual(WebUrl, maps:get(<<"url">>, maps:get(payload, Web))),
        meck:expect(attach_logic, web_view_url_with_expiry, fun(_, _) ->
            {error, forbidden}
        end),
        {ok, Denied, _} = attach_handler:init(#{}, #{action => view_url, surface => web_human}),
        ?assertEqual(true, maps:get(denied, Denied)),
        %% V3（F5）：content-ticket URL 不再换发——resolve_ticket 恒 forbidden
        ?assertEqual(
            {error, forbidden}, web_attachment_targets:resolve_ticket(<<"https://evil.test/x">>)
        )
    after
        case Saved of
            {ok, V} -> application:set_env(imboy, garage, V);
            undefined -> application:unset_env(imboy, garage)
        end,
        lists:foreach(fun meck:unload/1, lists:reverse(Modules))
    end.
