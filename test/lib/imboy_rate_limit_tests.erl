-module(imboy_rate_limit_tests).
-moduledoc "WS 标签元组 scope 门面拆包回归（A2 车道运行期实证）".
%% 786e2e674 起 websocket_handler:ws_throttle_scope/1 以 {Atom, Tag} 元组
%% 描述 WS 消息/信令/收据 scope，而 throttle 库按 scope 项本身查表：
%% 不拆包恒 rate_not_set → 所有 WS 业务文本帧（含 webrtc_* 信令）被
%% 误判 unavailable 并回 503 service_unavailable。
%% imboy_rate_limit:check/2 必须把 {Atom, Tag} 拆到已配置的 atom scope。

-include_lib("eunit/include/eunit.hrl").

tagged_tuple_scope_unwraps_to_configured_atom_test_() ->
    {setup,
        fun() ->
            {ok, _} = application:ensure_all_started(throttle),
            ok = throttle:setup(a2n_tag_probe_scope, 100000, per_minute)
        end,
        fun(_) -> ok end, [
            ?_test(begin
                {ok, _, _} = imboy_rate_limit:check({a2n_tag_probe_scope, <<>>}, tag_probe_key)
            end),
            ?_test(begin
                {ok, _, _} = imboy_rate_limit:check(a2n_tag_probe_scope, tag_probe_key)
            end)
        ]}.

tagged_tuple_scope_unconfigured_stays_unavailable_test_() ->
    {setup,
        fun() ->
            {ok, _} = application:ensure_all_started(throttle)
        end,
        fun(_) -> ok end, [
            ?_test(begin
                {error, unavailable} =
                    imboy_rate_limit:check({a2n_tag_probe_never_configured, <<>>}, k)
            end),
            ?_test(begin
                {error, unavailable} =
                    imboy_rate_limit:check(a2n_tag_probe_never_configured, k)
            end)
        ]}.
