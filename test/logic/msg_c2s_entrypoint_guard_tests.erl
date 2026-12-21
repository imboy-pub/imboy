-module(msg_c2s_entrypoint_guard_tests).
-include_lib("eunit/include/eunit.hrl").
-include("eunit_setup.hrl").

%%%===================================================================
%%% @doc C2S 外部副作用助手「无公共入口」守护（issue #224 / MSG-C2S）
%%%
%%% main（44c5df68e）源码级清单：客户端可达的 C2S 面只有只读 sync、
%%% bot_* 废弃固定应答与 c2s_client_ack；带外部副作用的 c2s_to_external/5
%%% （stage → ACK → enqueue → 外部回调 → 异步重试）全仓零生产调用点，
%%% 唯一 enqueue(<<"c2s">>) 位点在其内部（src/logic/msg_c2s_logic.erl:132）。
%%% 因此 message-reliability-contracts.yml MSG-C2S 的 identity/幂等键、
%%% outbox 与 exactly-once/补偿语义在当前 main 没有可验证对象。
%%%
%%% 本模块守护该清单：一旦 src/ 出现 c2s_to_external( 调用点，或
%%% msg_c2s_logic 之外出现 enqueue(<<"c2s">> 位点，立即红灯，强制先按
%%% MSG-C2S 契约补齐幂等/outbox/恢复语义，再接线公共入口。
%%%===================================================================

-define(HELPER_MODULE, "msg_c2s_logic.erl").
-define(HELPER_CALL_NEEDLE, <<"c2s_to_external(">>).
-define(C2S_ENQUEUE_NEEDLE, <<"enqueue(<<\"c2s\">>">>).

%% ===================================================================
%% src/ 生产源码扫描守卫
%% ===================================================================

c2s_to_external_has_no_production_call_sites_test_() ->
    ?TEST_SIMPLE(fun() ->
        Root = repo_root(),
        Files = src_files(Root),
        %% 扫描面 sanity：src/ 源码模块数量级守恒，防止路径失配后空扫假绿。
        ?assert(length(Files) > 1000),
        %% 守卫只对生产源码负责：msg_c2s_logic.erl 是定义体（其内部自调用
        %% 不构成公共入口），test/ 下的直接调用按契约为 mocked_eunit 证据。
        Offenders = scan_offenders(Files, ?HELPER_CALL_NEEDLE, ?HELPER_MODULE),
        assert_no_offenders(Offenders, c2s_to_external_call_site_found)
    end).

c2s_enqueue_confined_to_helper_test_() ->
    ?TEST_SIMPLE(fun() ->
        Root = repo_root(),
        Files = src_files(Root),
        Offenders = scan_offenders(Files, ?C2S_ENQUEUE_NEEDLE, ?HELPER_MODULE),
        assert_no_offenders(Offenders, c2s_enqueue_site_outside_helper)
    end).

%% 定义体仍在位（若助手被删除，排除名单与扫描基线需同步复审）。
c2s_to_external_definition_present_test_() ->
    ?TEST_SIMPLE(fun() ->
        Root = repo_root(),
        Path = filename:join([Root, "src", "logic", ?HELPER_MODULE]),
        {ok, Bin} = file:read_file(Path),
        ?assertNotEqual(nomatch, binary:match(Bin, ?HELPER_CALL_NEEDLE))
    end).

%% ===================================================================
%% 扫描器自证：对临时目录中的合成调用点必须命中（防扫描逻辑假绿）
%% ===================================================================

guard_scanner_detects_synthetic_call_site_test_() ->
    ?TEST_SIMPLE(fun() ->
        Tmp = mktempd(),
        try
            ok = file:write_file(
                filename:join(Tmp, "fake_caller.erl"),
                <<
                    "%% comment only: c2s_to_external without paren is not a call\n"
                    "handle() -> msg_c2s_logic:c2s_to_external(id, 1, to, #{}, fun ok/0).\n"
                >>
            ),
            ok = file:write_file(
                filename:join(Tmp, "clean_module.erl"),
                <<
                    "%% a bare c2s_to_external mention in a comment is not a call site.\n"
                    "clean() -> ok.\n"
                >>
            ),
            Files = [filename:join(Tmp, F) || F <- ["fake_caller.erl", "clean_module.erl"]],
            Offenders = scan_offenders(Files, ?HELPER_CALL_NEEDLE, ?HELPER_MODULE),
            ?assertEqual([filename:join(Tmp, "fake_caller.erl")], Offenders)
        after
            ok = file:del_dir_r(Tmp)
        end
    end).

%% ===================================================================
%% helpers
%% ===================================================================

repo_root() ->
    case code:which(msg_c2s_logic) of
        preloaded -> erlang:error(c2s_logic_beam_not_on_code_path);
        Path -> filename:dirname(filename:dirname(Path))
    end.

src_files(Root) ->
    SrcDir = filename:join(Root, "src"),
    Files = filelib:fold_files(
        SrcDir,
        "\\.erl$",
        true,
        fun(File, Acc) -> [File | Acc] end,
        []
    ),
    lists:sort(Files).

scan_offenders(Files, Needle, ExcludeBase) ->
    [
        File
     || File <- Files,
        filename:basename(File) =/= ExcludeBase,
        file_contains(File, Needle)
    ].

file_contains(Path, Needle) ->
    {ok, Bin} = file:read_file(Path),
    binary:match(Bin, Needle) =/= nomatch.

assert_no_offenders([], _Reason) ->
    ok;
assert_no_offenders(Offenders, Reason) ->
    erlang:error(
        {Reason, Offenders, see_msg_c2s_idempotency_requirements_in_reliability_contracts}
    ).

mktempd() ->
    Suffix = binary_to_list(binary:encode_hex(crypto:strong_rand_bytes(12), lowercase)),
    Dir = filename:join(imboy_eunit_tmp:root(), "c2s_guard_" ++ Suffix),
    ok = file:make_dir(Dir),
    ok = file:change_mode(Dir, 8#700),
    Dir.
