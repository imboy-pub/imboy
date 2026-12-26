%% Static FULL-01 boundary/usage contract checks split from
%% enterprise_full_api_pg_tests to keep the PG suite within the file-size ratchet.
-module(enterprise_full_api_static_tests).

-export([bnd_spec_align_test/0, bnd_handler_wiring_test/0, usage_shape_test/0]).

-include_lib("eunit/include/eunit.hrl").

%%%===================================================================
%%% ⑤ FULL-01 资源边界接线
%%%===================================================================

%% @doc 机械对齐：边界 spec 覆盖**全部**冻结路由（少一条即红）；kind 与 manifest
%% 的 kind 语义逐条一致。当前合同包括 INT-01..44，逐项验证而非只比数量。
bnd_spec_align_test() ->
    ?_test(begin
        FrozenIds = lists:sort([maps:get(id, R) || R <- enterprise_internal_routes:routes()]),
        ?assertEqual(
            FrozenIds,
            lists:sort(enterprise_internal_boundary:frozen_ids())
        ),
        %% kind 与 manifest grant 语义逐条对照（冻结表内）
        Expected = [
            {<<"INT-01">>, none},
            {<<"INT-02">>, org},
            {<<"INT-03">>, org},
            {<<"INT-04">>, workspace},
            {<<"INT-05">>, workspace},
            {<<"INT-06">>, workspace},
            {<<"INT-07">>, org},
            {<<"INT-08">>, org},
            {<<"INT-09">>, org},
            {<<"INT-10">>, workspace},
            {<<"INT-11">>, org},
            %% FULL-02 新增（A0 接线后进冻结表）
            {<<"INT-15">>, org},
            {<<"INT-16">>, org},
            {<<"INT-17">>, org},
            {<<"INT-18">>, workspace},
            {<<"INT-19">>, workspace},
            {<<"INT-20">>, workspace},
            {<<"INT-21">>, workspace},
            {<<"INT-22">>, org},
            {<<"INT-12">>, none},
            {<<"INT-13">>, none},
            {<<"INT-14">>, none},
            {<<"INT-23">>, none},
            {<<"INT-24">>, list},
            {<<"INT-25">>, workspace},
            {<<"INT-26">>, list},
            {<<"INT-27">>, workspace},
            {<<"INT-28">>, workspace},
            {<<"INT-29">>, workspace},
            {<<"INT-30">>, workspace},
            {<<"INT-31">>, workspace},
            {<<"INT-32">>, none},
            {<<"INT-33">>, org},
            {<<"INT-34">>, org},
            {<<"INT-35">>, org},
            {<<"INT-36">>, org},
            {<<"INT-37">>, org},
            {<<"INT-38">>, workspace},
            {<<"INT-39">>, workspace},
            {<<"INT-40">>, workspace},
            {<<"INT-41">>, workspace},
            {<<"INT-42">>, workspace},
            {<<"INT-43">>, org},
            %% OA 登录票据签发属于 application 自属面；仍验证完整冻结表。
            %% OA ticket issue is application-owned, without org/workspace grant.
            {<<"INT-44">>, none},
            {<<"INT-45">>, list},
            {<<"INT-46">>, list},
            {<<"INT-47">>, list},
            {<<"INT-48">>, list},
            {<<"INT-49">>, list},
            %% V3-23 INT-50 企业频道消息代发（channel 所属 W 边界）
            {<<"INT-50">>, workspace},
            %% R04 之后新增路由（范围跟随冻结表，差集恒空）。
            {<<"INT-51">>, none},
            {<<"GI-31">>, none},
            {<<"INT-52">>, none},
            {<<"INT-53">>, none},
            {<<"INT-54">>, none},
            {<<"INT-55">>, none},
            {<<"INT-56">>, none},
            {<<"INT-57">>, none},
            {<<"INT-64">>, none},
            {<<"INT-65">>, workspace},
            {<<"INT-66">>, none},
            {<<"INT-67">>, none}
        ],
        lists:foreach(
            fun({Id, Kind}) ->
                {ok, Spec} = enterprise_internal_boundary:spec(Id),
                ?assertEqual({Id, Kind}, {Id, maps:get(kind, Spec)})
            end,
            Expected
        ),
        %% FULL-02 新增 id 已由 A0 在集成时登记进冻结表 + Router + manifest +
        %% 契约，因此边界 ids 与冻结表必须**完全相等**，不存在「待接线」差集；
        %% 若将来仍有未接线新增，此断言会立即变红（差集恒为空）。
        ?assertEqual([], lists:sort(enterprise_internal_boundary:ids()) -- FrozenIds),
        ?assertEqual(
            lists:sort([Id || {Id, _} <- Expected]),
            lists:sort(enterprise_internal_boundary:ids())
        )
    end).

%% @doc **接线点机械断言**：handler 模块的 beam 抽象码里必须真实存在对
%% enterprise_internal_boundary 的调用（不是文档承诺，而是编译产物事实）。
bnd_handler_wiring_test() ->
    ?_test(begin
        Handlers = [
            {enterprise_identity_handler, enforce},
            {enterprise_group_handler, enforce},
            {enterprise_asset_handler, enforce},
            {enterprise_message_handler, enforce},
            {enterprise_directory_handler, enforce}
        ],
        lists:foreach(
            fun({Mod, Fun}) ->
                Calls = boundary_calls(Mod),
                case lists:member(Fun, Calls) of
                    true -> ok;
                    false -> erlang:error({handler_not_wired, Mod, Fun, Calls})
                end
            end,
            Handlers
        )
    end).

boundary_calls(Mod) ->
    Remote = collect_remote(Mod),
    lists:usort([F || {enterprise_internal_boundary, F} <- Remote]).

collect_remote(Mod) ->
    Beam = code:which(Mod),
    ?assert(is_binary(Beam) orelse is_list(Beam)),
    case beam_lib:chunks(Beam, [abstract_code]) of
        {ok, {_, [{abstract_code, {raw_abstract_v1, Forms}}]}} ->
            lists:usort(collect_calls(Forms, []));
        {ok, {_, [{abstract_code, no_abstract_code}]}} ->
            erlang:error({no_debug_info, Mod})
    end.

collect_calls(Term, Acc) when is_tuple(Term) ->
    Acc1 =
        case Term of
            {call, _, {remote, _, {atom, _, M}, {atom, _, F}}, _Args} -> [{M, F} | Acc];
            _ -> Acc
        end,
    lists:foldl(fun collect_calls/2, Acc1, tuple_to_list(Term));
collect_calls(List, Acc) when is_list(List) ->
    lists:foldl(fun collect_calls/2, Acc, List);
collect_calls(_Other, Acc) ->
    Acc.

usage_shape_test() ->
    ?_test(begin
        %% metric 枚举是固定集合（与 DB CHECK 同源）
        ?assertEqual(
            [
                <<"identity.bound">>,
                <<"identity.revoked">>,
                <<"directory.page">>,
                <<"file.confirmed">>,
                <<"message.accepted">>,
                <<"message.failed">>,
                <<"seat.read">>
            ],
            enterprise_application_usage_repo:metrics()
        ),
        %% 固定枚举里没有任何「正文/内容」类自由文本键
        lists:foreach(
            fun(M) ->
                ?assertEqual(
                    nomatch,
                    binary:match(M, [<<"content">>, <<"body">>, <<"text">>, <<"pii">>])
                )
            end,
            enterprise_application_usage_repo:metrics()
        )
    end).
