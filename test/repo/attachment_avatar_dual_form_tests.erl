-module(attachment_avatar_dual_form_tests).
-moduledoc "V3（F3）：avatar 身份链双形态读兼容（无数据迁移，fail-closed）".
%%%
%% 存量 user.avatar = edge 别名形态（<avatar_edge_base_url>/_avatar/<alias>）；
%% 新写 = 公开 URL 形态（elib_oss:public_url_for_key，经 ai_agent_ds
%% bind_avatar_url_tx 形态门）。resolve/1 两腿都过同一
%% fn_avatar_alias_bound_visible（published/bound/preview 门），
%% fail-closed 不变：edge 腿未命中 → 公开腿复核；两腿皆未命中 → not_found；
%% edge base 未配置 → 仅公开腿。
%% 新写仅公开形态由 ai_agent_ds:bind_avatar_url_tx 形态门承载
%% （非公开形态 → avatar_url_mismatch），PG 侧由
%% attach_direct_avatar_real_tests / attach_direct_avatar_scan_tests（B13：alias_pg 边缘运行时套件已删除）
%% 套件覆盖（publish→public form→bind/resolve 全链）。
%%%

-include_lib("eunit/include/eunit.hrl").

-define(ALIAS, <<"00000000-0000-4000-8000-0000000000aa">>).
-define(KEY, <<"u9/avatar/x.png">>).
-define(JWT, <<"dual-form-jwt-key-0123456789abcdef">>).

dual_form_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        {"edge-form legacy value resolves (leg 1)", fun edge_form_hit/0},
        {"public-form new value resolves (leg 2 fallback)", fun public_form_hit/0},
        {"both forms rejected -> not_found (fail-closed)", fun both_miss/0},
        {"unconfigured edge base -> public leg only", fun no_edge_base/0}
    ]}.

setup() ->
    %% The shared integration VM's runtime values belong to other suites.
    Modules = [elib_pg, attachment_repo],
    Existing = meck:mocked(),
    [] = [M || M <- Modules, lists:member(M, Existing)],
    Previous = [
        {Key, application:get_env(imboy, Key)}
     || Key <- [jwt_key, avatar_edge_base_url]
    ],
    try
        ok = application:set_env(imboy, jwt_key, ?JWT),
        ok = application:set_env(imboy, avatar_edge_base_url, <<"https://edge.test">>),
        ok = meck:new(Modules, [passthrough, no_link]),
        ok = meck:expect(elib_pg, with_conn, fun(F) -> F(conn) end),
        ok = meck:expect(attachment_repo, verify_direct_winner_tx, fun(_, ?KEY) -> ok end),
        ok = meck:expect(attachment_repo, find_by_path_for_update_tx, fun(_C, ?KEY) ->
            {ok, winner_row()}
        end),
        Previous
    catch
        Class:Reason:Stack ->
            try
                cleanup(Previous)
            catch
                CleanupClass:CleanupReason ->
                    erlang:raise(
                        Class,
                        {avatar_fixture_setup_and_cleanup_failed, Reason,
                            {CleanupClass, CleanupReason}},
                        Stack
                    )
            end,
            erlang:raise(Class, Reason, Stack)
    end.

cleanup(Previous) ->
    try
        try
            unload_mock(attachment_repo)
        after
            unload_mock(elib_pg)
        end
    after
        lists:foreach(fun restore_fixture_env/1, Previous)
    end.

unload_mock(Module) ->
    case lists:member(Module, meck:mocked()) of
        true -> ok = meck:unload(Module);
        false -> ok
    end.

restore_fixture_env({Key, undefined}) ->
    ok = application:unset_env(imboy, Key);
restore_fixture_env({Key, {ok, Value}}) ->
    ok = application:set_env(imboy, Key, Value).

edge_form_hit() ->
    EdgeUrl = attachment_edge_form(),
    meck:expect(elib_pg, query, fun(_C, Sql, Args) ->
        case binary:match(Sql, <<"fn_avatar_alias_bound_visible">>) of
            nomatch ->
                %% 双形态前不应出现无 fn 的候选查询（edge 腿命中即返回）
                erlang:error({unexpected_query, Sql});
            _ ->
                case lists:nth(2, Args) of
                    EdgeUrl -> {ok, [#{<<"path">> => ?KEY}]};
                    _ -> {ok, []}
                end
        end
    end),
    {ok, Row} = attachment_avatar_alias_repo:resolve(?ALIAS),
    ?assertEqual(?KEY, maps:get(<<"path">>, Row)).

public_form_hit() ->
    %% leg 1（edge 形态）未命中 → 公开腿：候选 path 查询（无 fn）+ 公开
    %% 形态 visibility 复核（AS visible）
    meck:expect(elib_pg, query, fun(_C, Sql, Args) ->
        IsFn = binary:match(Sql, <<"fn_avatar_alias_bound_visible">>) =/= nomatch,
        IsPublicCheck = IsFn andalso binary:match(Sql, <<"AS visible">>) =/= nomatch,
        cond_dispatch(
            binary:match(Sql, <<"FROM attachment_avatar_alias">>), IsFn, IsPublicCheck, Args
        )
    end),
    {ok, Row} = attachment_avatar_alias_repo:resolve(?ALIAS),
    ?assertEqual(?KEY, maps:get(<<"path">>, Row)).

both_miss() ->
    meck:expect(elib_pg, query, fun(_C, _Sql, _Args) -> {ok, []} end),
    ?assertEqual({error, not_found}, attachment_avatar_alias_repo:resolve(?ALIAS)).

no_edge_base() ->
    application:unset_env(imboy, avatar_edge_base_url),
    meck:expect(elib_pg, query, fun(_C, Sql, Args) ->
        IsFn = binary:match(Sql, <<"fn_avatar_alias_bound_visible">>) =/= nomatch,
        IsPublicCheck = IsFn andalso binary:match(Sql, <<"AS visible">>) =/= nomatch,
        cond_dispatch(
            binary:match(Sql, <<"FROM attachment_avatar_alias">>), IsFn, IsPublicCheck, Args
        )
    end),
    {ok, Row} = attachment_avatar_alias_repo:resolve(?ALIAS),
    ?assertEqual(?KEY, maps:get(<<"path">>, Row)).

%% ===== 内部 =====

%% query 分发：候选 path 查询（无 fn）→ path 行；公开形态 visibility →
%% path 派生公开 URL 命中；其余 fn 调用（edge 腿）→ 未命中。
cond_dispatch(PathQuery, IsFn, IsPublicCheck, Args) ->
    case {PathQuery, IsFn, IsPublicCheck} of
        {nomatch, true, true} ->
            [Alias, Url] = Args,
            _ = Alias,
            case Url =:= elib_oss:public_url_for_key(?KEY) of
                true -> {ok, [#{<<"visible">> => true}]};
                false -> {ok, []}
            end;
        {_Match, false, false} ->
            {ok, [#{<<"path">> => ?KEY}]};
        _ ->
            {ok, []}
    end.

attachment_edge_form() ->
    {ok, Url} = attachment_avatar_alias_repo:public_url(?ALIAS),
    Url.

winner_row() ->
    #{
        <<"path">> => ?KEY,
        <<"status">> => 1,
        <<"lifecycle_state">> => <<"live">>
    }.
