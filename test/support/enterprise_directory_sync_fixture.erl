-module(enterprise_directory_sync_fixture).
-export([
    sync_case/1, sync_case/2, mock_case/2, prepare_person/0, ctx/0, body/0, person/0, department/0
]).
-define(SRC, {<<"integration_system">>, 1}).

%% Keep meck's BEAM backup and restore in a per-case fixture. EUnit still
%% enforces its normal timeout on every test body and runs cleanup separately.
sync_case(Test) ->
    sync_case([], Test).

sync_case(Extra, Test) ->
    Modules = [
        enterprise_internal_idempotency,
        enterprise_directory_source_repo,
        organization_repo,
        enterprise_audit_event_repo,
        enterprise_source_person_repo,
        organization_member_logic,
        %% The Journal directory revision is fenced before the PG commit; the
        %% fence has its own suite and is a no-op for this file's assertions.
        enterprise_application_directory_revision,
        %% T03 首次进入挂点（C 写入 claim_login_tx / claim_and_project_tx）：
        %% 默认工作区成员补齐有自己的 PG 套件，本文件只断言挂点被调用。
        organization_first_entry_app
    ],
    fixture(Modules ++ Extra, fun sync_defaults/0, Test).

mock_case(Modules, Test) ->
    fixture(Modules, fun() -> ok end, Test).

fixture(Modules, Configure, Test) ->
    {setup, fun() -> setup(Modules, Configure, []) end, fun cleanup/1, Test}.

setup([], Configure, Owned) ->
    try
        Configure(),
        Owned
    catch
        Class:Reason:Stack ->
            cleanup(Owned),
            erlang:raise(Class, Reason, Stack)
    end;
setup([Module | Rest], Configure, Owned) ->
    try meck:new(Module, [non_strict]) of
        ok -> setup(Rest, Configure, [Module | Owned])
    catch
        Class:Reason:Stack ->
            cleanup(Owned),
            erlang:raise(Class, Reason, Stack)
    end.

cleanup([]) ->
    ok;
cleanup([Module | Rest]) ->
    try
        meck:unload(Module)
    after
        cleanup(Rest)
    end.

sync_defaults() ->
    meck:expect(organization_first_entry_app, ensure_default_member_tx, fun(conn, _, _) ->
        ok
    end),
    meck:expect(enterprise_application_directory_revision, prepare_tx, fun(conn, _) ->
        ok
    end),
    meck:expect(enterprise_internal_idempotency, serialize_tx, fun(_, _, _) -> ok end),
    meck:expect(enterprise_internal_idempotency, valid_key, fun(_) -> true end),
    meck:expect(enterprise_internal_idempotency, request_digest, fun(_, _, _) ->
        {ok, <<"digest">>}
    end),
    meck:expect(enterprise_directory_source_repo, authorize_tx, fun(conn, _) ->
        {ok, #{}}
    end),
    meck:expect(enterprise_directory_source_repo, lock_source_tx, fun(conn, _) ->
        {ok, #{<<"id">> => 10}}
    end),
    meck:expect(enterprise_directory_source_repo, save_offboarding_tx, fun(
        conn, ?SRC, 10, _, _
    ) ->
        ok
    end),
    meck:expect(
        enterprise_directory_source_repo,
        organization_tx,
        fun(conn, ?SRC, _) ->
            {ok, #{
                <<"id">> => 10,
                <<"organization_id">> => 10,
                <<"source_version">> => 0
            }}
        end
    ),
    meck:expect(
        organization_repo,
        find_for_update_tx,
        fun(conn, 10) -> {ok, #{<<"id">> => 10, <<"status">> => <<"active">>}} end
    ),
    meck:expect(
        organization_repo,
        find_for_no_key_update_tx,
        fun(conn, 10) -> {ok, #{<<"id">> => 10, <<"status">> => <<"active">>}} end
    ),
    %% P06：claim 投影链由行重建 payload Spec（含/不含 role 按存储
    %% digest 实测选择）；单测里 digest 被 mock 成 <<"digest">>，
    %% 按行内容重建即可（与真实实现键集一致）。
    meck:expect(
        enterprise_directory_source_repo,
        membership_spec,
        fun(Source) ->
            Depts =
                case maps:get(<<"department_external_ids">>, Source, <<"[]">>) of
                    Bin when is_binary(Bin) -> jsone:decode(Bin);
                    List when is_list(List) -> List
                end,
            {ok, #{
                <<"version">> => maps:get(<<"source_version">>, Source, 1),
                <<"status">> => maps:get(<<"status">>, Source, <<"active">>),
                <<"department_external_ids">> => Depts,
                <<"role">> => maps:get(<<"role">>, Source, <<"member">>)
            }}
        end
    ).

prepare_person() ->
    meck:expect(enterprise_internal_idempotency, begin_tx, fun(conn, _, _, _, _) ->
        {ok, inserted}
    end),
    meck:expect(organization_repo, update_tx, fun(conn, 10, _, null, null) -> {ok, #{}} end),
    meck:expect(enterprise_directory_source_repo, save_organization_tx, fun(conn, ?SRC, _, 10, _) ->
        ok
    end),
    meck:expect(enterprise_source_person_repo, find_tx, fun(conn, ?SRC, _) ->
        {ok, #{<<"user_id">> => 42}}
    end),
    meck:expect(enterprise_source_person_repo, sync_tx, fun(conn, ?SRC, _, _, _, _) ->
        {ok, #{<<"user_id">> => 42}}
    end),
    meck:expect(
        enterprise_directory_source_repo,
        membership_tx,
        fun(conn, ?SRC, 10, _) ->
            {ok, #{
                <<"managed">> => true,
                <<"source_version">> => 1,
                <<"status">> => <<"active">>
            }}
        end
    ),
    meck:expect(enterprise_directory_source_repo, department_members_tx, fun(
        conn, ?SRC, 10, 42, []
    ) ->
        ok
    end),
    meck:expect(enterprise_directory_source_repo, save_membership_tx, fun(
        conn, ?SRC, 10, _, true, 42, _
    ) ->
        ok
    end),
    meck:expect(enterprise_audit_event_repo, append_tx, fun(conn, 10, _) -> {ok, 123} end),
    meck:expect(enterprise_internal_idempotency, complete_tx, fun(conn, _, _, _, 10, 200, _) ->
        ok
    end).

ctx() ->
    #{
        organization_id => 10,
        source_kind => integration_system,
        source_id => 1,
        credential_id => 2,
        authentication => hmac
    }.
body() ->
    #{
        <<"organization">> => #{
            <<"external_id">> => <<"org">>,
            <<"name">> => <<"Org">>,
            <<"version">> => 1
        },
        <<"departments">> => [],
        <<"persons">> => []
    }.
person() ->
    #{
        <<"external_user_id">> => <<"person">>,
        <<"display_name">> => <<"Name">>,
        <<"source_status">> => <<"active">>,
        <<"source_version">> => 1,
        <<"membership">> => #{
            <<"version">> => 1,
            <<"status">> => <<"active">>,
            <<"department_external_ids">> => []
        }
    }.
department() ->
    #{
        <<"external_id">> => <<"dept">>,
        <<"parent_external_id">> => null,
        <<"name">> => <<"Dept">>,
        <<"status">> => <<"active">>,
        <<"version">> => 1
    }.
