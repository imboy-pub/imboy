-module(enterprise_workspace_write_logic).
-moduledoc "企业 Application 写入编排 —— 资源、审计与幂等同事务提交。".
-export([write/6, write_tx/7]).

write(Ctx, archive, Key, Digest, WsId, Body) ->
    cs_pg_journal_workspace:with_change_tx(fun(Conn) ->
        write_tx(Conn, Ctx, archive, Key, Digest, WsId, Body)
    end).

write_tx(Conn, Ctx, Op, Key, Digest, WsId, Body) ->
    ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx, Key),
    validate(Op, Body),
    {Route, Type} = route(Op),
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok -> ok;
        {error, R0} -> fail(enterprise_internal_boundary:error_code(R0))
    end,
    Admission = enterprise_internal_idempotency:begin_tx(Conn, Ctx, Type, Key, Digest),
    Row =
        case Op of
            create -> undefined;
            _ -> lock(Conn, Ctx, WsId)
        end,
    case
        enterprise_internal_boundary:enforce(
            Conn,
            Ctx,
            Route,
            case Op of
                create -> undefined;
                _ -> WsId
            end
        )
    of
        ok -> ok;
        {error, R} -> fail(enterprise_internal_boundary:error_code(R))
    end,
    case Admission of
        {ok, inserted} ->
            Id = mutate(Conn, Ctx, Op, Row, Body, Key),
            Current = lock(Conn, Ctx, Id),
            audit(Conn, Ctx, Id, Op),
            Encoded = jsone:encode(view(Current)),
            case
                enterprise_internal_idempotency:complete_tx(Conn, Ctx, Type, Key, Id, 200, Encoded)
            of
                ok -> {ok, 200, Encoded, []};
                _ -> fail(internal_error)
            end;
        {ok, replay, #{response_code := Status, response_body := Encoded}} when
            is_binary(Encoded)
        ->
            {ok, Status, Encoded, [enterprise_internal_idempotency:replay_header()]};
        {ok, pending} ->
            fail(idempotency_conflict);
        {error, digest_conflict} ->
            fail(idempotency_conflict);
        _ ->
            fail(internal_error)
    end.

route(create) -> {<<"INT-37">>, <<"workspace_create">>};
route(update) -> {<<"INT-38">>, <<"workspace_update">>};
route(archive) -> {<<"INT-39">>, <<"workspace_archive">>}.

mutate(Conn, Ctx, create, _Row, Body, Digest) ->
    create_tx(Conn, Ctx, Body, Digest);
mutate(Conn, Ctx, Op, Row, Body, _Digest) ->
    case {maps:get(<<"status">>, Row), maps:get(<<"version">>, Row)} of
        {<<"active">>, V} ->
            case V =:= maps:get(<<"expected_version">>, Body) of
                true -> ok;
                false -> fail(version_conflict)
            end;
        _ ->
            fail(resource_not_found)
    end,
    Id = maps:get(<<"id">>, Row),
    _ =
        case Op of
            update -> update_tx(Conn, Id, Row, Body);
            archive -> archive_tx(Conn, Ctx, Id, Body)
        end,
    Id.

create_tx(Conn, Ctx, Body, Key) ->
    Owner = maps:get(<<"owner_user_id">>, Body),
    %% BE06 FP-06-5：请求标记取认证来源身份（消灭 ibs_ Ctx 缺 application_id
    %% 键的 badarg）。App 分支产物逐字不变；系统分支加 sys- 前缀+系统 id，
    %% 隔离跨来源 request_id 同形碰撞（idempotency 主作用域已在 BE12 按
    %% (source_kind, source_id) 分键，此处是资源侧二次标记）。
    App = source_ref_bin(Ctx),
    Token = binary:encode_hex(crypto:hash(sha256, Key), lowercase),
    Request = <<"internal-", App/binary, "-", Token/binary>>,
    Result =
        try
            workspace_ds:create_template_tx(
                Conn,
                Owner,
                maps:get(organization_id, Ctx),
                maps:get(<<"name">>, Body),
                Request
            )
        catch
            throw:{abort_tx, {idempotent_hit, Existing}} -> Existing;
            throw:{abort_tx, R} -> fail(code(R))
        end,
    maps:get(workspace_id, Result).

update_tx(Conn, Id, Row, Body) ->
    Branding = maps:merge(
        branding(maps:get(<<"branding">>, Row)), maps:get(<<"branding">>, Body, #{})
    ),
    case
        workspace_repo:update_profile_tx(
            Conn,
            Id,
            maps:get(<<"name">>, Body, maps:get(<<"name">>, Row)),
            maps:get(<<"logo">>, Body, maps:get(<<"logo">>, Row)),
            Branding
        )
    of
        ok -> ok;
        {error, R} -> fail(code(R))
    end.

archive_tx(Conn, Ctx, Id, Body) ->
    Replacement = maps:get(<<"replacement_workspace_id">>, Body, undefined),
    case Replacement of
        undefined ->
            ok;
        _ ->
            _ = lock(Conn, Ctx, Replacement),
            case enterprise_internal_boundary:enforce(Conn, Ctx, <<"INT-38">>, Replacement) of
                ok -> ok;
                {error, E} -> fail(enterprise_internal_boundary:error_code(E))
            end
    end,
    try
        workspace_ds:archive_tx(Conn, Id, null, Replacement)
    catch
        throw:{abort_tx, R} -> fail(code(R))
    end.

lock(Conn, Ctx, Id) ->
    case workspace_repo:internal_lock_tx(Conn, maps:get(organization_id, Ctx), Id) of
        {ok, Row} -> Row;
        {error, not_found} -> fail(resource_not_found);
        {error, _} -> fail(internal_error)
    end.

%% BE06 N-3（FP-06-5 §2）：actor_role/detail 走 BE12 §D 单一 helper 归因，
%% 杜绝系统路径伪造 App actor（审计失真，ADR-08/PRD §6.5）。App 行 detail
%% 保留 application_id/correlation_id 原键 + 追加 source 双键与
%% origin_application_id（jsonb 追加，历史行不改写，PRD §7.4）；integration
%% 行不产 application_id/origin 键（不伪造 null App 归属，BE03 §A6 同款），
%% 以 source 双键归因。
audit(Conn, Ctx, Id, Op) ->
    case
        enterprise_audit_event_repo:append_tx(Conn, maps:get(organization_id, Ctx), #{
            resource_type => <<"workspace">>,
            resource_id => Id,
            action => <<"workspace.", (atom_to_binary(Op, utf8))/binary>>,
            actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
            detail => audit_detail(Ctx)
        })
    of
        {ok, _} -> ok;
        {error, _} -> fail(internal_error)
    end.

-spec audit_detail(map()) -> map().
audit_detail(Ctx) ->
    Base =
        case maps:get(source_kind, Ctx, application) of
            application ->
                #{application_id => maps:get(application_id, Ctx, null)};
            integration_system ->
                #{}
        end,
    maps:merge(
        Base#{correlation_id => maps:get(correlation_id, Ctx, null)},
        enterprise_internal_auth:audit_detail(Ctx)
    ).

%% @doc 资源侧请求标记的来源段：App=application_id（历史逐字）；系统=
%% sys-<system_id>（FP-06-5；无 App 归属可写）。
-spec source_ref_bin(map()) -> binary().
source_ref_bin(#{source_kind := integration_system, source_id := SysId}) ->
    <<"sys-", (integer_to_binary(SysId))/binary>>;
source_ref_bin(#{application_id := AppId}) ->
    integer_to_binary(AppId).

view(Row) ->
    maps:merge(
        maps:with(
            [
                <<"name">>,
                <<"logo">>,
                <<"owner_id">>,
                <<"status">>,
                <<"version">>,
                <<"created_at">>,
                <<"updated_at">>
            ],
            Row
        ),
        #{
            <<"workspace_id">> => maps:get(<<"id">>, Row),
            <<"branding">> => workspace_ds:branding_public_view(maps:get(<<"branding">>, Row))
        }
    ).
branding(B) when is_map(B) -> B;
branding(B) when is_binary(B) -> jsone:decode(B).

validate(create, Body) ->
    keys(Body, [<<"owner_user_id">>, <<"name">>]),
    id(maps:get(<<"owner_user_id">>, Body, undefined)),
    name(maps:get(<<"name">>, Body, undefined));
validate(Op, Body) ->
    Allowed =
        case Op of
            update -> [<<"expected_version">>, <<"name">>, <<"logo">>, <<"branding">>];
            archive -> [<<"expected_version">>, <<"replacement_workspace_id">>]
        end,
    keys(Body, Allowed),
    id(maps:get(<<"expected_version">>, Body, undefined)),
    case Op of
        update ->
            case maps:size(Body) > 1 of
                true -> ok;
                false -> fail(invalid_request)
            end,
            validate_fields(Body);
        archive ->
            case maps:find(<<"replacement_workspace_id">>, Body) of
                {ok, V} -> id(V);
                error -> ok
            end
    end.
keys(Body, Allowed) when is_map(Body) ->
    case maps:keys(Body) -- Allowed of
        [] -> ok;
        _ -> fail(invalid_request)
    end;
keys(_, _) ->
    fail(invalid_request).
id(I) when is_integer(I), I > 0, I =< 9223372036854775807 -> ok;
id(_) -> fail(invalid_request).
name(N) when is_binary(N), byte_size(N) > 0, byte_size(N) =< 800 ->
    case unicode:characters_to_list(N) of
        L when is_list(L), length(L) =< 200 ->
            case string:trim(L) =/= [] andalso not lists:member(0, L) of
                true -> ok;
                false -> fail(invalid_request)
            end;
        _ ->
            fail(invalid_request)
    end;
name(_) ->
    fail(invalid_request).
validate_fields(Body) ->
    maps:foreach(
        fun
            (<<"name">>, V) ->
                name(V);
            (<<"logo">>, V) when is_binary(V), byte_size(V) =< 2048 -> ok;
            (<<"branding">>, V) when is_map(V), map_size(V) > 0 ->
                keys(V, [<<"name">>, <<"logo">>, <<"primaryColor">>]),
                maps:foreach(
                    fun
                        (<<"name">>, N) ->
                            name(N);
                        (<<"logo">>, L) when is_binary(L), byte_size(L) =< 2048 -> ok;
                        (<<"primaryColor">>, C) when is_binary(C), byte_size(C) =:= 7 ->
                            case re:run(C, <<"^#[0-9a-fA-F]{6}$">>, [{capture, none}]) of
                                match -> ok;
                                _ -> fail(invalid_request)
                            end;
                        (_, _) ->
                            fail(invalid_request)
                    end,
                    V
                );
            (<<"expected_version">>, _) ->
                ok;
            (_, _) ->
                fail(invalid_request)
        end,
        Body
    ).
code(organization_create_forbidden) -> organization_boundary_violation;
code(owner_workspace_limit) -> resource_conflict;
code({default_workspace_handover_required, _}) -> resource_conflict;
code({default_workspace_handover_invalid, _}) -> resource_conflict;
code(already_archived) -> resource_not_found;
code(_) -> internal_error.
-spec fail(atom() | binary()) -> no_return().
fail(C) when is_atom(C) -> fail(atom_to_binary(C, utf8));
fail(C) -> throw({rollback, {internal_error_code, C}}).
