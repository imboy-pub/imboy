-module(enterprise_department_admin_read_logic).

-export([page/2]).

page(
    #{source_kind := integration_system, source_id := _SystemId, organization_id := OrgId} = Ctx,
    Query
) when
    is_integer(OrgId), OrgId > 0
->
    case {validate(Query), enterprise_cursor_v2:signing_key()} of
        {{ok, Opts}, {ok, Key}} ->
            elib_pg:with_tx(fun(Conn) -> authorized_page(Conn, Ctx, Opts, Key) end);
        {{error, _} = Error, _} ->
            Error;
        {_, {error, _}} ->
            {error, security_gate_closed}
    end;
page(_, _) ->
    {error, organization_boundary_violation}.

validate(Query) ->
    try
        Dept = maps:get(<<"external_department_id">>, Query),
        true = is_binary(Dept) andalso byte_size(Dept) > 0 andalso byte_size(Dept) =< 256,
        true = is_list(unicode:characters_to_list(Dept)),
        View = maps:get(<<"view">>, Query, <<"admins">>),
        true = lists:member(View, [<<"admins">>, <<"audit">>]),
        Size = binary_to_integer(maps:get(<<"page_size">>, Query, <<"50">>)),
        true = Size >= 1 andalso Size =< enterprise_directory_repo:max_page(),
        true =
            maps:keys(Query) --
                [<<"external_department_id">>, <<"view">>, <<"page_size">>, <<"cursor">>] =:= [],
        {ok, #{
            filter => #{<<"external_department_id">> => Dept, <<"department_admin_view">> => View},
            size => Size,
            cursor => maps:get(<<"cursor">>, Query, undefined)
        }}
    catch
        error:_ -> {error, invalid_request}
    end.

authorized_page(Conn, Ctx, #{filter := #{<<"external_department_id">> := Dept}} = Opts, Key) ->
    case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
        ok ->
            Scope = enterprise_source_scope:from_context(Ctx),
            case
                enterprise_directory_source_repo:department_tx(
                    Conn, Scope, maps:get(organization_id, Ctx), Dept
                )
            of
                {ok, #{<<"department_id">> := DeptId}} -> read_page(Conn, Ctx, DeptId, Opts, Key);
                {error, not_found} -> {error, resource_not_found};
                {error, _} -> {error, internal_error}
            end;
        {error, _} = Error ->
            Error
    end.

read_page(Conn, #{organization_id := Org, source_id := System} = Ctx, Dept, Opts, Key) ->
    #{filter := #{<<"department_admin_view">> := View} = Filter, size := Size, cursor := Cursor} =
        Opts,
    case pivot(Cursor, Ctx, Filter, Key) of
        {ok, Id} ->
            Rows =
                case View of
                    <<"admins">> ->
                        After =
                            case Id of
                                null -> 0;
                                _ -> Id
                            end,
                        enterprise_directory_repo:page_department_admins_tx(
                            Conn, Org, System, Dept, After, Size + 1
                        );
                    <<"audit">> ->
                        enterprise_directory_repo:page_department_admin_audit_tx(
                            Conn, Org, System, Dept, Id, Size + 1
                        )
                end,
            format_page(Rows, Ctx, Filter, Size, Key);
        Error ->
            Error
    end.

pivot(undefined, _, _, _) ->
    {ok, null};
pivot(Cursor, #{organization_id := Org, source_id := System}, Filter, Key) when
    is_binary(Cursor), byte_size(Cursor) > 0, byte_size(Cursor) =< 8192
->
    case enterprise_cursor_v2:verify(Cursor, Key) of
        {ok, #{
            <<"family">> := <<"source_departments">>,
            <<"organization_id">> := Org,
            <<"source_kind">> := <<"integration_system">>,
            <<"source_id">> := System,
            <<"filter">> := Filter,
            <<"sort_tuple">> := [Id]
        }} when
            is_integer(Id), Id > 0
        ->
            {ok, Id};
        _ ->
            {error, invalid_request}
    end;
pivot(_, _, _, _) ->
    {error, invalid_request}.

format_page({error, _}, _, _, _, _) ->
    {error, internal_error};
format_page({ok, Rows}, Ctx, Filter, Size, Key) ->
    Items = lists:sublist(Rows, Size),
    More = length(Rows) > Size,
    case next_cursor(More, Items, Ctx, Filter, Key) of
        {ok, Cursor} ->
            {ok, #{
                <<"items">> => [maps:remove(<<"id">>, Row) || Row <- Items],
                <<"page_size">> => Size,
                <<"has_more">> => More,
                <<"next_cursor">> => Cursor
            }};
        {error, _} ->
            {error, internal_error}
    end.

next_cursor(false, _, _, _, _) ->
    {ok, null};
next_cursor(true, Items, #{organization_id := Org, source_id := System}, Filter, Key) ->
    #{<<"id">> := Last} = lists:last(Items),
    Payload = enterprise_cursor_v2:build_payload(
        <<"source_departments">>, Org, System, Filter, [Last], os:system_time(second)
    ),
    enterprise_cursor_v2:sign(
        (maps:remove(<<"application_id">>, Payload))#{
            <<"source_kind">> => <<"integration_system">>, <<"source_id">> => System
        },
        Key
    ).
