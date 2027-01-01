-module(enterprise_announcement_targets_admin_logic).

-moduledoc "公告目标配置的组织绑定与系统版本串行化。".

-export([get/2, get_tx/3, candidates/5, replace/4, replace_tx/5, lock_configuration_tx/4]).

-spec candidates(pos_integer(), pos_integer(), group | channel, pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
candidates(SystemId, OrgId, Type, Page, Size) ->
    tx(fun(Conn) ->
        _ = must(configuration_version_tx(Conn, SystemId, OrgId)),
        enterprise_announcement_target_scope_repo:candidates_tx(Conn, OrgId, Type, Page, Size)
    end).

-spec get(pos_integer(), pos_integer()) -> {ok, map()} | {error, term()}.
get(SystemId, OrgId) ->
    tx(fun(Conn) -> get_tx(Conn, SystemId, OrgId) end).

get_tx(Conn, SystemId, OrgId) ->
    Version = must(configuration_version_tx(Conn, SystemId, OrgId)),
    Grants = must(enterprise_announcement_target_grant_repo:list_tx(Conn, SystemId, OrgId)),
    Targets = [{target_type(Type), Id} || #{<<"type">> := Type, <<"id">> := Id} <- Grants],
    Available = must(enterprise_announcement_target_scope_repo:available_tx(Conn, OrgId, Targets)),
    ByKey = maps:from_list([
        {{Type, Id}, Row}
     || #{<<"type">> := Type, <<"id">> := Id} = Row <- Available
    ]),
    Rows = [
        maps:get({Type, Id}, ByKey, Grant#{
            <<"label">> => integer_to_binary(Id),
            <<"available">> => false
        })
     || #{<<"type">> := Type, <<"id">> := Id} = Grant <- Grants
    ],
    {ok, #{<<"configuration_version">> => Version, <<"targets">> => Rows}}.

target_type(<<"group">>) -> group;
target_type(<<"channel">>) -> channel;
target_type(<<"organization">>) -> organization.

-spec replace(pos_integer(), pos_integer(), term(), map()) -> {ok, map()} | {error, term()}.
replace(SystemId, OrgId, Body, Actor) ->
    case enterprise_announcement_targets_input:parse(OrgId, Body) of
        {ok, Version, Targets} ->
            tx(fun(Conn) -> replace_tx(Conn, SystemId, OrgId, {Version, Targets}, Actor) end);
        {error, _} = Error ->
            Error
    end.

%% Input comes from the validated parser, and the caller owns the transaction.
replace_tx(Conn, SystemId, OrgId, {Version, Targets}, Actor) ->
    ok = must(lock_configuration_tx(Conn, SystemId, OrgId, Version)),
    Rows = must(enterprise_announcement_target_scope_repo:validate_tx(Conn, OrgId, Targets)),
    Before = must(enterprise_announcement_target_grant_repo:list_tx(Conn, SystemId, OrgId)),
    After = [maps:with([<<"type">>, <<"id">>], Row) || Row <- Rows],
    NewVersion =
        case lists:sort(Before) =:= lists:sort(After) of
            true -> Version;
            false -> persist(Conn, SystemId, OrgId, Targets, {Before, After}, Actor)
        end,
    {ok, #{<<"configuration_version">> => NewVersion, <<"targets">> => Rows}}.

persist(Conn, SystemId, OrgId, Targets, {Before, After}, Actor) ->
    ok = must(enterprise_announcement_group_revision:prepare_replace_tx(
        Conn, OrgId, SystemId, Before, After
    )),
    ok = must(enterprise_announcement_target_grant_repo:replace_tx(Conn, SystemId, OrgId, Targets)),
    Version = must(
        enterprise_integration_system_repo:bump_configuration_version_tx(Conn, SystemId)
    ),
    Event = #{
        resource_type => <<"enterprise_integration_system">>,
        resource_id => SystemId,
        action => <<"announcement_targets_replace">>,
        actor_user_id => undefined,
        actor_role => <<"platform_admin">>,
        detail => #{
            <<"adm_user_id">> => maps:get(adm_user_id, Actor, null),
            <<"actor_account">> => maps:get(account, Actor, <<>>),
            <<"configuration_version">> => Version,
            <<"before">> => Before,
            <<"after">> => After
        }
    },
    _ = must(enterprise_audit_event_repo:append_tx(Conn, OrgId, Event)),
    Version.

tx(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> elib_pg:abort({rollback, Reason}).

-spec lock_configuration_tx(any(), pos_integer(), pos_integer(), pos_integer()) ->
    ok | {error, term()}.
lock_configuration_tx(Conn, SystemId, OrgId, ExpectedVersion) ->
    case configuration_version_tx(Conn, SystemId, OrgId) of
        {ok, ExpectedVersion} -> ok;
        {ok, _} -> {error, version_conflict};
        {error, _} = Error -> Error
    end.

configuration_version_tx(Conn, SystemId, OrgId) ->
    case organization_member_repo:find_organization_for_share_tx(Conn, OrgId, <<"status">>) of
        {ok, #{<<"status">> := <<"active">>}} ->
            lock_system(Conn, SystemId, OrgId);
        {ok, _} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.

lock_system(Conn, SystemId, OrgId) ->
    case enterprise_integration_system_repo:lock_tx(Conn, SystemId) of
        {ok, #{<<"status">> := Status, <<"configuration_version">> := Version}} when
            Status =:= <<"active">>; Status =:= <<"draft">>; Status =:= <<"disabled">>
        ->
            case enterprise_announcement_target_scope_repo:lock_binding_tx(Conn, SystemId, OrgId) of
                ok -> {ok, Version};
                {error, _} = Error -> Error
            end;
        {ok, _} ->
            {error, not_found};
        {error, _} = Error ->
            Error
    end.
