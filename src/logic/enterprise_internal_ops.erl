-module(enterprise_internal_ops).

-export([
    create_application_tx/4,
    create_application/3,
    set_application_status_tx/4,
    set_application_status/3,
    set_application_status_cas/4,
    set_application_status_cas_tx/5
]).

-include("log.hrl").

%%%===================================================================
%%% Application 治理
%%%
%%% R10（IMBOY_Internal_API_ROOT）：application 凭证签发/轮换/吊销运维入口
%%% 已随凭证域退役而删除（契约 §5 删除项清单、§6 回滚边界）。历史凭证行
%%% 由迁移 00000393 统一退役为 revoked，只读保留；application 本身仍是
%%% 可选业务归属（application_id 仅可选归属，不充当凭据）。
%%%===================================================================

%% @doc 事务内创建 application。
create_application_tx(Conn, OrgId, ApplicationKey, Name) ->
    enterprise_application_repo:create_tx(Conn, OrgId, ApplicationKey, Name).

create_application(OrgId, ApplicationKey, Name) ->
    pool(fun(Conn) -> create_application_tx(Conn, OrgId, ApplicationKey, Name) end).

%% @doc 事务内启停 application（active|disabled）。
-spec set_application_status_tx(any(), integer(), integer(), binary()) ->
    ok | {error, not_found | term()}.
set_application_status_tx(Conn, OrgId, AppId, Status) when
    Status =:= <<"active">>; Status =:= <<"disabled">>
->
    case enterprise_application_repo:lock_tx(Conn, OrgId, AppId) of
        {ok, _App} ->
            update_application_status(Conn, AppId, fun() ->
                enterprise_application_repo:update_status_tx(Conn, OrgId, AppId, Status)
            end);
        {error, _} = Error ->
            Error
    end;
set_application_status_tx(_Conn, _OrgId, _AppId, _Status) ->
    {error, invalid_status}.

%% @doc 池化启停 application。
-spec set_application_status(integer(), integer(), binary()) -> ok | {error, term()}.
set_application_status(OrgId, AppId, Status) ->
    pool(fun(Conn) -> set_application_status_tx(Conn, OrgId, AppId, Status) end).

-spec set_application_status_cas(integer(), integer(), pos_integer(), binary()) ->
    ok | {error, invalid_status | not_found | version_conflict | term()}.
set_application_status_cas(OrgId, AppId, ExpectedVersion, Status) ->
    pool(fun(Conn) ->
        set_application_status_cas_tx(Conn, OrgId, AppId, ExpectedVersion, Status)
    end).

set_application_status_cas_tx(Conn, OrgId, AppId, ExpectedVersion, Status) ->
    case validate_lifecycle(Status) of
        ok ->
            case enterprise_application_repo:lock_tx(Conn, OrgId, AppId) of
                {ok, #{<<"version">> := ExpectedVersion}} ->
                    update_application_status(Conn, AppId, fun() ->
                        enterprise_application_repo:update_status_cas_tx(
                            Conn, OrgId, AppId, ExpectedVersion, Status
                        )
                    end);
                {ok, _App} ->
                    {error, version_conflict};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Err ->
            Err
    end.

update_application_status(Conn, AppId, Update) ->
    case enterprise_source_revision:prepare_tx(Conn, application, AppId) of
        ok -> Update();
        {error, _} = Error -> Error
    end.

%%%===================================================================
%%% Internal
%%%===================================================================

-spec pool(fun()) -> term().
pool(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

%% 生命周期四值（迁移 00000143 放宽 ck_ea_status；与 imboyadmin
%% contracts.ts:APPLICATION_STATUSES 同序）。archived 是终态——合法迁移由上层裁决。
-spec validate_lifecycle(binary()) -> ok | {error, invalid_status}.
validate_lifecycle(S) when
    S =:= <<"draft">>; S =:= <<"active">>; S =:= <<"disabled">>; S =:= <<"archived">>
->
    ok;
validate_lifecycle(_) ->
    {error, invalid_status}.
