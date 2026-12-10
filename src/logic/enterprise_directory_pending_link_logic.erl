%%% @doc C 态域桥消费（OA Zero-Touch V2 / P06；DECISIONS D-17）。
%%%
%%% 纯 ibs_ 客户的存量账号员工（C 态）在 INT-57 拿到 `link_required` 后，
%%% provision 只写了 `enterprise_directory_pending_link` 配对行（OA 断言
%%% ext_id↔user，**零授权效力**）。真正的 claim 由员工本人一次成功的
%%% **短信验证码登录**触发：登录即手机号物理占有证明，信任强度与 B 态建号
%%% 同级，且不需要第二套票据协议。
%%%
%%% 执行纪律（冻结原文）：
%%%  * 消费是登录成功后的**独立短事务旁路**：try/catch 全包，失败只告警，
%%%    绝不阻塞/回滚登录，绝不进登录事务；
%%%  * 单行消费：`FOR UPDATE` 锁定活跃行 → 复核 person 仍可 claim → claim →
%%%    投影全部 pending 来源 → 审计 `directory.pending_link_consumed` →
%%%    `UPDATE ... WHERE consumed_at IS NULL` CAS 收尾（C1/第 9 条）；
%%%  * 复数消费（N2）：该 user 名下**全部**活跃配对逐行独立子流程，单行
%%%    失败不阻断其余行；
%%%  * 只挂短信验证码登录（N1）；jverify 一键登录不挂。
-module(enterprise_directory_pending_link_logic).

-export([consume_for_user/1, consume_on_login/3]).

-include("log.hrl").

%% @doc 消费该 user 名下全部活跃配对（幂等、永不抛出）。
-spec consume_for_user(integer()) -> ok.
consume_for_user(UserId) when is_integer(UserId), UserId > 0 ->
    try
        Rows =
            case
                elib_pg:with_tx(fun(Conn) ->
                    enterprise_directory_pending_link_repo:active_for_user_tx(Conn, UserId)
                end)
            of
                {ok, Active} ->
                    Active;
                {error, Reason} ->
                    ?WARN_LOG({pending_link_list_failed, UserId, Reason}),
                    [];
                {rollback, Reason} ->
                    ?WARN_LOG({pending_link_list_failed, UserId, Reason}),
                    [];
                _ ->
                    []
            end,
        lists:foreach(fun(Row) -> consume_row(UserId, Row) end, Rows),
        ok
    catch
        Class:Crash:Stack ->
            ?WARN_LOG({pending_link_consume_crashed, UserId, Class, Crash, Stack}),
            ok
    end;
consume_for_user(_) ->
    ok.

%% @doc 登录成功收尾的 D-17 消费钩子：mobile 验证码登录（APP/Web）的
%% {ok, _} 结果消费；逐字节原样返回 Result，绝不改变登录结果或抛出。
-spec consume_on_login(binary(), term(), term()) -> term().
consume_on_login(<<"mobile">>, _DType, {ok, Data}) ->
    try
        _ = consume_for_user(ec_cnv:to_integer(maps:get(<<"uid">>, Data))),
        {ok, Data}
    catch
        _:_ -> {ok, Data}
    end;
consume_on_login(_Type, _DType, Result) ->
    Result.

%%%===================================================================
%%% Internal
%%%===================================================================

consume_row(
    UserId,
    #{
        <<"id">> := Id,
        <<"source_kind">> := Kind,
        <<"source_id">> := SourceId,
        <<"external_user_id">> := ExternalId
    }
) ->
    try
        case
            elib_pg:with_tx(fun(Conn) ->
                consume_tx(Conn, Id, UserId, Kind, SourceId, ExternalId)
            end)
        of
            ok ->
                ok;
            {error, Reason} ->
                ?WARN_LOG({pending_link_consume_failed, Id, UserId, Reason}),
                ok;
            {rollback, Reason} ->
                ?WARN_LOG({pending_link_consume_failed, Id, UserId, Reason}),
                ok
        end
    catch
        Class:Crash:Stack ->
            ?WARN_LOG({pending_link_consume_crashed, Id, UserId, Class, Crash, Stack}),
            ok
    end.

consume_tx(Conn, Id, UserId, Kind, SourceId, ExternalId) ->
    Scope = {Kind, SourceId},
    case enterprise_directory_pending_link_repo:lock_active_tx(Conn, Id) of
        {ok, Locked} ->
            %% SEC：锁定行必须仍指向本次登录用户（列表→锁之间可能被
            %% provision 重指），且来源必须仍然存活（绑定 disable/revoke、
            %% 系统停用后不再产生新 claim）。
            case
                maps:get(<<"user_id">>, Locked) =:= UserId andalso
                    live(Conn, Kind, SourceId, ExternalId)
            of
                true ->
                    case enterprise_source_person_repo:find_tx(Conn, Scope, ExternalId) of
                        {ok, Person} ->
                            consume_person(
                                Conn, Id, UserId, Scope, Kind, SourceId, ExternalId, Person
                            );
                        {error, not_found} ->
                            %% person 已不存在：配对留着等过期，不动。
                            ok;
                        {error, Reason} ->
                            {error, Reason}
                    end;
                false ->
                    %% 行已重指 / 来源已停用：留活跃行等过期或恢复。
                    ok
            end;
        {error, not_found} ->
            ok;
        {error, Reason} ->
            {error, Reason}
    end.

live(Conn, Kind, SourceId, ExternalId) ->
    case
        enterprise_directory_pending_link_repo:live_for_person_tx(
            Conn, Kind, SourceId, ExternalId
        )
    of
        {ok, Bool} -> Bool;
        {error, _Reason} -> false
    end.

consume_person(Conn, Id, UserId, Scope, Kind, SourceId, ExternalId, Person) ->
    case maps:get(<<"user_id">>, Person) of
        UserId ->
            %% 已由本人/其他通道 claim：直接补齐投影并收尾（幂等）。
            project_and_consume(Conn, Id, UserId, Scope, Kind, SourceId, ExternalId);
        null ->
            Claimable =
                maps:get(<<"status">>, Person) =:= <<"active">> andalso
                    not maps:get(<<"binding_retired">>, Person, false),
            case Claimable of
                true ->
                    case enterprise_source_person_repo:claim_tx(Conn, Scope, ExternalId, UserId) of
                        {ok, _Claimed} ->
                            project_and_consume(
                                Conn, Id, UserId, Scope, Kind, SourceId, ExternalId
                            );
                        {error, _Reason} ->
                            %% 同源已被他人 claim / 并发竞态：配对留活跃等过期
                            %% （单行失败不阻断其余行）。
                            ok
                    end;
                false ->
                    %% person 离职/退役：配对留活跃等过期。
                    ok
            end;
        _OtherUser ->
            %% 身份已被他人 claim：不接管，配对留活跃等过期。
            ok
    end.

project_and_consume(Conn, Id, UserId, Scope, Kind, SourceId, ExternalId) ->
    ok = enterprise_directory_provision_logic:project_pending(Conn, Scope, ExternalId, UserId),
    ok = audit_consumed(Conn, Kind, SourceId, ExternalId, UserId),
    ok = notify_linked(Conn, UserId, Kind, SourceId, ExternalId),
    enterprise_directory_pending_link_repo:mark_consumed_tx(Conn, Id).

%% SEC-10b：消费成功后给本人写“已通过 X 企业关联”通知；失败使本行回滚，
%% 登录本身不受影响（consume 是隔离旁路，下一轮重试）。
notify_linked(Conn, UserId, Kind, SourceId, ExternalId) ->
    case
        enterprise_directory_pending_link_repo:membership_orgs_tx(
            Conn, Kind, SourceId, ExternalId
        )
    of
        {ok, OrgIds} ->
            lists:foreach(
                fun(OrgId) ->
                    case enterprise_user_notice_logic:notify_linked_tx(Conn, UserId, OrgId) of
                        ok -> ok;
                        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
                    end
                end,
                OrgIds
            ),
            ok;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.

audit_consumed(Conn, Kind, SourceId, ExternalId, UserId) ->
    case
        enterprise_directory_pending_link_repo:membership_orgs_tx(
            Conn, Kind, SourceId, ExternalId
        )
    of
        {ok, OrgIds} ->
            lists:foreach(
                fun(OrgId) ->
                    case
                        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
                            resource_type => <<"directory_pending_link">>,
                            resource_id => OrgId,
                            action => <<"directory.pending_link_consumed">>,
                            actor_role => <<"directory_source">>,
                            detail => #{
                                <<"user_id">> => UserId,
                                <<"external_user_id">> => ExternalId,
                                <<"source_kind">> => Kind,
                                <<"source_id">> => SourceId
                            }
                        })
                    of
                        {ok, _} -> ok;
                        {error, Reason} -> elib_pg:abort({abort_tx, Reason})
                    end
                end,
                OrgIds
            ),
            ok;
        {error, Reason} ->
            elib_pg:abort({abort_tx, Reason})
    end.
