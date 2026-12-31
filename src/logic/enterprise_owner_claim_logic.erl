-module(enterprise_owner_claim_logic).

%% BE17 (ADR-000-14 F-4, D-6): Owner claim / change / transfer, adm domain.
%% Anti-preemption contract (ADR-000-13 item 4 / F-5): nothing here can be
%% triggered by organization names, external ids or third-party requests —
%% every entry requires an authenticated /api/adm session (handler layer) and
%% explicit operator attribution, and every outcome is audit-logged
%% (operator, previous owner, new owner, evidence type).
%%
%% Trusted identity evidence (v0.9, INT01 to finalize): claim (GI-24) requires
%% the claimant to map via enterprise_source_person to an external identity
%% marked as owner in the organization's current directory source data
%% (owner_external_user_id); no marker / no mapping -> claim_evidence_required
%% (fail closed). change (GI-25) is an explicit admin assignment of an active
%% Human account. transfer (GI-26) additionally requires the new owner to be
%% an active organization member.

%% claim/change/transfer wrap the *_tx bodies in elib_pg:with_tx (HTTP path);
%% the tx bodies are exported for direct transactional composition/tests that
%% already own a connection.
-export([claim/3, change/3, transfer/3, claim_tx/4, change_tx/4, transfer_tx/4]).

-export([list_organizations/4, admin_action/4]).

-include("imboy_const.hrl").
-include("log.hrl").

%% 默认工作区命名与 APP 建企同构（organization_logic:?DEFAULT_WS_NAME 同字面量；
%% Admin 建企由调用方显式给名，而认领合同不新增 default_workspace_name 字段，
%% 故取 APP 侧固定名——不发明新的服务端命名/多语言方案）。
-define(DEFAULT_WS_NAME, <<"默认工作区"/utf8>>).

%% HTTP 变更/转移要求审计原因。内部事务调用保留原接口。
admin_action(_, _, #{claimant_user_id := Uid}, _) when not is_integer(Uid); Uid =< 0 ->
    {error, invalid_request};
admin_action(claim, OrgId, Input, _) ->
    claim(none, OrgId, Input);
admin_action(Action, OrgId, #{operator := Operator} = Input, Raw) when
    is_binary(Raw), (Action =:= change orelse Action =:= transfer)
->
    Reason = string:trim(Raw),
    %% 与 Admin 的 String.length 一致，按 UTF-16 代码单元计数。
    case byte_size(unicode:characters_to_binary(Reason, utf8, utf16)) of
        Len when Len > 0, Len =< 1024 ->
            Request = Input#{operator := Operator#{reason => Reason}},
            case Action of
                change -> change(none, OrgId, Request);
                transfer -> transfer(none, OrgId, Request)
            end;
        _ ->
            {error, invalid_reason}
    end;
admin_action(_, _, _, _) ->
    {error, invalid_reason}.

%% Operator = #{adm_user_id := integer()} (audit attribution only; it never
%% grants the claim itself — evidence rules below are server-side).
%%
%% Journal 感知包裹与 workspace_ds:create_template/4 同款
%% （cs_pg_journal_workspace:with_change_tx——仓内「同事务创建 Workspace
%% 资源」的既定写法；本事务经 create_default_template_tx 间接建 Workspace
%% 行，回滚时由该封装按登记 scope 做 best-effort 对账）。
claim(_Conn, OrgId, Input) when is_integer(OrgId), OrgId > 0 ->
    #{claimant_user_id := Claimant, operator := Operator} = require_input(Input),
    tx_result(
        cs_pg_journal_workspace:with_change_tx(fun(C) ->
            claim_tx(C, OrgId, Claimant, Operator)
        end)
    );
claim(_, _, _) ->
    {error, invalid_request}.

change(_Conn, OrgId, Input) when is_integer(OrgId), OrgId > 0 ->
    #{claimant_user_id := Claimant, operator := Operator} = require_input(Input),
    run_tx(fun(C) -> change_tx(C, OrgId, Claimant, Operator) end);
change(_, _, _) ->
    {error, invalid_request}.

transfer(_Conn, OrgId, Input) when is_integer(OrgId), OrgId > 0 ->
    #{claimant_user_id := Claimant, operator := Operator} = require_input(Input),
    run_tx(fun(C) -> transfer_tx(C, OrgId, Claimant, Operator) end);
transfer(_, _, _) ->
    {error, invalid_request}.

run_tx(Fun) ->
    tx_result(elib_pg:with_tx(Fun)).

tx_result({rollback, Reason}) -> {error, Reason};
tx_result(Result) -> Result.

%%%===================================================================
%%% Transactions (Logic -> Repo single direction)
%%%===================================================================

claim_tx(Conn, OrgId, Claimant, Operator) ->
    Org = must(enterprise_owner_claim_repo:find_for_update_tx(Conn, OrgId)),
    case claim_status(Org) of
        <<"pending_claim">> -> ok;
        <<"claimed">> -> fail(already_claimed)
    end,
    true = maps:get(<<"status">>, Org) =:= <<"active">> orelse fail(resource_conflict),
    %% Require trusted directory evidence before any owner or resource write.
    ok = must(
        enterprise_directory_source_repo:claim_evidence_tx(Conn, OrgId, Claimant)
    ),
    {ok, Claimed} = reassign_tx(
        Conn,
        Org,
        Claimant,
        <<"organization_owner_claimed">>,
        <<"directory_owner_marker">>,
        Operator
    ),
    ok = provision_default_workspace_tx(Conn, Claimed, Claimant),
    {ok, Claimed}.

provision_default_workspace_tx(Conn, #{<<"id">> := OrgId}, Claimant) ->
    %% The organization row remains locked until ownership and the entire template commit.
    case organization_default_workspace_pg:find_tx(Conn, OrgId) of
        {ok, _} ->
            ok;
        {error, not_found} ->
            {ok, #{workspace_id := WsId}} =
                workspace_ds:create_default_template_tx(
                    Conn, Claimant, OrgId, ?DEFAULT_WS_NAME
                ),
            %% Legacy pending organizations can already contain a non-default workspace:
            %% ensure_first_workspace_tx (inside the template primitive) only sets the
            %% default relation for the first workspace, so set it explicitly here.
            _ = must(organization_default_workspace_pg:upsert_tx(Conn, OrgId, WsId)),
            ok;
        {error, Reason} ->
            fail(Reason)
    end.

change_tx(Conn, OrgId, Claimant, Operator) ->
    Org = must(enterprise_owner_claim_repo:find_for_update_tx(Conn, OrgId)),
    <<"claimed">> = claim_status(Org),
    reassign_tx(
        Conn, Org, Claimant, <<"organization_owner_changed">>, <<"admin_assignment">>, Operator
    ).

transfer_tx(Conn, OrgId, Claimant, Operator) ->
    Org = must(enterprise_owner_claim_repo:find_for_update_tx(Conn, OrgId)),
    <<"claimed">> = claim_status(Org),
    %% Transfer target must already be an active member of this organization.
    ok = must(enterprise_owner_claim_repo:is_active_member_tx(Conn, OrgId, Claimant)),
    reassign_tx(
        Conn, Org, Claimant, <<"organization_owner_transferred">>, <<"member_transfer">>, Operator
    ).

%% C04 write order: move the organization.owner_id projection FIRST, then
%% demote the previous owner member row (the 00000113 BEFORE guard rejects
%% demoting the still-projected owner), then promote the new owner member row.
%% Deferred invariants from migration 00000306 arbitrate the final state at
%% COMMIT (claimed domain verbatim).
reassign_tx(Conn, Org, Claimant, Action, EvidenceType, Operator) ->
    OrgId = maps:get(<<"id">>, Org),
    PreviousOwner = maps:get(<<"owner_id">>, Org),
    true = PreviousOwner =/= Claimant orelse fail(initial_owner_conflict),
    %% 认领/变更/转移对象必须是启用状态的 Human 账号（FOR SHARE 防并发删）。
    #{<<"id">> := _} =
        must(enterprise_directory_source_repo:confirmed_owner_tx(Conn, Claimant)),
    %% Sanctioned order (organization_owner_store / C04): demote old owner
    %% member first, promote the new one second, move the owner_id projection
    %% LAST — fn_organization_owner_member_sync upserts the new owner row
    %% harmlessly, and the deferred guards arbitrate the final state at
    %% COMMIT (claimed domain verbatim).
    ok =
        case PreviousOwner of
            null ->
                ok;
            _ ->
                must(enterprise_owner_claim_repo:demote_owner_member_tx(Conn, OrgId, PreviousOwner))
        end,
    ok = must(enterprise_owner_claim_repo:insert_owner_member_tx(Conn, OrgId, Claimant)),
    {ok, Claimed} = enterprise_owner_claim_repo:claim_organization_tx(Conn, OrgId, Claimant),
    %% append_tx 返回审计事件行（{ok, Row}）；仅要求成功。
    _ = must(
        enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
            resource_type => <<"organization_owner_claim">>,
            resource_id => OrgId,
            action => Action,
            actor_role => <<"adm_admin">>,
            detail => audit_detail(Operator, #{
                <<"adm_user_id">> => maps:get(adm_user_id, Operator, null),
                <<"previous_owner_user_id">> => PreviousOwner,
                <<"new_owner_user_id">> => Claimant,
                <<"evidence_type">> => EvidenceType
            })
        })
    ),
    {ok, Claimed}.

%%%===================================================================
%%% Internal
%%%===================================================================

require_input(#{claimant_user_id := Uid, operator := Op} = Input) when
    is_integer(Uid), Uid > 0, is_map(Op)
->
    Input;
require_input(_) ->
    fail(invalid_request).

claim_status(#{<<"owner_claim_status">> := Status}) -> Status.

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> fail(Reason).
fail(Reason) -> throw({abort_tx, Reason}).

%% GI-27：列表只提供认领线索，写入时仍在事务内独立核验证据。
list_organizations(Page, Size, Status, Query) when
    is_integer(Page),
    Page > 0,
    Page =< 2147483647,
    is_integer(Size),
    Size > 0,
    Size =< ?MAX_PAGE_SIZE,
    is_binary(Query),
    Status =:= <<>> orelse Status =:= <<"pending_claim">> orelse Status =:= <<"claimed">>
->
    case
        elib_pg:with_tx(fun(C) ->
            enterprise_owner_claim_repo:list_page_tx(C, Page, Size, Status, string:trim(Query))
        end)
    of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end;
list_organizations(_, _, _, _) ->
    {error, invalid_filter}.

audit_detail(#{reason := Reason}, Detail) when is_binary(Reason) ->
    Detail#{<<"reason">> => Reason};
audit_detail(_, Detail) ->
    Detail.
