%%% @doc INT-57 POST /api/internal/v1/directory/persons/provision —— OA 免人工
%%% 接入的批量人员开通（ibs_ 域写面；RUN IMBOY-OA-ZERO-TOUCH-V2 / P03-P04）。
%%%
%%% 契约（test/api/oa-zero-touch/DECISIONS.md D-02/D-03/D-06/D-07/D-11；E2 门 PASS）：
%%%  * 仅 integration_system 域；organization_id 由认证链（org_policy=binding）
%%%    解析，缺省不可达；
%%%  * Idempotency-Key required；整批单事务（D-07）：serialize_tx →
%%%    lock_source_tx(org FOR NO KEY UPDATE) → begin_tx → 逐人 → complete_tx
%%%    （与 INT-43 同序，E2-R2 条件7）；崩溃=全回滚零残留，原 key 重试=空集上
%%%    全量重执行；
%%%  * 逐人判定链（D-03，E2-R3）：invalid / not_synced / person_unavailable /
%%%    linked(A 幂等) / mobile_mismatch / mobile_ambiguous /
%%%    account_unavailable / identity_taken_in_source / link_required(C) /
%%%    linked(B 建号)；identity_conflict 仅作 claim 意外失败兜底（非判定分支）；
%%%  * 手机号：接受裸 1XXXXXXXXXX 或 +861XXXXXXXXXX，统一归一存 +86 规范形
%%%    （D-06，真实 APP 短信链逐字节匹配形态）；全部同号/异号判定用归一形比较；
%%%    不修改任何现有账号 mobile（冻结 2）；
%%%  * 建号：user_repo:create_tx（account_ds 分配 / 随机不可登录初始密码 /
%%%    source=directory_provision）；claim 经 enterprise_source_person_repo:
%%%    claim_tx；投影复用 pending_projections_tx → project_member_tx +
%%%    department_members_tx + save_membership_tx/save_offboarding_tx（E2 已复核
%%%    scope 通用）；**不写** confirmed_owner_user_id / organization.owner_id
%%%    （D-08）；本阶段（P06 前）成员角色按 member 投影，P06 起 role-aware。
%%%
%%% 执行：`IMBOYENV=test INTBE02_INTTEST_PG_USER=… INTBE02_INTTEST_PG_PASSWORD=…
%%% make eunit t=enterprise_directory_provision_param_http_tests`。
-module(enterprise_directory_provision_logic).

-include_lib("epgsql/include/epgsql.hrl").

-export([provision/3, validate/1, project_pending/4]).

%%%===================================================================
%%% API
%%%===================================================================

provision(Ctx, Key, Body) ->
    case validate(Body) of
        ok -> elib_pg:with_tx(fun(Conn) -> provision_tx(Conn, Ctx, Key, Body) end);
        Error -> Error
    end.

%% 信封级校验：精确键 + 批界 + 逐人精确键/类型。mobile 的格式校验在逐人判定
%% 链（D-03 步骤 1 的 invalid 是逐人结局，不是整单 400）。
validate(Body) ->
    try
        keys(Body, [<<"persons">>]),
        Persons = maps:get(<<"persons">>, Body),
        [_ | _] = Persons,
        true = length(Persons) =< 100,
        lists:foreach(fun person_keys/1, Persons),
        ok
    catch
        _:_ -> {error, invalid_request}
    end.

%%%===================================================================
%%% Internal — 事务骨架（与 INT-43 sync_tx 同序，E2-R2 条件7）
%%%===================================================================

provision_tx(Conn, Ctx0, Key, Body) ->
    ok = enterprise_internal_idempotency:serialize_tx(Conn, Ctx0, Key),
    ok = validate(Body),
    ok =
        case enterprise_internal_idempotency:valid_key(Key) of
            true -> ok;
            false -> fail(invalid_idempotency_key)
        end,
    Locked = must(enterprise_directory_source_repo:lock_source_tx(Conn, Ctx0)),
    %% 锁定的组织必须就是认证链解析出的绑定组织（与 sync_organization 同守卫）。
    true = maps:get(<<"id">>, Locked) =:= maps:get(organization_id, Ctx0),
    OrgId = maps:get(organization_id, Ctx0),
    TxCtx = Ctx0,
    Scope = enterprise_source_scope:from_context(Ctx0),
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, TxCtx)),
    Digest =
        must(
            enterprise_internal_idempotency:request_digest(
                <<"POST">>, <<"/api/internal/v1/directory/persons/provision">>, Body
            )
        ),
    case
        enterprise_internal_idempotency:begin_tx(
            Conn, TxCtx, <<"directory_provision">>, Key, Digest
        )
    of
        {ok, replay, Snapshot} ->
            {ok, replay, Snapshot};
        {ok, pending} ->
            fail(idempotency_pending);
        {error, Reason} ->
            fail(Reason);
        {ok, inserted} ->
            apply_provision(Conn, TxCtx, Key, Scope, OrgId, Body)
    end.

%%%===================================================================
%%% Internal — 批处理
%%%===================================================================

apply_provision(Conn, Ctx, Key, Scope, OrgId, Body) ->
    Persons = maps:get(<<"persons">>, Body),
    Items = lists:map(fun(P) -> provision_person(Conn, Scope, P) end, Persons),
    Linked = length([I || I <- Items, maps:get(<<"status">>, I, none) =:= <<"linked">>]),
    LinkRequired =
        length([I || I <- Items, maps:get(<<"status">>, I, none) =:= <<"link_required">>]),
    MobileAmbiguous =
        length([I || I <- Items, maps:get(<<"code">>, I, none) =:= <<"mobile_ambiguous">>]),
    %% SEC-10 手机号探测防护：结局计数走监控（ETS/metric，失败不阻塞批次）。
    {Kind, SourceId} = enterprise_source_scope:parts(Scope),
    enterprise_security_monitor:provision_outcomes(
        Kind, SourceId, OrgId, LinkRequired, MobileAmbiguous
    ),
    Response =
        jsone:encode(#{
            <<"items">> => Items,
            <<"linked">> => Linked,
            <<"conflicts">> => length(Items) - Linked
        }),
    _ =
        must(
            enterprise_audit_event_repo:append_tx(Conn, OrgId, #{
                resource_type => <<"directory_provision">>,
                resource_id => OrgId,
                action => <<"directory.persons_provisioned">>,
                actor_role => enterprise_internal_auth:audit_actor_role(Ctx),
                detail =>
                    (enterprise_internal_auth:audit_detail(Ctx))#{
                        <<"linked">> => Linked,
                        <<"total">> => length(Items),
                        <<"link_required">> => LinkRequired,
                        <<"mobile_ambiguous">> => MobileAmbiguous
                    }
            })
        ),
    _ = must(enterprise_directory_source_repo:authorize_tx(Conn, Ctx)),
    must(
        enterprise_internal_idempotency:complete_tx(
            Conn, Ctx, <<"directory_provision">>, Key, OrgId, 200, Response
        )
    ),
    {ok, applied, #{resource_id => OrgId, response_code => 200, response_body => Response}}.

provision_person(Conn, Scope, P) ->
    ExtId = maps:get(<<"external_user_id">>, P),
    case normalize_mobile(maps:get(<<"mobile">>, P)) of
        invalid ->
            item_code(ExtId, <<"invalid">>, <<"invalid_mobile">>);
        {Canon, Bare} ->
            case enterprise_source_person_repo:find_tx(Conn, Scope, ExtId) of
                {error, not_found} ->
                    item(ExtId, <<"not_synced">>);
                {error, Reason} ->
                    %% 兜底：repo/驱动错误不得以 case-clause 崩溃形式冒泡
                    %% （否则 500 且异常日志可能携带参数）。
                    fail(Reason);
                {ok, Person} ->
                    decide(Conn, Scope, ExtId, Canon, Bare, Person)
            end
    end.

decide(Conn, Scope, ExtId, Canon, Bare, Person) ->
    #{<<"user_id">> := UserId0, <<"status">> := Status, <<"binding_retired">> := Retired} =
        Person,
    case (Status =/= <<"active">>) orelse Retired of
        true ->
            item_code(ExtId, <<"conflict">>, <<"person_unavailable">>);
        false ->
            case UserId0 of
                null ->
                    decide_unclaimed(Conn, Scope, ExtId, Canon, Bare, Person);
                UserId when is_integer(UserId) ->
                    decide_claimed(Conn, Scope, ExtId, Canon, UserId)
            end
    end.

%% A 幂等 / mobile_mismatch：比较基准=归一形（+86 规范形）；不改任何账号
%% mobile（冻结 2）。已绑定账号若 lifecycle 失效（非 Human/非启用）→
%% account_unavailable（F 态谓词与 claim guard 同款，从严）。
decide_claimed(Conn, Scope, ExtId, Canon, UserId) ->
    case user_repo:lookup_tx(Conn, id, UserId, <<"id,mobile,account_type,status">>) of
        {ok, User} ->
            LifecycleOk =
                (maps:get(<<"account_type">>, User, 0) =:= 0) andalso
                    (maps:get(<<"status">>, User, 0) =:= 1),
            case LifecycleOk of
                false ->
                    item_code(ExtId, <<"conflict">>, <<"account_unavailable">>);
                true ->
                    case normalize_to_canon(maps:get(<<"mobile">>, User, <<>>)) =:= Canon of
                        true ->
                            ok = project_pending(Conn, Scope, ExtId, UserId),
                            item_linked(ExtId, UserId, <<"claimed_existing">>);
                        false ->
                            item_code(ExtId, <<"conflict">>, <<"mobile_mismatch">>)
                    end
            end;
        {error, not_found} ->
            %% person 声称已绑定但 user 行已删（生命周期尾部）：干净拒绝
            item_code(ExtId, <<"conflict">>, <<"account_unavailable">>);
        {error, Reason} ->
            fail(Reason)
    end.

decide_unclaimed(Conn, Scope, ExtId, Canon, Bare, Person) ->
    case distinct_users_by_mobile(Conn, Scope, Canon, Bare) of
        ambiguous ->
            item_code(ExtId, <<"conflict">>, <<"mobile_ambiguous">>);
        unavailable ->
            item_code(ExtId, <<"conflict">>, <<"account_unavailable">>);
        taken_in_source ->
            item_code(ExtId, <<"conflict">>, <<"identity_taken_in_source">>);
        none ->
            create_and_claim(Conn, Scope, ExtId, Canon, Bare, Person);
        {one, UserId} ->
            %% C 态：不接管（冻结 2）。写/刷新 pending-link 配对行供员工本人
            %% 短信登录消费（D-17；配对本身零授权效力）。刷新语义=原地更新
            %% （续期+改 mobile/跨键重指），禁 DELETE+INSERT。
            write_link_item(Conn, Scope, ExtId, UserId, Canon)
    end.

write_pending_link(Conn, Scope, ExtId, UserId, Canon) ->
    {Kind, SourceId} = enterprise_source_scope:parts(Scope),
    case
        enterprise_directory_pending_link_repo:upsert_tx(
            Conn, Kind, SourceId, ExtId, UserId, Canon
        )
    of
        ok -> ok;
        {error, identity_conflict} = Error -> Error;
        {error, Reason} -> fail(Reason)
    end.

%% C 态配对写入的统一收尾：跨键歧义=逐人冲突，绝不静默改绑或让整批 500。
write_link_item(Conn, Scope, ExtId, UserId, Canon) ->
    case write_pending_link(Conn, Scope, ExtId, UserId, Canon) of
        ok -> item_link_required(ExtId, UserId);
        {error, identity_conflict} -> item_code(ExtId, <<"conflict">>, <<"identity_conflict">>)
    end.

%% 双形查重：+86 规范形优先、裸号形兜底；同账号双形命中只计一次。
distinct_users_by_mobile(Conn, Scope, Canon, Bare) ->
    Cols = <<"id,account_type,status">>,
    Hits =
        lists:usort(
            [Id || {ok, Id} <- [lookup_user_id(Conn, mobile, M, Cols) || M <- [Canon, Bare]]]
        ),
    case Hits of
        [] ->
            none;
        [UserId] ->
            case user_repo:lookup_tx(Conn, id, UserId, <<"id,account_type,status">>) of
                {ok, User} ->
                    case user_available(User) of
                        false -> unavailable;
                        true -> claimed_in_source(Conn, Scope, UserId)
                    end;
                _ ->
                    unavailable
            end;
        _ ->
            ambiguous
    end.

lookup_user_id(Conn, Field, Value, Cols) ->
    case user_repo:lookup_tx(Conn, Field, Value, Cols) of
        {ok, User} -> {ok, maps:get(<<"id">>, User)};
        _ -> skip
    end.

user_available(User) ->
    (maps:get(<<"account_type">>, User, 0) =:= 0) andalso
        (maps:get(<<"status">>, User, 1) =:= 1).

claimed_in_source(Conn, Scope, UserId) ->
    case user_claimed_in_source(Conn, Scope, UserId) of
        true -> taken_in_source;
        false -> {one, UserId}
    end.

user_claimed_in_source(Conn, Scope, UserId) ->
    case enterprise_source_person_repo:user_claimed_tx(Conn, Scope, UserId) of
        {ok, Bool} -> Bool;
        {error, Reason} -> fail(Reason)
    end.

%% B 态：建号（D-02）→ claim → 投影。account_ds:allocate 借独立连接
%% （OA register 同款前置分配；create_tx 在事务内复检约束）。
%%
%% P07 并发：不同 Idempotency-Key 的两批可并发开通同一手机号；user.uk_mobile
%% （00000001:2512）会让后提交者拿 23505。建号包在 SAVEPOINT 内——唯一冲突
%% 只回滚这条 INSERT（整批原子性不受影响），随后按并发赢家收敛：人已被同人
%% claim→A 幂等；仍未 claim→C 桥（写配对）；其余按 D-03 结局集。绝不 500、
%% 绝不建第二个账号。
create_and_claim(Conn, Scope, ExtId, Canon, Bare, Person) ->
    Account = account_ds:allocate(),
    ok = exec(Conn, <<"SAVEPOINT provision_create_user">>),
    case
        user_repo:create_tx(Conn, #{
            account => Account,
            nickname => maps:get(<<"display_name">>, Person, <<>>),
            mobile => Canon,
            password => elib_password:generate(random_token()),
            source => <<"directory_provision">>,
            reg_ip => <<>>,
            reg_cosv => <<"directory_provision">>
        })
    of
        {ok, Uid} ->
            ok = exec(Conn, <<"RELEASE SAVEPOINT provision_create_user">>),
            claim_and_project(Conn, Scope, ExtId, Uid, <<"created">>);
        {error, Reason} ->
            ok = exec(Conn, <<"ROLLBACK TO SAVEPOINT provision_create_user">>),
            case is_unique_violation(Reason) of
                true -> recover_create_race(Conn, Scope, ExtId, Canon, Bare);
                false -> fail(Reason)
            end
    end.

%% 同号并发竞态的收敛（无第二次建号尝试；仍无命中则整批失败）。
recover_create_race(Conn, Scope, ExtId, Canon, Bare) ->
    case distinct_users_by_mobile(Conn, Scope, Canon, Bare) of
        {one, Uid} ->
            case enterprise_source_person_repo:find_tx(Conn, Scope, ExtId) of
                {ok, #{<<"user_id">> := Uid}} ->
                    ok = project_pending(Conn, Scope, ExtId, Uid),
                    item_linked(ExtId, Uid, <<"claimed_existing">>);
                {ok, #{<<"user_id">> := null}} ->
                    write_link_item(Conn, Scope, ExtId, Uid, Canon);
                {ok, _} ->
                    item_code(ExtId, <<"conflict">>, <<"identity_conflict">>);
                {error, not_found} ->
                    item(ExtId, <<"not_synced">>);
                {error, Reason} ->
                    fail(Reason)
            end;
        ambiguous ->
            item_code(ExtId, <<"conflict">>, <<"mobile_ambiguous">>);
        unavailable ->
            item_code(ExtId, <<"conflict">>, <<"account_unavailable">>);
        taken_in_source ->
            item_code(ExtId, <<"conflict">>, <<"identity_taken_in_source">>);
        none ->
            fail(unique_race_unresolved)
    end.

exec(Conn, Sql) ->
    case elib_pg:execute(Conn, Sql, []) of
        {ok, _} -> ok;
        {error, Reason} -> fail(Reason)
    end.

is_unique_violation(#error{code = <<"23505">>}) -> true;
is_unique_violation(_) -> false.

%% claim → pending 投影收敛。claim_tx 的 identity_conflict 是 D-03 步骤 11
%% 兜底捕获（并发/账本竞态），不是判定分支。
claim_and_project(Conn, Scope, ExtId, UserId, Origin) ->
    case enterprise_source_person_repo:claim_tx(Conn, Scope, ExtId, UserId) of
        {ok, PersonClaimed} ->
            ok = project_pending(Conn, Scope, ExtId, PersonClaimed),
            item_linked(ExtId, UserId, Origin);
        {error, identity_conflict} ->
            item_code(ExtId, <<"conflict">>, <<"identity_conflict">>);
        {error, Reason} ->
            fail(Reason)
    end.

%%%===================================================================
%%% Internal — pending 投影收敛（复用 scope 通用 repo 原语；E2 已复核）
%%%===================================================================

project_pending(Conn, Scope, ExtId, UserId) when is_integer(UserId) ->
    project_pending(Conn, Scope, ExtId, #{<<"user_id">> => UserId});
project_pending(Conn, Scope, ExtId, Person) ->
    case enterprise_directory_source_repo:pending_projections_tx(Conn, Scope, ExtId) of
        {ok, Sources} ->
            lists:foreach(
                fun(Source) -> project_source(Conn, Scope, ExtId, Person, Source) end,
                Sources
            ),
            ok;
        {error, Reason} ->
            fail(Reason)
    end.

project_source(Conn, Scope, ExtId, Person, Source) ->
    OrgId = maps:get(<<"organization_id">>, Source),
    Managed = maps:get(<<"managed">>, Source, false),
    UserId = maps:get(<<"user_id">>, Person),
    DeptExtIds =
        case maps:get(<<"department_external_ids">>, Source, <<>>) of
            Bin when is_binary(Bin), Bin =/= <<>> -> jsone:decode(Bin);
            List when is_list(List) -> List;
            _ -> []
        end,
    %% 外部部门 id → 内部部门 id（与 sync parent/3 同款解析）。
    DeptIds = [resolve_department(Conn, Scope, OrgId, ExtDept) || ExtDept <- DeptExtIds],
    %% 回写用 payload Spec 由行重建（含/不含 role 的形态按存储 digest 选择，
    %% P06 前写入的行 digest 不含 role 键——见 membership_spec/1）。
    Spec = must(enterprise_directory_source_repo:membership_spec(Source)),
    %% Only a newly projected membership becomes managed. Preserve local membership ownership.
    ProjectedManaged =
        must(
            enterprise_directory_source_repo:project_member_tx(
                Conn,
                Scope,
                OrgId,
                UserId,
                <<"active">>,
                Managed,
                Source,
                maps:get(<<"role">>, Source, <<"member">>)
            )
        ),
    _ =
        must(
            enterprise_directory_source_repo:department_members_tx(
                Conn, Scope, OrgId, UserId, DeptIds
            )
        ),
    _ =
        must(
            enterprise_directory_source_repo:save_membership_tx(
                Conn, Scope, OrgId, ExtId, ProjectedManaged, UserId, Spec
            )
        ),
    _ =
        must(
            enterprise_directory_source_repo:save_offboarding_tx(
                Conn, Scope, OrgId, ExtId, null
            )
        ),
    ok.

resolve_department(_Conn, _Scope, _OrgId, null) ->
    null;
resolve_department(Conn, Scope, OrgId, ExternalId) ->
    Source =
        must(enterprise_directory_source_repo:department_tx(Conn, Scope, OrgId, ExternalId)),
    DeptId = maps:get(<<"department_id">>, Source),
    case must(organization_department_pg:fetch_department_tx(Conn, OrgId, DeptId)) of
        #{status := active} -> DeptId;
        _ -> fail(department_archived)
    end.

%%%===================================================================
%%% Internal — 手机号归一（D-06）
%%%===================================================================

-spec normalize_mobile(term()) -> invalid | {binary(), binary()}.
normalize_mobile(Mobile) when is_binary(Mobile) ->
    case canon_form(Mobile) of
        invalid -> invalid;
        Canon -> {Canon, bare_form(Canon)}
    end;
normalize_mobile(_) ->
    invalid.

-spec normalize_to_canon(term()) -> binary() | invalid.
normalize_to_canon(Mobile) when is_binary(Mobile) ->
    canon_form(Mobile);
normalize_to_canon(_) ->
    invalid.

%% 规范形=+86+11 位大陆号。裸 1[0-9]{10} 与 +86 前缀两形之外一律 invalid。
%% 调用面（normalize_to_canon/1）已保证入参是 binary，故不设不可达的兜底分支。
-spec canon_form(binary()) -> binary() | invalid.
canon_form(M) ->
    case is_cn_mobile(M) of
        true ->
            <<"+86", M/binary>>;
        false ->
            case M of
                <<"+86", Rest/binary>> ->
                    case is_cn_mobile(Rest) of
                        true -> M;
                        false -> invalid
                    end;
                _ ->
                    invalid
            end
    end.

-spec is_cn_mobile(term()) -> boolean().
is_cn_mobile(B) when is_binary(B), byte_size(B) =:= 11 ->
    [H | T] = binary_to_list(B),
    H >= $1 andalso H =< $9 andalso lists:all(fun(C) -> C >= $0 andalso C =< $9 end, T);
is_cn_mobile(_) ->
    false.

bare_form(<<"+86", Rest/binary>>) ->
    Rest.

random_token() ->
    crypto:strong_rand_bytes(24).

%%%===================================================================
%%% Internal — 小件
%%%===================================================================

item(ExtId, Status) ->
    #{<<"external_user_id">> => ExtId, <<"status">> => Status}.

item_code(ExtId, Status, Code) ->
    #{<<"external_user_id">> => ExtId, <<"status">> => Status, <<"code">> => Code}.

item_linked(ExtId, UserId, Origin) ->
    #{
        <<"external_user_id">> => ExtId,
        <<"status">> => <<"linked">>,
        <<"user_id">> => UserId,
        <<"outcome">> => Origin
    }.

item_link_required(ExtId, UserId) ->
    #{
        <<"external_user_id">> => ExtId,
        <<"status">> => <<"link_required">>,
        <<"user_id">> => UserId
    }.

keys(Map, Keys) ->
    true = is_map(Map) andalso lists:sort(maps:keys(Map)) =:= lists:sort(Keys).

person_keys(P) ->
    keys(P, [<<"external_user_id">>, <<"mobile">>]),
    ExtId = maps:get(<<"external_user_id">>, P),
    true = valid_external_id(ExtId),
    true = is_binary(maps:get(<<"mobile">>, P)),
    ok.

%% external_user_id：1..256 字节、合法 UTF-8、无 NUL（PG text 不接受 NUL；
%% 否则驱动错误会以 500 + 异常日志参数形式冒泡，且结局集应逐人可判）。
valid_external_id(Id) ->
    is_binary(Id) andalso byte_size(Id) > 0 andalso byte_size(Id) =< 256 andalso
        binary:match(Id, <<0>>) =:= nomatch andalso
        unicode:characters_to_binary(Id, utf8, utf8) =:= Id.

must(ok) -> ok;
must({ok, Value}) -> Value;
must({error, Reason}) -> fail(Reason).
-spec fail(term()) -> no_return().
fail(Reason) -> elib_pg:abort({abort_tx, Reason}).
