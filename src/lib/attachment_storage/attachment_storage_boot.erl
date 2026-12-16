-module(attachment_storage_boot).
-moduledoc """
附件存储注册表的启动期校验（IMBOY-PG30 拆分，2026-12-16，自 imboy_app 迁出）。

prod 2026-10-20 事故加固：roots 为空在 strict（生产）环境拒启、garage 根
endpoint 必须与 {imboy, garage} 一致、disk driver 永久拒绝（V3-20 退役）、
namespace contract 可执行性校验，通过时打印无凭据的生效 registry 摘要。
""".

-export([validate_attachment_registry/0]).

%% 附件存储注册表启动校验（prod 2026-10-20 事故加固）：
%%   1. roots 为空 —— strict（生产）环境拒启：空 registry 意味着所有新上传
%%      被拒（503 upload_root_unavailable），该故障此前仅打日志、静默上线，
%%      直到用户上传失败才暴露。显式豁免：{imboy, attachment_registry_optional,
%%      true}（确无附件需求的部署）。dev/test 维持告警不阻断（F13 原义）。
%%   2. roots 非空但 garage 根 endpoint 与 {imboy, garage} 不一致 —— strict
%%      拒启：运行时冻结校验（attachment_storage snapshot）本就强制一致，
%%      不一致的 registry 等价于「历史附件全部 location_changed + 新上传
%%      选根失败」，必须在启动时暴露而非运行期逐请求失败。
%%   3. 校验通过时打印生效 registry 摘要（无凭据，可安全输出）：运维
%%      「一眼可见」最终生效的根/桶配置。
-spec validate_attachment_registry() -> ok.
validate_attachment_registry() ->
    Registry = attachment_storage:registry(),
    Roots = maps:get(roots, Registry, #{}),
    Strict = imboy_secret_policy:is_strict_env(imboy_secret_policy:runtime_env()),
    %% V3-20 退役：disk driver 已删除——任何显式 disk root 配置一律拒绝启动
    %% （不区分 strict/non-strict：disk 根在 S3-only 合同下永远不可执行）。
    DiskRoots = [Id || {Id, R} <- maps:to_list(Roots), maps:get(driver, R, <<>>) =:= <<"disk">>],
    case DiskRoots of
        [] -> ok;
        [_ | _] -> erlang:error({disk_driver_retired, DiskRoots})
    end,
    case map_size(Roots) =:= 0 of
        true ->
            Msg =
                "[imboy] attachment_storage_registry has no roots: every new upload "
                "will be rejected with 503 upload_root_unavailable. Register roots "
                "via IMBOY_ATTACHMENT_REGISTRY (JSON env var, survives releases) or "
                "sys.config (see config/sys.config.example) or set "
                "IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true for the single-Garage "
                "container deployment.",
            strict_or_warn(Strict, Msg, [], attachment_registry_empty);
        false ->
            ok = validate_registry_endpoint_consistency(Roots, Strict),
            ok = validate_registry_executable(Roots, Strict),
            log_registry_summary(Registry),
            ok
    end.

%% namespace_contract：alias 归 canonical、同一物理 locator 只有一个锁域、
%% driver 必须已实现。未证明分离的 registry 不能进入可执行状态（strict 拒启，
%% 非 strict 记录原因并让新上传按既有 fail-closed 路径拒绝）。
validate_registry_executable(_Roots, Strict) ->
    case attachment_storage:validate_registry() of
        ok ->
            ok;
        {error, empty_roots} ->
            ok;
        {error, Reason} ->
            strict_or_warn(
                Strict,
                "attachment_storage_registry is not executable (~p): a namespace/"
                "alias is declared twice, two roots share one physical locator, a "
                "root is incomplete or its driver is not implemented.",
                [Reason],
                {attachment_registry_not_executable, Reason}
            )
    end.

%% 显式豁免：确无附件需求的部署（attachment_registry_optional=true）空根可启动。
strict_or_warn(Strict, Msg, Args, Reason) ->
    Optional = application:get_env(imboy, attachment_registry_optional, false),
    strict_or_warn(Strict, Optional, Msg, Args, Reason).

strict_or_warn(true, true = _OptionalExplicit, Msg, Args, _Reason) ->
    logger:warning(
        "[imboy] optional attachment registry: " ++ Msg ++
            " (deployment "
            "explicitly opted out via attachment_registry_optional=true)",
        Args
    ),
    ok;
strict_or_warn(true, false, Msg, Args, Reason) ->
    logger:error("[imboy] " ++ Msg ++ " Refusing to start (strict env).", Args),
    erlang:error(Reason);
strict_or_warn(false, _Optional, Msg, Args, _Reason) ->
    logger:error("[imboy] " ++ Msg, Args),
    ok.

%% garage 根 endpoint 必须等于 {imboy, garage}.endpoint：与运行时
%% attachment_storage:snapshot 的冻结校验同口径（多 Garage 各自凭据的
%% 形态当前实现不支持，所有 garage 根共享全局 endpoint/凭据）。
validate_registry_endpoint_consistency(Roots, Strict) ->
    GarageEp = maps:get(endpoint, application:get_env(imboy, garage, #{}), undefined),
    Mismatched = [
        Id
     || {Id, R} <- maps:to_list(Roots),
        maps:get(driver, R, undefined) =:= <<"garage">>,
        maps:get(endpoint, R, undefined) =/= GarageEp
    ],
    case Mismatched of
        [] ->
            ok;
        _ ->
            strict_or_warn(
                Strict,
                "attachment_storage_registry garage roots ~p have endpoints that "
                "differ from {imboy, garage} endpoint (~p): historical attachments "
                "will fail with location_changed and new uploads cannot select a "
                "root. Registry and garage config must declare the same endpoint.",
                [Mismatched, GarageEp],
                {attachment_registry_endpoint_mismatch, Mismatched}
            )
    end.

log_registry_summary(Registry) ->
    Roots = maps:get(roots, Registry, #{}),
    RootLines = [
        {Id, maps:get(namespace, R, <<>>), maps:get(container, R, <<>>)}
     || {Id, R} <- maps:to_list(Roots)
    ],
    NS = maps:size(maps:get(upload_namespaces, Registry, #{})),
    logger:info(
        "[imboy] attachment_storage_registry active: version=~p roots=~p "
        "upload_namespaces=~p (env IMBOY_ATTACHMENT_REGISTRY > sys.config > "
        "FROM_GARAGE derive)",
        [maps:get(version, Registry, undefined), RootLines, NS]
    ).
