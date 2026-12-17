#!/usr/bin/env bash
# 生产配置键预检（2026-09-23 附件/客服上线连环 4xx 的根治）：
# 「新代码读新配置键 → 逐机 sys.pro.config 缺键 → fail-closed 线上 4xx/5xx」
# 的模式当日连踩三次（cs_widget_subject_key / eb_enterprise_keyring /
# cors_widget_origins）。本检查在 backend 蓝绿部署前置跑一次：远端配置
# 真源（overlay 输入）必须含全部必需键且值非空，缺失即拒绝部署。
#
# 由 imboy-deploy.sh source 后调用：check_prod_config SSH_OPTS "$SERVER_USER@$SERVER_HOST" "$SERVER_PORT"
# （依赖宿主的 ok/fail 与 SSH_OPTS 数组、SSH ControlMaster 免密通道。）
#
# 维护纪律：后端新增「无合理默认值、缺配即 fail-closed」的配置键时，
# 同步在 REQUIRED_KEYS（sys.config 层）或 REQUIRED_ENV_VARS（OS env 层）
# 追加；只新增键不更新清单 = 本检查形同虚设。
#
# 2026-10-22 alpha.83 教训：attachment registry 随「配置搬家」迁入
# /usr/local/imboy-prod.env（OS env 层），sys.config 层清单看不到它，
# 预检放行后新节点以 attachment_registry_empty 拒启，40s healthz 失败。
#
# 2026-12-14 alpha.86 停机教训：#145 清理后 Journal 随 backend 无条件启动，
# 服务器 sys.pro.config 缺 {imboy_journal, ...} 块，新节点以
# journal_data_dir_must_be_absolute 拒启。该块不属于 {imboy, Env}，本预检当时
# 看不到它；离线升级放行后先停旧节点、跑迁移，才第一次启动候选，且不回退。
# 启动级硬性形状（Journal 块等）的判定只保留一份实现：
# release/validate_boot_config.escript——这里对配置真源跑一遍，
# blue_green_deploy.sh 在启动候选之前对最终 sys.config 再跑一遍。

# 必需键（imboy app env；值非空才放行）：
#   * cs_widget_subject_key   挂件匿名访客 HMAC 材料（缺→bootstrap 422）
#   * eb_enterprise_keyring   企业信封加密密钥环（缺→建 contact 500 missing_key）
#   * cors_widget_origins     挂件面 CORS origin 名单（缺→跨域上传/调用 403）
REQUIRED_KEYS=(cs_widget_subject_key eb_enterprise_keyring cors_widget_origins)

# 必需 OS env 变量（环境层配置文件，start_imboy_prod 与蓝绿部署共同 source）：
#   * IMBOY_ATTACHMENT_REGISTRY 附件存储 roots（缺→strict 启动拒启 attachment_registry_empty）
REQUIRED_ENV_VARS=(IMBOY_ATTACHMENT_REGISTRY)

check_prod_config() {
  local host="$1" port="$2"
  local remote_escript="/tmp/imboy-config-key-guard.escript.$$"
  local erl="escript"
  JOURNAL_MEMBER_NODE=""
  # overlay 真源：blue_green_deploy.sh 以 $DEPLOY_PROJECT_DIR/config/sys.pro.config
  # 覆盖 release 的 sys.config，预检必须查同一份文件（默认值与该脚本一致）。
  local conf="${DEPLOY_PROJECT_DIR:-/www/wwwroot/imboy-api}/config/sys.pro.config"
  local guard="$SCRIPT_DIR/release/validate_boot_config.escript"
  # DEPLOY_JOURNAL_DATA_DIR 指定后按「真源 + 该目录」判定（守卫只在内存里写入，不落盘）：
  # 候选 release 的最终 sys.config 正是这样来的。值会拼进远端命令，先验安全字符。
  local -a apply_args=()
  if [[ -n "${DEPLOY_JOURNAL_DATA_DIR:-}" ]]; then
    [[ "$DEPLOY_JOURNAL_DATA_DIR" =~ ^/[A-Za-z0-9._/@+-]+$ && "$DEPLOY_JOURNAL_DATA_DIR" != *..* ]] \
      || fail "DEPLOY_JOURNAL_DATA_DIR 不安全 / unsafe journal data dir"
    apply_args=(--journal-data-dir "$DEPLOY_JOURNAL_DATA_DIR")
  fi
  local -a probe_args=()
  if [[ "${PROBE_JOURNAL_MEMBER:-0}" == 1 ]]; then
    # 只读探测 Journal 落盘成员节点名：用一个固定哨兵节点名触发
    # journal_member_node_mismatch 判定行，从 persisted 字段取得合法候选节点名。
    probe_args=(--node-name "imboy-probe@127.0.0.1")
  fi
  local out out_rc=0
  [[ "$conf" =~ ^/[a-zA-Z0-9._/-]+$ && "$conf" != *..* ]] \
    || fail "sys.pro.config 路径不安全 / unsafe config path: $conf"
  [[ -f "$guard" ]] || fail "缺少启动级配置守卫 $guard"

  # 远端只回传判定行：守卫意外崩溃时的报告可能带配置项，不得进入部署日志。
  # SSH_OPTS 里的 -p（ssh 端口）对 scp 必须是大写 -P：数组展开时替换
  out="$(scp -P "$port" "${SSH_OPTS[@]/-p/-P}" -q "$guard" "$host:$remote_escript" \
    && ssh -p "$port" "${SSH_OPTS[@]}" "$host" \
      "if [ -x '$erl' ]; then E='$erl'; else E=\$(command -v escript || true); fi; \
       [ -n \"\$E\" ] || { echo GUARD_NO_ESCRIPT; exit 9; }; \
       \"\$E\" '$remote_escript' '$conf' ${REQUIRED_KEYS[*]} ${apply_args[*]+"${apply_args[*]}"} ${probe_args[*]+"${probe_args[*]}"} 2>&1 \
         | grep -E '^(CONFIG_KEYS_|BOOT_CONFIG=|journal_data_dir=|JOURNAL_STORE=|GUARD_)'")" || out_rc=$?
  if [ "$out_rc" -ne 0 ]; then
    fail "生产配置键预检执行失败（SSH/远端 escript 异常）——请人工核对 $host:$conf"
  fi
  ssh -p "$port" "${SSH_OPTS[@]}" "$host" "rm -f '$remote_escript'" 2>/dev/null || true
  check_prod_config_verdicts "$host" "$port" "$conf" "$out"
}

# 解析守卫回传的判定行：缺行即异常（fail-closed），不得把「没有判定」当作通过。
check_prod_config_verdicts() {
  local host="$1" port="$2" conf="$3" out="$4"
  local keys_verdict boot_verdict
  # grep 无匹配即返回非 0：宿主开着 errexit/pipefail，须显式吞掉，交给下方判定。
  keys_verdict="$(printf '%s\n' "$out" | grep -E '^CONFIG_KEYS_' | head -n 1 || true)"
  boot_verdict="$(printf '%s\n' "$out" | grep -E '^BOOT_CONFIG=' | head -n 1 || true)"
  case "$keys_verdict" in
    CONFIG_KEYS_OK) ;;
    CONFIG_KEYS_FAIL*)
      fail "生产配置缺必需键: $keys_verdict
  修复：编辑 $host:$conf 的 {imboy, [...]} 块补齐缺失键
  （形状/secret 文件变体见 config/sys.config.example 对应注释），
  并同步到当前 release 的 releases/<vsn>/sys.config 后重启节点。"
      ;;
    *)
      fail "生产配置键预检输出异常: ${out:-无判定输出}
  守卫应输出 CONFIG_KEYS_* 判定行；请人工核对 $host:$conf"
      ;;
  esac
  case "$boot_verdict" in
    BOOT_CONFIG=PASS*)
      JOURNAL_MEMBER_NODE="$(printf '%s\n' "$out" | sed -nE 's/^JOURNAL_STORE=BOUND node=(.*)$/\1/p' | head -n 1)"
      check_prod_env_layer "$host" "$port"
      ok "生产配置键预检通过（sys.config ${#REQUIRED_KEYS[@]} 键 + $(journal_source_note) + env 层 ${#REQUIRED_ENV_VARS[@]} 变量齐全非空）"
      ;;
    BOOT_CONFIG=FAIL*journal_rekey_txn_incomplete*)
      # api/all 的探测预检（PROBE_JOURNAL_MEMBER=1）遇到未完成重签事务：预检拿到
      # 落盘成员之前必须先放行信号给决策块（TXN_INCOMPLETE_RETRY），由决策块按
      # 事务标记/显式名决定候选并强制离线时序；无标记且无显式名的自动名续跑由
      # 决策块 fail-closed 拒绝。同命令重试（初始运行内部强制离线、重试不带
      # --offline）也必须能走到决策块，故不再在此要求 --offline/显式名。
      if [[ "${PROBE_JOURNAL_MEMBER:-0}" == "1" ]]; then
        # 信号变量：imboy-deploy.sh source 本文件后读取，据此把重签事务未收敛的
        # 续跑强制进离线时序（启动前守卫核对清单目标后 resume）。
        # shellcheck disable=SC2034
        TXN_INCOMPLETE_RETRY=1
        check_prod_env_layer "$host" "$port"
        ok "生产配置键预检通过（sys.config ${#REQUIRED_KEYS[@]} 键 + env 层 ${#REQUIRED_ENV_VARS[@]} 变量齐全非空；重签事务未收敛，同一候选续跑将在启动前守卫处核对清单目标后 resume）"
      else
        fail "生产配置不满足启动级要求: $boot_verdict
  修复：$(journal_fail_hint "$boot_verdict")。"
      fi
      ;;
    BOOT_CONFIG=FAIL*journal_member_node_mismatch*)
      # 探测模式：Journal 数据目录已有落盘成员，节点名取自落盘身份而不是配置。
      if [[ "${PROBE_JOURNAL_MEMBER:-0}" != 1 ]]; then
        fail "生产配置不满足启动级要求: $boot_verdict
  修复：$(journal_fail_hint "$boot_verdict")。
  编辑 $host:$conf 后重试。缺配会在新节点 boot 时 fail-fast 拒启；api --offline 维护升级
  在停旧节点、迁移之后才启动候选，届时不会自动回退。"
      fi
      JOURNAL_MEMBER_NODE="$(printf '%s\n' "$boot_verdict" \
        | sed -nE 's/.*persisted ([^ ]+) candidate [^ ]+.*/\1/p' | head -n 1)"
      [[ -n "$JOURNAL_MEMBER_NODE" ]] \
        || fail "无法从守卫判定行解析 Journal 落盘成员节点名: $boot_verdict"
      check_prod_env_layer "$host" "$port"
      ok "生产配置键预检通过（sys.config ${#REQUIRED_KEYS[@]} 键 + $(journal_source_note) + env 层 ${#REQUIRED_ENV_VARS[@]} 变量齐全非空；Journal 落盘成员 $JOURNAL_MEMBER_NODE）"
      ;;
    BOOT_CONFIG=FAIL*)
      fail "生产配置不满足启动级要求: $boot_verdict
  修复：$(journal_fail_hint "$boot_verdict")。
  编辑 $host:$conf 后重试。缺配会在新节点 boot 时 fail-fast 拒启；api --offline 维护升级
  在停旧节点、迁移之后才启动候选，届时不会自动回退。"
      ;;
    *)
      fail "启动级配置预检输出异常: ${out:-无判定输出}
  守卫应输出 BOOT_CONFIG=PASS/FAIL 判定行；请人工核对 $host:$conf 的 {imboy_journal, [...]} 块"
      ;;
  esac
}

# Journal 启动块的来源：留空 = 服务器 sys.pro.config 真源；指定 = 发布时写进候选 release。
journal_source_note() {
  if [[ -n "${DEPLOY_JOURNAL_DATA_DIR:-}" ]]; then
    printf '%s' "Journal 启动块，data_dir 按 DEPLOY_JOURNAL_DATA_DIR=$DEPLOY_JOURNAL_DATA_DIR 写入候选 release"
  else
    printf '%s' "Journal 启动块"
  fi
}

# 按守卫的失败原因给出对应的修复动作。
journal_fail_hint() {
  case "$1" in
    *journal_block_missing*)
      printf '%s' "缺整个 {imboy_journal, [...]} 块——在文件末尾 ]. 之前追加 config/sys.config.example 的同名段，或在 .env.deploy 设 DEPLOY_JOURNAL_DATA_DIR=/var/lib/imboy/journal 由发布自动补齐" ;;
    *journal_data_dir_*)
      printf '%s' "{imboy_journal, data_dir} 必须是规范的绝对路径，位于独立持久化磁盘/卷（不放 release 目录内）" ;;
    *journal_consumer_not_required*|*journal_required_consumers_*)
      printf '%s' "{imboy_journal, required_consumers} 必须包含 backend 消费者 postgres-projector-v1（库缺省 pg_projector 不等于它）" ;;
    *journal_lease_tenant_missing*)
      printf '%s' "{imboy, [...]} 缺 Journal 租户绑定 {journal_lease_tenant, {dedicated, <<\"部署标识\">>}}（约 50 个模块的必需键，无代码缺省；实例独占绑定一个租户时设）——在服务器 config/sys.pro.config 的 {imboy, [...]} 里补上该键" ;;
    *journal_lease_tenant_*)
      printf '%s' "{imboy, journal_lease_tenant} 必须是 {dedicated, <<\"...\">>}（1..128 字节的 binary）；已绑定的租户不会被发布改写" ;;
    *projector_callback_missing*)
      printf '%s' "{imboy, [...]} 缺 Journal projector 回调 {projector_callback, msg_journal_c2c_projector_callback}（代码无缺省），或在 .env.deploy 设 DEPLOY_JOURNAL_DATA_DIR 由发布自动补齐" ;;
    *projector_*)
      printf '%s' "按 msg_journal_projector:validate_config/0 核对 {imboy, [...]} 的 projector_* 键（回调须为 msg_journal_c2c_projector_callback，数值键须为正整数）" ;;
    *journal_rekey_txn_incomplete*)
      printf '%s' "Journal 数据目录存在未完成的重签事务（rekey-txn 残留）。用同一候选重试 api --offline，
  发布链会自动 resume 后重跑守卫；遗留事务目标名不是本候选时，先按部署手册「重签中断」
  人工核查 <journal_dir>/rekey-txn/。未完成事务下启动路径一律拒绝" ;;
    *journal_rekey_length_mismatch*)
      printf '%s' "候选节点名与落盘成员长度不同且目录含 RASN .dat 文件（原地重签需重写文件体，拒绝）。
  改用与落盘成员等长的 DEPLOY_NODE_NAME，或按 Journal 运维流程迁移数据目录" ;;
    *journal_machine_version_release_*|*journal_machine_version_override_*)
      printf '%s' "候选 release 的 Journal 机器版本无法确定或与 --release-machine-version 声明值不一致；
  重建/重装携带有效 imboy_journal_wal_machine.beam 的候选 release，禁止伪报版本号绕过守卫" ;;
    *journal_machine_version_ahead_of_release*)
      printf '%s' "落盘 Journal 有效机器版本高于候选 release 机器版本；升级须用 >= 落盘版本的候选 release，
  回滚须走升级前备份恢复（rollback 校验 .preupgrade-* 清单后还原），禁止删除/改名数据目录" ;;
    *journal_machine_version_on_disk_*|*journal_storage_format_*)
      printf '%s' "已有 Journal 落盘成员但机器版本/持久化格式无法确定（unknown/none 或格式标记缺失/非法），
  无法证明与候选兼容；保留现场，按部署手册「Journal 数据目录与节点名 / 机器版本只升不降」核查" ;;
    *)
      printf '%s' "按 config/sys.config.example 的 {imboy_journal, [...]} 段核对" ;;
  esac
}

# 环境层配置（/usr/local/imboy-prod.env）：start_imboy_prod 与蓝绿部署
# 拉起节点前共同 source 的 OS env 真源。文件缺失或必需变量为空值
# 都会在切流前/启动时 fail-closed，这里前置到部署最早阶段拒绝。
check_prod_env_layer() {
  local host="$1" port="$2"
  local env_file="${IMBOY_DEPLOY_PROD_ENV_FILE:-/usr/local/imboy-prod.env}"
  if [[ ! "$env_file" =~ ^/[a-zA-Z0-9._/-]+$ || "$env_file" == *..* ]]; then
    fail "环境层配置文件路径非法 / unsafe env file path: $env_file"
  fi
  local out
  out="$(ssh -p "$port" "${SSH_OPTS[@]}" "$host" "
    if [ ! -f '$env_file' ]; then echo '__ENV_FILE_MISSING__'; exit 0; fi
    for v in ${REQUIRED_ENV_VARS[*]}; do
      grep -Eq \"^[[:space:]]*(export[[:space:]]+)?\${v}=[^[:space:]]+\" '$env_file' || echo \"\$v\"
    done
  " 2>/dev/null || true)"
  case "$out" in
    '')
      return 0
      ;;
    *__ENV_FILE_MISSING__*)
      fail "环境层配置文件缺失: $host:$env_file
  start_imboy_prod 与蓝绿部署启动节点前都会 source 它；新代码 strict 启动
  校验依赖其中的必需变量（${REQUIRED_ENV_VARS[*]}），缺失会拒启。"
      ;;
    *)
      fail "环境层配置缺必需变量: $host:$env_file 缺 $out
  修复：编辑 $env_file 补齐非空赋值（参考 config/sys.config.example
  对应注释），无需改动 release。"
      ;;
  esac
}
