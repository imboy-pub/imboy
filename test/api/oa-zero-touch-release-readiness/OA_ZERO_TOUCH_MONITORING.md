# OA Zero-Touch 部署侧监控告警（P03 · Final-Closeout）

- RUN：`IMBOY-OA-ZERO-TOUCH-FINAL-CLOSEOUT`
- 日期：2026-12-09（UTC+8）
- **部署状态：NOT_DEPLOYED**。本文件 + 仓库内规则 = 可安装的交付物；
  **生产 Prometheus/Loki 尚未加载本组规则**——不能把「应用产生日志/计数器」
  等同于「告警已部署」。安装动作属生产部署阶段。

---

## 1. 事件源与通道

| 通道 | 载体 | 状态 |
|---|---|---|
| 结构化日志 | `enterprise_security_alert` 事件（logger WARN） | 应用已产生（main） |
| Prometheus 计数器 | `/metrics` 暴露 `enterprise_alert_*_total` / `enterprise_int57_*_total`（无标签，零基数风险） | 应用已暴露（本 RUN 接线） |
| Prometheus 告警规则 | `deploy/prometheus/rules/imboy-alerts.yml` 组 20 `imboy.enterprise_security`（7 条） | **仓库内已配，生产未挂载** |
| promtool 单测 | `deploy/prometheus/rules/imboy-alerts-test.yml` 用例 20/21 | `promtool test rules` SUCCESS |
| Loki LogQL | §4 模板（可选，供已部署 Loki 的环境） | 模板，未部署 |

事件清单（应用侧 → 计数器）：

| 日志事件 | 计数器 | 触发条件 |
|---|---|---|
| `int02_mapping_burst` | `enterprise_alert_int02_mapping_burst_total` | 同源 5min 映射 ≥ `enterprise_int02_burst_threshold`（默认 50，节点本地 ETS） |
| `existing_account_admin_granted` | `enterprise_alert_existing_account_admin_granted_total` | 存量账号（`source != directory_provision`）被 OA 授 admin |
| `mapping_then_escalation` | `enterprise_alert_mapping_then_escalation_total` | 上述提权发生在最近 10 分钟映射之后 |
| `admin_approval_required` | `enterprise_alert_admin_approval_required_total` | 可选策略 C 拦截存量 admin（默认关闭） |
| `int57_link_required_burst` | `enterprise_alert_int57_link_required_burst_total` | 同 (system,org) 5min `link_required` ≥ `enterprise_int57_probe_threshold`（默认 50） |
| `int57_mobile_ambiguous_burst` | `enterprise_alert_int57_mobile_ambiguous_burst_total` | 同 (system,org) 5min `mobile_ambiguous` 超同阈值 |

另有持续量计数器 `enterprise_int57_link_required_total` / `enterprise_int57_mobile_ambiguous_total`
（逐批累计，不经阈值）。

**隐私边界**：所有事件与计数器**不含手机号、验证码、Access Key/Secret**；
仅含 organization_id / source_kind / source_id / user_id（SEC-10 拍板保留面）/
outcome / window / count。

---

## 2. 告警规则（已在仓库：`deploy/prometheus/rules/imboy-alerts.yml` 组 20）

| 告警 | 表达式（窗口） | 阈值 | 级别 | 恢复条件 |
|---|---|---|---|---|
| `ImBoyEntInt02MappingBurst` | `increase(enterprise_alert_int02_mapping_burst_total[10m])` | >0 | warning | 10min 窗口无新事件自动 RESOLVED |
| `ImBoyEntExistingAdminGranted` | 同型 `[10m]` | >0 | warning | 同上 |
| `ImBoyEntMappingThenEscalation` | 同型 `[10m]` | >0 | **critical** | 自动 RESOLVED；**处置期间以人工关闭为准** |
| `ImBoyEntAdminApprovalRequired` | 同型 `[10m]` | >0 | info | 同上 |
| `ImBoyEntInt57LinkRequiredBurst` | 同型 `[10m]` | >0 | warning | 同上 |
| `ImBoyEntInt57MobileAmbiguousBurst` | 同型 `[10m]` | >0 | warning | 同上 |
| `ImBoyEntInt57SustainedLinkRequired` | `increase(enterprise_int57_link_required_total[30m])` | >500 | warning | 30min 累计回落 ≤500 自动 RESOLVED |

设计说明：
- 事件类告警窗口 10min > 事件源窗口 5min——保证每次越限至少被一个抓取周期
  （15s scrape × 30s eval）覆盖，不漏数；
- `SustainedLinkRequired`（500/30min ≈ 5 个满批纯 C 态）抓「低于爆发阈值但
  持续高频」的慢探测，是 burst 规则的兜底；
- 组评估间隔 30s（组 1 的 15s 与事件时效之间取平衡）。

### 2.1 安装步骤（生产部署阶段执行）

1. 确认 prometheus.yml `rule_files` 含 `/etc/prometheus/rules/imboy-alerts.yml`
   （`deploy/prometheus/prometheus.yml` 默认已含）；
2. 挂载新规则文件并 reload：`promtool check rules ... && kill -HUP <pid>`（或容器 restart）；
3. 验证：`/api/v1/rules` 中出现 `imboy.enterprise_security` 组 7 条；
4. 联通性冒烟：在测试环境触发一次 INT-57 探测爆发，确认告警 fire→通知渠道；
5. 通知路由按现有 Alertmanager 分级（critical→即时群/电话，warning→群，info→工单）；
   本仓不包含 Alertmanager 配置（沿用部署既有路由）。

---

## 3. 多节点口径（如实声明）

- 计数器为**节点本地**（elib_metric ETS）；Prometheus 按实例抓取；
- 单实例规则：爆发事件本身就是「按源超限」的压缩信号，任一节点越限即告警；
- 全局持续量：`sum(increase(enterprise_int57_link_required_total{job="imboy_backend"}[30m]))`
  （Grafana 面板用；规则保持 per-instance 以精确定位节点）；
- 限流同为节点本地（详见 `INT57_ABUSE_PROTECTION_AUDIT.md` §2.6），
  全局精确限额属架构决策，未在本轮改动。

---

## 4. Loki LogQL 模板（可选；供已部署 Loki 的环境）

> 模板按实际 label（`app`/`job`/`container`）调整；**未经部署验证**，
> 仅为不愿用 Prometheus 计数器的环境提供的等价路径。

```logql
# INT-02 映射爆发（Warning）
{app="imboy"} |= "enterprise_security_alert" |= "int02_mapping_burst"

# 存量账号 admin 提权（Warning）
{app="imboy"} |= "enterprise_security_alert" |= "existing_account_admin_granted"

# 映射后提权链（Critical）
{app="imboy"} |= "enterprise_security_alert" |= "mapping_then_escalation"

# 可选 C 拦截（Info）
{app="imboy"} |= "enterprise_security_alert" |= "admin_approval_required"

# INT-57 手机号探测爆发（Warning；不含手机号——事件载荷只有 org/source/outcome/count）
{app="imboy"} |~ "int57_(link_required|mobile_ambiguous)_burst"
```

Loki ruler 告警建议：5m 窗口、任一出现即 fire（与 Prometheus 规则同语义）、
Critical 级别对齐 §2 表。

---

## 5. 部署检查单（生产阶段勾选）

| # | 项 | 状态 |
|---|---|---|
| M1 | 组 20 规则挂载 + promtool 校验通过 | ☐（仓库内已完成 promtool check/test） |
| M2 | `/api/v1/rules` 出现 7 条规则 | ☐ |
| M3 | 测试环境触发一腿 INT-57 爆发 → 告警可达通知渠道 | ☐ |
| M4 | Alertmanager 路由分级确认（critical/warning/info） | ☐ |
| M5 | `enterprise_int02_burst_threshold` / `enterprise_int57_probe_threshold` 生产取值拍板（默认均 50） | ☐ |
| M6 | Grafana 面板（可选）：`enterprise_int57_*_total` 增速图 | ☐ |

在 M1-M4 完成前，本监控面状态为 **CONFIGURED_NOT_DEPLOYED**。
