# 金额单位统一为分 —— DB 精度迁移方案（G-C09 设计稿，本轮不动库）

> 状态：设计稿（2026-12-08，六车道收口时产出）。实施另行立项。
> 背景：复审 G-B02/G-C09 确认金额单位在三条支付链上分裂，wallet×billing 组合曾存在 100 倍错账风险
> （G-B02 已用「wallet 拒无 uid」防御封死该组合，见 gap-register.md）。

## 1. 现状单位盘点（2026-12-08 实测锚点）

| 面 | 单位 | 锚点 | 备注 |
|---|---|---|---|
| billing（订阅/账单） | **分**（bigint） | billing_logic.erl:11 头注「金额单位全程分」；:96 price(分) | 已是目标单位 |
| wallet 网关入口 | **元** → ×100 转分 | payment_wallet_gateway.erl yuan_to_fen/1（「元→分安全换算」） | 入口元、内部分 |
| channel_order.amount | **元** | channel_logic_order.erl:571（admin FE 探端点实证，展示禁 fenToYuan） | 待迁移主体 |
| recharge 充值单 | **元**（validate_amount 客户面向） | recharge_logic.erl validate_amount | 待迁移主体 |
| 回调链 amount | 分（网关侧） | payment_callback_logic yuan_to_fen/1 导出、credit 链 amount | 已是分 |

分裂后果：同屏展示需逐面判断单位；billing×wallet 组合若不设防即 100 倍错账（已防御）；新面接入成本高。

## 2. 目标态

DB 中所有金额列统一**分**（bigint），客户端/展示层负责元↔分换算（展示格式化单向：分→元字符串）。

## 3. 迁移方案（四阶段，可分段上线）

### 阶段 A：口径冻结与双读（无 DDL）
1. 新增 `include/money.hrl`：`-define(MONEY_UNIT_FEN, 1)` + `fen_to_yuan/1`、`yuan_to_fen/1` 唯一权威实现（收编 payment_wallet_gateway 的现有实现，勿复制）。
2. 所有金额出入库点打 `?MONEY_UNIT` 标注 + 结构化日志（unit、值、面），观测 1-2 周产出真实单位分布账。

### 阶段 B：DDL（expand-contract 前半）
1. 受影响表（以阶段 A 观测账为准，已知至少）：`channel_order.amount`、`recharge_order.amount`（元列→分列语义）。
2. 加列不换列：`amount_fen BIGINT` 新列 + 迁移内回填 `amount_fen = (amount * 100)::bigint`（元→分无损：元列若存 numeric(10,2) 则 ×100 精确；若存 double 需先 round(…*100) 并在迁移后校验行数与抽样值）。
3. 迁移下行（down）：drop amount_fen（原列不动，天然可回滚）。

### 阶段 C：双写双读切换（应用层）
1. 写：所有 amount 写点双写（旧列元 + 新列分）同事务；读：优先 `coalesce(amount_fen, amount*100)`。
2. 网关/回调链已为分，无需换算；wallet 入口 yuan_to_fen 保持（对外 API 面不变）。
3. 客户端契约：channel_order/recharge 的 API 响应新增 `amount_fen` 字段，旧 `amount`（元）保留一个兼容期；flutter/admin 逐面切换到 amount_fen + 展示层格式化（admin 现走「禁 fenToYuan 直显元」的逻辑需同步反转）。
4. 对账脚本（payment_reconcile）加单位断言：`amount_fen = amount*100` 不等行计数指标，>0 即告警。

### 阶段 D：contract（收尾）
1. 兼容期后（建议一个计费周期+2 周）：应用切纯 amount_fen 读；DDL 收缩——旧元列改名 `amount_yuan_legacy` 保留一个版本周期后删（或直接 drop，依属主风险偏好；备份策略见 ops backup_pg 惯例）。
2. 单位棘轮：elvis/契约检查加「金额字段命名必须 *_fen 或 *_yuan 后缀」规则，杜绝第四种无后缀裸 amount。

## 4. 风险与回滚

- **最大风险=双写期不一致**：对账断言指标兜底（阶段 C.4）；不一致行人工修复脚本模板先备好。
- **回滚**：阶段 B/C 均可即时回退（旧列一直在写）；阶段 D 一次性收缩，执行前强制 backup_pg 快照。
- **不做的事**：不做 float→numeric 原地改型（历史元列保持原类型直至 D 阶段删除）；不在迁移内改任何网关协议金额。

## 5. 明确不在本方案范围

- 计量（billing_usage）非金额列；汇率/多币种（currency 均为 CNY 单币种，迁移不引入多币）。
- 存量假 mark_paid 行订正（见 gap-register.md 遗留 #3，属数据订正非单位迁移）。
