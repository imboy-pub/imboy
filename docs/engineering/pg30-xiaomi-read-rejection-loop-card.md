# 小米 read-rejection 重试循环根因卡（提案）

- 卡 ID: PG30-XIAOMI-READ-REJECTION-01
- 状态: PROPOSED（待属主裁定；本地立卡，未建外部 issue）
- 提出: 2026-12-13，IMBOY_PG30_CLOSEOUT_20261207 fc57 冻结候选窗收窗后
- 关联状态键: `pg30_fc57_frozen_window_20261213`、`pg30_rate_limit_loosening_20261213`
- 关联历史: v47 r4 同位 FAIL（R3b 小米 devack seq=NONE），见
  `imboy-pg30-v47-relay-session` 记录；两候选同位复现 → 跨候选存在，非 fc57 回归。

## 现象

fc57 真停机窗（2026-12-13）outage 相，小米真机侧 read action（读回执）被服务端
可重试拒绝后进入重试循环，连锁打满 WS 业务限流桶触发 `msg_rate_limited`：

- R3b 小米 devack 分区（`devack:*`）在窗口期未产生新事件（seq=NONE）。
- 窗口期小米在线（syn=2 双收端）、重启后限流解除、ACK_MANAGER 正常回 ACK——
  设备侧链路本身可用，卡点集中在 read action 的拒绝-重试交互。
- ledger 对应行见 /tmp/pg30-fc57.stage/ledger-fc57soak-090657.tsv（611 行账本，
  outage 相 5 条 c2c_reverse 瞬态与本案区分）。

## 根因假设（待验证）

1. read action 与正文消息共用 WS 业务限流桶（msg_per_user / throttle_ws_*），
   读回执批量补发时天然高流量，逼近桶上限。
2. 服务端对 read action 的拒绝返回可重试语义，客户端立即重试；重试自身继续
   消耗桶额度，形成正反馈循环，直至 `msg_rate_limited` 并挤占同桶其他业务帧。
3. 拒绝循环期间 devack 上报通道被同一桶的连锁拒绝拖住，devack 分区零产出。

## 已实施的缓解（非根因修复）

- 5e50e1b12（feat(rate-limit)）：API/WS/msg 限流默认值整体放宽约 2x，
  msg_per_user 600→1200、throttle_ws_minute 120→300 等。预期重试风暴不再
  连锁打满；**缓解效果待下一个真机停机窗复测确认，本卡不因缓解而关闭**。

## 建议的根因排查项（属主授权后执行）

1. 服务端：read/ACK 类幂等动作是否应与正文消息分桶（独立 scope、独立预算）；
   拒绝响应携带 Retry-After 语义供客户端退避。
2. 客户端（imboyapp）：read action 重试策略审视——退避曲线、重试上限、
   被拒后的批量合并（合并多次 read 为一次上报）。
3. 复测：下一个 1800s 真机窗核对 R3b 小米 devack 分区产出是否随限流放宽恢复；
   若仍为 NONE，按上两项定位代码级根因。

## 边界

- 不覆盖 Widget 自动恢复 ACK（独立 BLOCKED 门，待独立工作树授权）。
- 不纳入 Bot/Agent/Application 专属 22 条范围。
