# 频道/订阅/订单支付/付费内容授权 —— 复审缺口登记册（终态）

> 车道：2026-12-08 四链路只读复审（主审+4 深审）→ 同日六车道并行修复（无人值守编排）。
> 分支：imboy `fix/payment-channel-retro-20261208`（自 main=cc76d61e4，37 提交，未 push）；
> imboyapp `fix/payment-retro-20261208`（12 提交，驻工作树 `_task_worktrees/imboyapp-l4-payment-retro`，未 push）；
> imboyadmin `fix/channel-order-retro-20261208`（2 提交，未 push）。
> 编排决策与跨车道事件全账：`.task-state/imboy-retro-20261208/ORCH-DECISIONS.md`（工作区级）。
> 各车道 per-gap RED/GREEN 证据：`.task-state/imboy-retro-20261208/L{1..6}-STATE.md` + `/tmp/retro-l{1..6}-*.log`。

## 终态总览

| 级别 | 缺口 | 终态 | 修复提交 |
|---|---|---|---|
| P0 | G-B02 生产 mock 零元购 | **done** | f97e31c58→54a42e231 |
| P0 | G-B03 invoice 先斩后奏 | **done** | 0583d6023→68660a366 |
| P0 | G-B01 renew 完全免费 | **done** | 456c47817→30fefa88c |
| P0 | G-B04 到期永不失效 | **done** | e44ec76b6→d0a50c237+3f943275d |
| P1 | G-C01 退款反向同步缺失 | **done（三端）** | 后端 60cbdc63b→a79418313；flutter eb9435b6a/377150d0a+8dd494d47/14a004297+524f9d4e1/1c49ce6da；admin 1b4432a |
| P1 | G-C02 私有频道泄漏进搜索 | **done** | 3ea8294ab→4b7d681315 |
| P1 | G-C03 channels:pin 死权限 | **done** | beae5e472→ac95b2d65 |
| P1 | G-C04 评论无审核门 | **done** | 0355b61dc→6fbb4109d |
| P1 | G-F01 flag 关闭付费白屏 | **done** | 70810e4bf→275a18a23 |
| P1 | G-A01 admin 无退款 UI 通道 | **done** | 8dc9177→1b4432a |
| P2 | G-C05 pay_order PAID 不补订阅 | **done** | fee2daf4f→6a134113d |
| P2 | G-C06 卡 0 流水无告警 | **done** | 1842b0e54→1cd5594ac |
| P2 | G-C07 refunding 无收尾观测 | **done** | 1842b0e54→1cd5594ac |
| P2 | G-C10 stats/subscribers 闸口径 | **done** | e328bd0a6→19a7150d7 |
| P2 | G-C12 付费组合漂移 | **done** | d7c4f905e→9889a2f6c |
| P2 | G-C13 归档频道写路径不一致 | **done（含收尾裁定）** | 13f017dec→cab93be2b + 9889a2f6c + fdbc4f5ad/a8798c873 |
| P2 | G-C11 订阅到期三口径分裂 | **done** | 4fc4cc7bd→c85b06d17 |
| P2 | G-C15 多端购买详情不刷新 | **done** | 2aca82888→43e60fed2 |
| P2 | G-C16 频道订单无 confirm 查单 | **done** | 02ff2f1e0→8b147dcc3+e5e5a48c6 |
| P2 | G-A02 admin orders 无细粒度 ACL | **done** | beae5e472→ac95b2d65 |

**BLOCKED 行：无。** 全部 20 项登记缺口 done。

## 各缺口修复口径与证据

### P0（billing 子系统，L1 车道）

- **G-B02**：billing 支付方式白名单镜像 channel/recharge 链（prod=[wallet,alipay,wechat,stripe]，dev 附 mock）+ `payment_gateway:enabled()` 前置；即时结算集 [wallet,mock] 免总开关、外部网关须显式 enabled；`payment_gateway:registry` prod 默认摘除 mock（派发层第二道防线），`payment_gateways` env 可显式覆盖。wallet 缺 uid 防御经核验**既有在位**（登记册锚点漂移，非本车道改动），补回归护栏。证据：`/tmp/retro-l1-b02-red2.log`（Failed:2 零元购断言）→ `b02-green.log` 33/33 + 4 网关回归套件绿。
- **G-B03**（方案 A）：即时网关（mock 非 prod / wallet）保留同步 mark_paid；第三方网关只返回支付信封（status=0，透传 pay_params）；回调链扩 `?BIZ_CREDIT_BILLING=3`：biz_type_of 前缀表加 BILL，credit_billing 按 invoice_no 查 invoice → 既有条件更新幂等 mark_paid，查不到 fail-closed 拒绝。证据：`b03-red-billing.log`（第三方 mark_paid 实况）+`b03-red-cb.log`（BILL 被拒）→ `b03-green-billing2.log` 33/33 + `b03-green-cb4.log` 18/18（充值/频道回调零回归）。
- **G-B01**：renew 前置当前周期 invoice 已付；匹配口径=subscription_id + invoice.period_start/end 与订阅 current_period_* 毫秒精确相等；无行/未付/周期错配一律拒绝。证据：`b01-red2.log` Failed:4 → `b01-green4.log` 38/38。
- **G-B04**：读时惰性过期——find_active 族 SQL 加 `current_period_end IS NULL OR >= NOW()`（NULL 历史行不误杀）；meter/配额门同路径停计量（5min 缓存 TTL 惰性生效）；report_usage/check_quota 增 `sub_expired` 具名拒绝；auto_renew/mark_overdue 死代码 `[DEAD-CODE][G-B04]` 注释保留不删。附生（trial 重刷/升降级/30d-365d 边界）登记不动。证据：`b04-red-repo.log`（真库过期仍返回）+`b04-red-logic2.log`（到期仍计量）→ `gate-repo3.log` 3/3 + `gate-billing_logic.log` 40/40 + meter 4/4。

### P1（L2/L3/L4/L5 车道）

- **G-C01**：后端 `channel_logic_notify:notify_order_refunded/3`——action `<<"channel_order_refunded">>`，payload `{channel_id int, order_no bin, refund_at ms int}`，投递镜像 order_paid 现状（[买家 Uid]，no_save；退款语义=买家侧权益撤销，客户端处理恰在买家端）；仅 do_refund_finalize 成功路径 emit，CAS 失败/重复退款零 emit（负向测试钉死）。客户端 `handleChannelOrderRefunded` 完整四步（删订阅行+deleteMessagesByChannel+`ChannelRepo.resetHasPurchased` 置 0+loadChannel+广播事件）+WS 分派+详情 provider 消费+退款编排后主动 loadChannel（锚点漂移登记：现行 handleChannelUnsubscribed 链并无 has_purchased 置 0/loadChannel，按登记册意图完整实现）。admin 侧订单状态映射逐值对齐（见 G-A01）。
- **G-C02**：`channel_repo:search/3` 与 `channel_discovery_logic` 两个搜索入口 WHERE 补 `AND visibility = 0`；编码经迁移 00000072 核验（0=public/1=private，专用索引 i_channel_visibility_active 在位）。
- **G-C03**：adm_index_handler role_acl 为 super_admin/ops_admin 补授 `<<"channels:pin">>`（仅此一项，audit_admin 不扩权）。
- **G-C04**：评论 create 接入消息侧同型 `moderation_business:inspect_channel`（blocked 拒/queued 入队 fail-open/error 透传）；**评论编辑入口在代码库不存在**（handler 仅 create/list/delete/like/unlike）——登记结案，非遗漏。
- **G-F01**：`compiledChannelPaywall ?? NoDataView(付费功能未开放)` 兜底，生成器契约零改动；10 locale 新增 `paywallUnavailable` key（slang regen 0 diff）。
- **G-A01**：纯 FE 消费既有端点（GET /api/adm/channel/:channel_id/orders + POST /api/adm/channel/order/refund，后端零改动）；订单 Tab（DataTablePagination 默认 10、筛选重置 page=1）+ status=1/5 行按 `channel_order_refund` 权限显退款按钮（Radix 原因必填弹窗）；statusMap 逐值 0-5 对齐 channel_order_repo:37-42；**金额单位=元**（channel_logic_order.erl:571，展示禁 fenToYuan）。

### P2（L2/L3/L6 车道）

- **G-C05**：pay_order PAID 早退分支补幂等 `channel_ds:subscribe` + notify_order_paid（对齐回调补偿语义；best-effort 不阻断、信封不变）。
- **G-C06/C07**：对账第二遍扫描（observe-only，全程无写库，未打桩 execute 结构化证明）：超龄（默认 30 分钟=ORDER_EXPIRE_MINUTES 口径，config 可覆盖）status=0 payment_transaction 计数 + channel_order status=5 超龄计数；指标 `payment_reconcile_stale_pending_total` / `payment_reconcile_stale_refunding_total`（>0 才 increment+ERROR_LOG）。
- **G-C10**：stats/subscribers 两 handler 闸从 is_subscribed 换 `ensure_channel_content_access`（logic 判定，内含 BUG#135 role>0 放行；403 语义保留）。
- **G-C12**：join_policy 0/1 直连入口补 access_type=1 复查，`{error,{991,付费频道需要先购买}}`（与 jp=3 既有购买前置错误同款）；jp=3 has_purchased 原样；支付链直连 `channel_ds:subscribe` 不经此入口（channel_logic.erl:190 唯一调用面核验）。
- **G-C13**：主腿=新增 `channel_logic_common:guard_channel_status_writable/1`（publish 同口径 status=1 门、{980,_} 稳定元组、fail-closed；原 guard_channel_writable 经核验对 personal 频道直通拦不住归档）接入评论 create/delete/like/unlike + 消息 pin/delete/revoke/edit 共 8 条写入口；subscribe 腿（L2）=channel.status≠1 拒绝订阅；**reaction 收尾裁定（编排者行为核验）**：add/remove_reaction 经上游 ensure_channel_content_access 的 status≠1 门已拒绝归档写——L3 登记「仍可写」为非缺口（其依据注释「守卫已下沉 channel_ds 反应写事务」机制描述不实，DS 写事务无 status 守卫、防线在内容门），处置=陈旧注释纠偏（a8798c873）+ 行为钉死测试（fdbc4f5ad，channel_logic 214/214 内两例）。
- **G-C11**：`paid_expired_filter()`（按 get_active_subscription 权威 SQL 口径）接入订阅者列表×2 + 未读统计×5；订阅行保留（投递簿记）；is_subscribed/2 语义钉死不变。
- **G-C15**：详情 provider switch 补 `channel_order_paid` → loadChannel。
- **G-C16**：POST /api/v1/channel/order/confirm（新 logic + 新 handler + 路由 + 契约产物重生成）：归属校验对齐 get_order（查单前拒绝、0 次外呼断言）；pending → payment_gateway:query_order（wallet/mock 不外呼）→ success → channel_order_ds:pay/3 带回调同款宽限 + 订阅薄壳（channel_ds:subscribe 同语义）+ order_transfer 薄壳返回；未付/查单失败/已取消如实返回不报错。
- **G-A02**：orders 列表端点在 channels:read 门面外追加 `<<"finance:read">>`（镜像 refund_order 的 adm_acl 门形）；refund_order 未动。

### P3 随手修（按登记授权随文件落地）

- paywall sheet 补 refunding 标签（L4 bd3b6c408→8e14c2bb0，复用既有 i18n 六状态映射覆盖性单测护栏）。
- admin statusMap 含 refunding=5（随 G-A01）。

## 本轮不执行（另行立项）

- **G-C08**：复核结论维持（channel_order.amount 下单即定格，改价不污染在途订单），观测层兜底另立卡。
- **G-C09**：金额单位统一为分涉 DB 精度迁移，本轮不动库；迁移方案文档已产出：[amount-unit-migration-plan.md](./amount-unit-migration-plan.md)。

## 10 场景验收矩阵

| # | 场景 | 覆盖测试（命令→结果） | 结果 |
|---|---|---|---|
| 1 | 正常支付 | `t=channel_logic_order`（pay 15 例，含 mock 即时+PAID 补偿 6a134113d）+ `t=channel_order_confirm_logic` 13/13 | PASS |
| 2 | 重复回调 | `t=payment_callback_logic` 18/18（reference_no 幂等+BILL 幂等 mark_paid）+ `t=billing_logic` 40/40 | PASS |
| 3 | 乱序回调 | payment_callback credit_channel_order recheck 臂 + confirm 如实返回腿（confirm 13/13 内）+ 回调宽限（31 分钟可达） | PASS |
| 4 | 支付超时 | `t=payment_reconcile_logic`（stale_scan 8/8：超龄卡 0 流水+超龄 refunding 订单第二遍捕获，observe-only）+ 订单 30min 过期守卫（既有） | PASS |
| 5 | 退款 | 后端 emit 测试（60cbdc63b/a79418313：action/payload 精确+CAS 失败零 emit）+ flutter handler 四步测试（gc01 日志组）+ admin statusMap 逐值单测（25/0） | PASS（三端一致） |
| 6 | 订阅到期 | 到期付费内容 403 行为测试（d650c1e1f，一次性库合成数据）+ billing meter 停计量（meter 4/4）+ 订阅者列表/未读过滤（c85b06d17） | PASS |
| 7 | 取消订阅 | is_subscribed 语义钉死测试（c85b06d17 内）+ 订阅行保留（投递簿记）断言 | PASS |
| 8 | 重复请求 | BILL 回调幂等（18/18 内）+ PAID 分支幂等 subscribe/notify（6a134113d）+ 退款 CAS 拒重（631-646 既有+负向钉死） | PASS |
| 9 | 越权访问 | 私有频道搜索排除（4b7d681315 双入口 PG 实测）+ orders finance:read（ac95b2d65）+ confirm 归属拒绝腿 + C10 口径统一（e328bd0a6→19a7150d7） | PASS |
| 10 | 并发操作 | 退款 CAS + 回调 not_found_or_expired 复查臂（recheck_channel_order）+ subscribe 幂等 + insert_reaction ON CONFLICT DO NOTHING（既有） | PASS |

**验收必做四项行为测试**：①到期付费频道内容 403=d650c1e1f ✅；②billing 到期 meter 停计量=meter 4/4 ✅；③已取消订单迟到回调卡 0 被对账第二遍捕获=stale_scan 8/8 ✅；④退款 S2C 三端一致=后端 emit→flutter handler→admin statusMap 三方证据链 ✅。

## 终验门（verification-loop 汇总）

| 门 | 结果 | 证据 |
|---|---|---|
| gmake compile | RC=0（各车道+收尾多次） | /tmp/retro-l*-gate-*.log |
| 聚焦 eunit（最终合并树） | channel_logic **214/214**（含收尾）、billing_logic 40/40、payment_callback_logic 18/18、channel_logic_subscription 19/19、channel_logic_order 4/4、channel_logic_notify 23/23、payment_reconcile_logic exit0、channel_order_confirm_logic 13/13；车道期证据：L1 八套件 40+3+4+18+8+10+2、L2 order4/pay15/refund10/sub19+19/notify23+23/handler110、L3 七模块 17/17/14/23/27/12/46、L4 analyze 全仓 No issues+定向全绿+slang 0 diff、L5 25/0+回归45/0 | /tmp/retro-final-*.log、/tmp/retro-closeout-*.log、各 L*-STATE.md |
| make contract-check | **PASS**（落仓契约=真源 + flutter C2S action 比对 PASS） | /tmp/retro-final-contract.log |
| elvis（lint-erlang） | exit=0（终树全绿） | /tmp/retro-final-elvis.log |
| dialyzer 基线 | 本车道触达文件 **NEW=0**（全树 NEW=37 逐条归因均属外部在途会话文件：webrtc_*/msg_journal_*/msg_c2c/msg_c2g/bot_* 族，与本分支 37 提交触达文件零交集） | /tmp/retro-final-dialyze.log |
| check_module_boundaries | PASS（L6） | /tmp/retro-l6-gate-*.log |
| DCO/conventional | 51 提交全 `git commit -s`（author==Signed-off-by=leeyisoft@qq.com）、type 全在白名单 | git log 各分支 |

## Phase 6：baseline / 复验 delta

- **基线**：main=cc76d61e4（2026-12-08 复审起点）。**复验 delta**：复审登记 20 项缺口（4 P0+5 P1+11 P2）全部 done，0 BLOCKED；修复引入回归 0（终树 7 套件+channel_logic 214 全绿）；收尾波次额外消化 2 项跨车道登记（subscribe mock 同步 7 例复绿、reaction 非缺口实证+钉死）。
- **dialyze 终验**：`check_dialyzer_baseline.sh` exit=1 的全部 37 条 NEW 经逐文件归因均属外部在途会话文件（webrtc_*/msg_journal_*/msg_c2c/msg_c2g/bot_* 族——RTC media Codex 移交车道等并行会话）；本车道 37 提交触达文件（billing/channel/payment/adm/reconcile/confirm 族）NEW=0。GONE 条目为外部会话并行修复的存量告警，与本车道无关。
- 已知外部在途文件期间曾致共享树 dialyze/elvis 基线脚本整体非零——各车道均按逐文件归因证明本车道文件 NEW=0；终树 elvis exit=0。

## 遗留与移交（属主决策项）

1. **imboyapp 主检出误提交**：外部 group 车道切分支期间，L4 首个 test 提交落其分支顶 `20d0349e6`（内容已 cherry-pick 为 70810e4bf，零丢失）。判据=G 车道收尾后执行：`git reset --hard dec49f3bd`（仅当该分支顶=20d0349e6 且无后续提交）。
2. **payment_reconcile 不覆盖 biz_type=3（BILL）对账**（L1 登记）：本轮授权面仅 C06/C07 观测扫描；BILL 对账扩展另立卡。
3. **adm_stats 存量假收入数据**：B03 后增量统计已真实；历史假 mark_paid 行的数据订正待属主拍板。
4. **一次性测试资源清理（已执行 2026-12-09，属主令）**：docker 库 imboy_retro_l1/l2/l3/l6 已 DROP（~131MB）、未跟踪 config/sys.retro-l{1,2,3,6}.config 已删、/tmp/retro-*.log 证据日志已清（关键结论誊入工作区 L\*-STATE.md 与本登记册，日志路径自此失效）、imboyapp L4 工作树已移除（408MB；删除前核验分支 `fix/payment-retro-20261208` tip=8e14c2bb0 在主仓 .git 可达，分支引用保留，重建=`git worktree add <path> fix/payment-retro-20261208`）。
5. **三仓分支未 push**：imboy `fix/payment-channel-retro-20261208`（37 提交）/ imboyapp `fix/payment-retro-20261208`（12 提交）/ imboyadmin `fix/channel-order-retro-20261208`（2 提交），推送与 PR 由属主执行。
