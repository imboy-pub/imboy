-- 迁移 00000393 up: 退役 application 凭证域的历史活性（R10 迁移与清理）。
--
-- 契约依据：docs/architecture/internal-api-ibs-root-contract.md §5「应用凭据旧数据
-- 活性（升级重放后 401/403）→ R10」、§6 回滚边界「凭证状态变更一旦落库即不可
-- 静默复活；回滚 = 重新签发新 key，永不恢复旧 key 的 active 状态」。
--
-- 检查结论（00000393 前基线）：
--   * 依赖/外键：enterprise_application_credential 仍是历史归属真源——
--     enterprise_oa_login_ticket.credential_id FK（ON DELETE 无级联，RESTRICT）
--     引用本表；enterprise_internal_request_nonce 的 (credential_domain,
--     credential_id, nonce) 由 00000300 守卫触发器校验 application 域行存在。
--     二者都不得在本迁移删除或改写，历史票据与防重放证据保留。
--   * 唯一键：pk_enterprise_application_credential(id)、
--     uq_eac_org_id(organization_id, id)、uq_eac_prefix(credential_prefix) 保留；
--     不新增/不删除唯一键（已吊销行仍占 prefix，天然防重用）。
--   * 生成列：本表无 GENERATED 列；source 归属在关联表，无需重算。
--   * 历史记录：审计行、OA 登录票据、既有 revoked 行一字不动；只把 active
--     行转为终态 revoked（revoked_at 仅补空，不覆盖既有时间）。
--   * 版本号：本迁移为链上 00000393，紧随 00000392；空库与 392 旧库升级重放
--     均走到同一 head。
--
-- 安全语义：R04 起 internal 面认证链在域门即拒绝 ib_int_；本迁移把「历史
-- 仍标记 active 的应用凭证数据」落库为 revoked，使代码回滚到旧认证链时旧
-- 凭据也不可用（旧链按 status=active 判定）。down 不恢复 active。

SET LOCAL lock_timeout = '5s';

UPDATE public.enterprise_application_credential
SET status = 'revoked',
    revoked_at = COALESCE(revoked_at, clock_timestamp())
WHERE status = 'active';

COMMENT ON TABLE public.enterprise_application_credential IS
    'Application 凭证历史表（形态 ib_int_<credential_id>.<secret>；DB 只存 SHA-256 digest 与非敏感 prefix，明文不落库）。R10（迁移 393）起全部历史行退役为 revoked，仅保留历史归属与审计证据；不再签发/轮换/启用。';
