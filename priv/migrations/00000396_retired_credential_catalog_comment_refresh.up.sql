-- RC v2（RC04 §3.3）：存量库现行目录注释刷新。
--
-- 背景：历史迁移（00000136/00000298/00000300/00000301/00000380/00000393）的
-- COMMENT ON 文案里写死了已退役的 application 凭据前缀域字面量。历史迁移
-- 文本已按「最小化改写说明文字、保持编号/顺序/执行语义不变」清理；已经
-- 安装的数据库目录里仍保留旧文案，本迁移向前刷新这些目录注释为等价清洁
-- 文案。表/列定义、约束、默认值、数据均不变；历史业务行（含旧前缀形态的
-- credential_prefix 值）按用户契约不改写，仅保留为退役审计事实。
--
-- 语义：纯目录注释更新，幂等可重放；down 为 no-op（退役字面量不恢复，
-- 与迁移 00000394 的「回滚不复活」契约一致）。
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET LOCAL lock_timeout = '5s';

COMMENT ON TABLE public.enterprise_application_credential IS
'Application 凭证历史表（形态 <credential_id>.<secret>；DB 只存 SHA-256 digest 与非敏感 prefix，明文不落库）。R10（迁移 00000393）起全部历史行退役为 revoked，仅保留历史归属与审计证据；不再签发/轮换/启用。';

COMMENT ON COLUMN public.enterprise_integration_access_key.credential_prefix IS
'Access Key ID locator, globally unique, shaped ibs_<id>; auth routes this domain to the integration_system credential chain.';

COMMENT ON COLUMN public.enterprise_internal_request_nonce.credential_domain IS
'Credential domain of the anti-replay slot (ADR-01 §1.3 triple scope); each credential domain issues ids from an independent TSID namespace so they can never shadow each other.';

COMMENT ON COLUMN public.enterprise_internal_idempotency.source_kind IS
'来源域：application（历史 App 凭证域，已退役）| integration_system（第三方系统，ibs_）；与 ck_eii_source_pair 双向钉死 domain-列对应';
