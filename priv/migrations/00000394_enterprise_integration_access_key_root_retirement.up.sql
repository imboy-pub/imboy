-- FIX-02（IMBOY_Internal_API_ROOT 第二轮收口）：既有受限 ibs_ 访问密钥退役。
--
-- 背景：R04 把 /api/internal/v1/* 全部 62 条路由统一为 integration_system 域，
-- 而 R04 之前签发的 ibs_ 访问密钥只被允许调用当时声明 integration_system/
-- 双域的路由。若保持 active，历史受限密钥会在升级后静默获得新增 Root 路由
-- 权限，违反用户确认契约“旧凭据不得静默获得新增权限”。
--
-- 安全迁移：本迁移首次应用时记录 cutover 时间并把此刻之前创建的全部 active
-- ibs_ 访问密钥一次性转为终态 revoked；之后新签发的密钥不受重复 up/down 影响。
-- 系统实体、绑定、审计、历史访问事实保持原样。管理员需在升级后为需要接入
-- 的系统重新签发新 ibs_ 密钥（明文一次展示），新密钥按实例级 Root 契约工作。
-- down 为 no-op：不把任何已撤销密钥恢复为 active（契约“回滚=重新签发新 key”）。
--
-- 版本号：紧随当前最高迁移 00000393 的 00000394；不改写任何已生效历史迁移。
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET LOCAL lock_timeout = '5s';

CREATE TABLE IF NOT EXISTS public.enterprise_integration_access_key_root_cutover (
    singleton boolean PRIMARY KEY DEFAULT true CHECK (singleton),
    applied_at timestamptz NOT NULL DEFAULT clock_timestamp()
);

COMMENT ON TABLE public.enterprise_integration_access_key_root_cutover IS
'One-time cutover marker for migration 00000394: active ibs_ keys created before applied_at are legacy restricted keys and were retired to revoked. Repeated up/down never revokes keys issued after the cutover.';

WITH cutover AS (
    INSERT INTO public.enterprise_integration_access_key_root_cutover (singleton, applied_at)
    VALUES (true, clock_timestamp())
    ON CONFLICT (singleton) DO NOTHING
    RETURNING applied_at
)
UPDATE public.enterprise_integration_access_key k
SET status = 'revoked',
    revoked_at = COALESCE(k.revoked_at, clock_timestamp())
FROM cutover
WHERE k.status = 'active'
  AND k.created_at < cutover.applied_at;

COMMENT ON TABLE public.enterprise_integration_access_key IS
'Integration system access keys (ibs_ domain). R04 makes /api/internal/v1/* the instance-level system Root surface; migration 00000394 retires every pre-Root active key to revoked so legacy restricted keys never silently gain Root routes. Only keys issued after the upgrade are Root credentials.';