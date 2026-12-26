-- 迁移 00000394 down: 回滚边界 —— 不复活任何已撤销的 ibs_ 访问密钥。
-- 回滚 = 重新签发新 key；历史 revoked 状态、审计与额外路由权限一律不恢复。
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET LOCAL lock_timeout = '5s';