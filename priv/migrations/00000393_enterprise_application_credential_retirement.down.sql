-- 迁移 00000393 down: 回滚边界——凭证状态变更一旦落库即不可静默复活。
--
-- 本迁移只做一次性数据退役（active → revoked）。回滚不把任何行改回 active
-- （契约 §6：回滚 = 重新签发新 key，永不恢复旧 key 的 active 状态）；历史
-- 凭证行、审计、票据 FK 与唯一键均保持原样。语义上为 no-op，仅保留
-- lock_timeout 语句以走通迁移框架的双向重放。

SET LOCAL lock_timeout = '5s';
