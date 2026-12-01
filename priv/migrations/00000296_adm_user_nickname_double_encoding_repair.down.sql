-- 迁移 00000296 回滚：adm_user.nickname 双重编码乱码修复
-- 00000296_adm_user_nickname_double_encoding_repair.down.sql
--
-- 本迁移不回滚数据：
--   1) 修复是有损判断——还原后无法区分「原本正确的中文」与「被修好的值」，
--      重新写回乱码会破坏真实昵称；
--   2) 代码侧修复（elib_str:normalize_binary/1）已上线，再次写入不会产生
--      新的双重编码，回滚数据没有意义。
-- 若确实需要保留旧形态做比对，请从迁移前的备份（scripts/backup_pg.sh）恢复。

DO $$
BEGIN
    RAISE NOTICE '00000296 down: data repair intentionally not reverted';
END $$;
