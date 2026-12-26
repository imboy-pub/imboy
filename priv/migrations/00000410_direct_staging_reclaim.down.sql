-- 墓碑行不可删（迁移 00000270 physical tombstone permanent）：回填行
-- 留存——它们指向真实冗余对象，撤函数不撤账。仅撤新函数与未来调用面。
DROP FUNCTION IF EXISTS fn_dv1_winner_staging_reclaim(text);
