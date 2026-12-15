-- 迁移 00000380 down: 对称回滚（只 DROP 本迁移新建的对象，不动任何既存对象）。
-- 纪律同 00000140 down：索引随表删除；先撤触发器/函数再撤表。

SET LOCAL lock_timeout = '5s';

DROP INDEX IF EXISTS public.i_egsg_source_status;
DROP INDEX IF EXISTS public.i_egsg_group;
DROP INDEX IF EXISTS public.i_egsg_org_source;
DROP TRIGGER IF EXISTS trg_egsg_no_delete ON public.enterprise_group_source_grant;
DROP FUNCTION IF EXISTS public.fn_egsg_no_delete();
DROP TABLE IF EXISTS public.enterprise_group_source_grant;
