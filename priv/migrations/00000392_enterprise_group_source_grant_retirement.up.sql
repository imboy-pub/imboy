-- 迁移 00000392 up: enterprise_group_source_grant 落幕（R06 群显式授权依赖删除）。
--
-- 契约依据：docs/architecture/internal-api-ibs-root-contract.md §5 删除项清单
-- 「群显式授权依赖（enterprise_group_source_grant_repo 及判断）→ R06」。
-- R01 冻结口径：调用方决定业务授权；组织/工作区/资源与外部来源仅是目标定位
-- 和一致性约束——群域治理/读权/行集不再消费 per-群授权行：
--   * INT-05/06/19/20/21 治理与归档门：org 绑定 + locate_group 目标一致性；
--   * INT-18/27 读门：org 定位（跨 org 存在性掩蔽保持）；
--   * INT-26 行集：绑定 org 全量 active workspace-scope 群（与 INT-28 同判）。
-- 00000380 建表（T04）与本迁移（R06）为同一问题的两代模型：表、三态授权、
-- no-delete 触发器与三个判定索引一并移除；历史授权行不入档（T04 起新企业
-- 链路数据，无生产 PII；降级脚本对称重建空表结构）。

SET LOCAL lock_timeout = '5s';

DROP INDEX IF EXISTS public.i_egsg_source_status;
DROP INDEX IF EXISTS public.i_egsg_group;
DROP INDEX IF EXISTS public.i_egsg_org_source;
DROP TRIGGER IF EXISTS trg_egsg_no_delete ON public.enterprise_group_source_grant;
DROP FUNCTION IF EXISTS public.fn_egsg_no_delete();
DROP TABLE IF EXISTS public.enterprise_group_source_grant;
