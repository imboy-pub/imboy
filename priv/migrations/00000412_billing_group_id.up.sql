-- 保留已有分组值、默认值和每组唯一的生效订阅约束。
ALTER TABLE public.billing_subscription RENAME COLUMN tenant_id TO billing_group_id;
--;
ALTER INDEX public.idx_billing_sub_tenant RENAME TO idx_billing_sub_group;
--;
COMMENT ON TABLE public.billing_subscription IS '套餐订阅（按计费分组区分，默认组为 0）';
--;
