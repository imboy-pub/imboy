ALTER TABLE public.billing_subscription RENAME COLUMN billing_group_id TO tenant_id;
--;
ALTER INDEX public.idx_billing_sub_group RENAME TO idx_billing_sub_tenant;
--;
COMMENT ON TABLE public.billing_subscription IS 'SaaS 租户订阅（tenant_id 逻辑字段，单租户=0）';
--;
