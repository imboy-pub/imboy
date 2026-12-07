-- An existing row fences PostgreSQL writes, even before Ra activation.
-- A future cutover coordinator must insert it under the normal group write
-- lock after reading the PG high-water mark and before activating Ra.
CREATE TABLE public.msg_journal_c2g_cutover (
    group_id bigint PRIMARY KEY CHECK (group_id > 0),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    pg_high_water_seq bigint NOT NULL CHECK (pg_high_water_seq >= 0),
    member_baseline jsonb NOT NULL CHECK (jsonb_typeof(member_baseline) = 'object'),
    created_at timestamptz NOT NULL DEFAULT clock_timestamp()
);

ALTER TABLE public.msg_journal_c2g_cutover OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_cutover FROM PUBLIC;
GRANT SELECT ON public.msg_journal_c2g_cutover TO v5_app_runtime;

-- A durable projection of each Journal member revocation. The original
-- membership table stays fenced; readers can reconcile by cutover and version.
CREATE TABLE public.msg_journal_c2g_member_revocation (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    member_version bigint NOT NULL CHECK (member_version > 1),
    partition_seq bigint NOT NULL CHECK (partition_seq > 0),
    PRIMARY KEY (group_id, cutover_epoch, user_id, member_version),
    UNIQUE (group_id, partition_seq)
);
ALTER TABLE public.msg_journal_c2g_member_revocation OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_member_revocation FROM PUBLIC;
GRANT SELECT, INSERT ON public.msg_journal_c2g_member_revocation TO v5_app_runtime;

-- App projectors can recompute this derived value without a direct grant
-- to update the group table. The migration owner owns the group data.
CREATE FUNCTION public.fn_msg_journal_c2g_refresh_member_count(target_group bigint)
RETURNS boolean LANGUAGE sql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
    WITH changed AS (
        UPDATE public."group" g
        SET member_count = (
            SELECT count(*) FROM public.group_member gm
            WHERE gm.group_id=target_group AND gm.status=1
            AND NOT EXISTS (
                SELECT 1 FROM public.msg_journal_c2g_member_revocation rv
                JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=rv.group_id
                    AND gc.cutover_epoch=rv.cutover_epoch
                WHERE rv.group_id=gm.group_id AND rv.user_id=gm.user_id
            )
        )
        WHERE g.id=target_group AND EXISTS (
            SELECT 1 FROM public.msg_journal_c2g_cutover WHERE group_id=target_group
        )
        RETURNING 1
    )
    SELECT EXISTS (SELECT 1 FROM changed)
$$;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_refresh_member_count(bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_refresh_member_count(bigint) TO v5_app_runtime;

-- A policy update and the first preparation write the same singleton. This
-- serializes concurrent transactions, including older repeatable-read snapshots.
CREATE TABLE public.msg_journal_c2g_policy_fence (
    singleton boolean PRIMARY KEY CHECK (singleton),
    frozen boolean NOT NULL
);
INSERT INTO public.msg_journal_c2g_policy_fence VALUES (true, false);
ALTER TABLE public.msg_journal_c2g_policy_fence OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_policy_fence FROM PUBLIC;
GRANT SELECT ON public.msg_journal_c2g_policy_fence TO v5_app_runtime;

CREATE FUNCTION public.fn_msg_journal_c2g_policy_fence()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
DECLARE
    protected_change boolean := false;
BEGIN
    IF TG_TABLE_NAME = 'msg_journal_c2g_cutover' THEN
        UPDATE public.msg_journal_c2g_policy_fence SET frozen=true WHERE singleton;
        IF NOT FOUND THEN
            RAISE EXCEPTION 'Journal group policy fence is missing' USING ERRCODE = '55000';
        END IF;
        RETURN NEW;
    END IF;
    IF TG_OP = 'TRUNCATE' THEN
        protected_change := true;
    ELSE
        IF TG_OP <> 'INSERT' THEN
            protected_change := OLD.key IN ('product_profile','capabilities');
        END IF;
        IF TG_OP <> 'DELETE' THEN
            protected_change := protected_change OR NEW.key IN ('product_profile','capabilities');
        END IF;
    END IF;
    IF protected_change THEN
        UPDATE public.msg_journal_c2g_policy_fence SET frozen=false WHERE singleton AND NOT frozen;
        IF NOT FOUND THEN
            RAISE EXCEPTION 'Journal group policy is fenced' USING ERRCODE = '55000';
        END IF;
    END IF;
    IF TG_OP = 'TRUNCATE' THEN RETURN NULL; END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_policy_fence() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_policy_fence() FROM PUBLIC;

CREATE TRIGGER trg_msg_journal_c2g_policy_freeze
BEFORE INSERT ON public.msg_journal_c2g_cutover
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_policy_fence();

CREATE TRIGGER trg_msg_journal_c2g_policy_update
BEFORE INSERT OR UPDATE OR DELETE ON public.config
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_policy_fence();

CREATE TRIGGER trg_msg_journal_c2g_policy_truncate
BEFORE TRUNCATE ON public.config
FOR EACH STATEMENT EXECUTE FUNCTION public.fn_msg_journal_c2g_policy_fence();

-- Serialize membership control writes with preparation, including callers
-- that edit the table directly. Runtime may not silently change the PG copy
-- once a group's authority is fenced.
CREATE FUNCTION public.fn_msg_journal_c2g_control_fence()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    old_group bigint;
    new_group bigint;
BEGIN
    IF TG_TABLE_NAME = 'group' THEN
        old_group := OLD.id;
    ELSIF TG_TABLE_NAME = 'channel' THEN
        IF TG_OP <> 'INSERT' THEN old_group := OLD.discussion_group_id; END IF;
        IF TG_OP <> 'DELETE' THEN new_group := NEW.discussion_group_id; END IF;
    ELSE
        IF TG_OP <> 'INSERT' THEN old_group := OLD.group_id; END IF;
        IF TG_OP <> 'DELETE' THEN new_group := NEW.group_id; END IF;
    END IF;

    IF TG_TABLE_NAME <> 'group' THEN
        PERFORM id FROM public."group"
         WHERE id IN (old_group,new_group) ORDER BY id FOR UPDATE;
    END IF;
    IF EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_cutover
         WHERE group_id IN (old_group,new_group)
    ) THEN
        RAISE EXCEPTION 'Journal group authority is fenced' USING ERRCODE = '55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_msg_journal_c2g_member_fence
BEFORE INSERT OR DELETE OR UPDATE OF group_id,user_id,status,role,mute_until
ON public.group_member FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

CREATE TRIGGER trg_msg_journal_c2g_group_fence
BEFORE DELETE OR UPDATE OF status,e2ee_mode,owner_uid,scope,workspace_id ON public."group"
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

CREATE TRIGGER trg_msg_journal_c2g_channel_binding_fence
BEFORE INSERT OR DELETE OR UPDATE OF discussion_group_id ON public.channel
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();
