CREATE TABLE public.msg_journal_c2g_parent_authority_intent (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    tenant text NOT NULL CHECK (octet_length(tenant) BETWEEN 1 AND 128),
    revision bigint NOT NULL CHECK (revision > 0),
    token text NOT NULL CHECK (octet_length(token) BETWEEN 16 AND 128),
    state text NOT NULL CHECK (state IN ('reserved', 'ready', 'published')),
    grants jsonb,
    PRIMARY KEY (group_id, revision),
    UNIQUE (group_id, token),
    CHECK (CASE state WHEN 'ready' THEN grants IS NOT NULL AND jsonb_typeof(grants)='array'
        ELSE grants IS NULL END)
);
CREATE UNIQUE INDEX idx_c2g_parent_authority_unfinished
    ON public.msg_journal_c2g_parent_authority_intent(group_id)
    WHERE state IN ('reserved','ready');
CREATE INDEX idx_c2g_parent_authority_ready
    ON public.msg_journal_c2g_parent_authority_intent(group_id)
    WHERE state='ready';
ALTER TABLE public.msg_journal_c2g_parent_authority_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_parent_authority_intent FROM PUBLIC;
GRANT SELECT, INSERT ON public.msg_journal_c2g_parent_authority_intent TO v5_app_runtime;
GRANT UPDATE (state, grants) ON public.msg_journal_c2g_parent_authority_intent TO v5_app_runtime;
