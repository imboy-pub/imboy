CREATE TABLE public.msg_journal_c2g_member_rejoin (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    member_version bigint NOT NULL CHECK (member_version > 2),
    journal_position bigint NOT NULL CHECK (journal_position >= 0),
    partition_seq bigint NOT NULL CHECK (partition_seq > 0),
    event_id varchar(256) NOT NULL UNIQUE,
    PRIMARY KEY (group_id, cutover_epoch, user_id, member_version),
    UNIQUE (group_id, partition_seq)
);
ALTER TABLE public.msg_journal_c2g_member_rejoin OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_member_rejoin FROM PUBLIC;
GRANT SELECT, INSERT ON public.msg_journal_c2g_member_rejoin TO v5_app_runtime;

CREATE FUNCTION public.fn_msg_journal_c2g_current_member(target_group bigint, target_user bigint)
RETURNS boolean LANGUAGE sql STABLE SET search_path=pg_catalog,public AS $$
    SELECT NOT EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_member_revocation rv
        JOIN public.msg_journal_c2g_cutover gc USING (group_id, cutover_epoch)
        WHERE rv.group_id=target_group AND rv.user_id=target_user
        AND rv.member_version > COALESCE((
            SELECT MAX(rejoin.member_version)
            FROM public.msg_journal_c2g_member_rejoin rejoin
            WHERE rejoin.group_id=rv.group_id AND rejoin.cutover_epoch=rv.cutover_epoch
                AND rejoin.user_id=rv.user_id
        ), 0)
    )
$$;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_current_member(bigint,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_current_member(bigint,bigint) TO v5_app_runtime;

CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_refresh_member_count(target_group bigint)
RETURNS boolean LANGUAGE sql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
    WITH changed AS (
        UPDATE public."group" g
        SET member_count = (
            SELECT count(*) FROM public.group_member gm
            WHERE gm.group_id=target_group AND gm.status=1
            AND public.fn_msg_journal_c2g_current_member(gm.group_id, gm.user_id)
        )
        WHERE g.id=target_group AND EXISTS (
            SELECT 1 FROM public.msg_journal_c2g_cutover WHERE group_id=target_group
        )
        RETURNING 1
    )
    SELECT EXISTS (SELECT 1 FROM changed)
$$;

CREATE TABLE public.msg_journal_c2g_member_rejoin_intent (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    revoked_version bigint NOT NULL CHECK (revoked_version > 1),
    authorized_by bigint NOT NULL CHECK (authorized_by > 0),
    authorizer_version bigint NOT NULL CHECK (authorizer_version >= 0),
    request_id bytea NOT NULL CHECK (octet_length(request_id) = 32),
    CHECK (authorizer_version > 0 OR authorized_by = user_id),
    max_members bigint NOT NULL CHECK (max_members > 0),
    journal_position bigint NOT NULL CHECK (journal_position >= 0),
    PRIMARY KEY (group_id, cutover_epoch, user_id, revoked_version),
    UNIQUE (group_id, cutover_epoch, user_id, request_id)
);
ALTER TABLE public.msg_journal_c2g_member_rejoin_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_member_rejoin_intent FROM PUBLIC;
GRANT SELECT, INSERT ON public.msg_journal_c2g_member_rejoin_intent TO v5_app_runtime;
GRANT UPDATE (journal_position) ON public.msg_journal_c2g_member_rejoin_intent TO v5_app_runtime;
