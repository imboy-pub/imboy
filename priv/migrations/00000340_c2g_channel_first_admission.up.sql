CREATE TABLE public.msg_journal_c2g_channel_admission_intent (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    token varchar(128) NOT NULL UNIQUE CHECK (token LIKE 'channel-admit:%'),
    max_members integer NOT NULL CHECK (max_members BETWEEN 1 AND 5000),
    PRIMARY KEY (group_id, cutover_epoch, user_id)
);
ALTER TABLE public.msg_journal_c2g_channel_admission_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_channel_admission_intent FROM PUBLIC;
GRANT SELECT, INSERT, DELETE ON public.msg_journal_c2g_channel_admission_intent TO v5_app_runtime;

CREATE TABLE public.msg_journal_c2g_channel_admission (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    partition_seq bigint NOT NULL CHECK (partition_seq > 0),
    event_id varchar(256) NOT NULL UNIQUE,
    token varchar(128) NOT NULL,
    revision bigint NOT NULL CHECK (revision > 0),
    PRIMARY KEY (group_id, cutover_epoch, user_id),
    UNIQUE (group_id, partition_seq)
);
ALTER TABLE public.msg_journal_c2g_channel_admission OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_channel_admission FROM PUBLIC;

DROP TRIGGER trg_msg_journal_c2g_member_fence ON public.group_member;
CREATE TRIGGER trg_msg_journal_c2g_member_fence
BEFORE DELETE OR UPDATE OF group_id,user_id,status,role ON public.group_member
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

CREATE TRIGGER trg_msg_journal_c2g_member_insert_fence
BEFORE INSERT ON public.group_member
FOR EACH ROW WHEN (CURRENT_USER <> 'v5_fn_owner')
EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

GRANT INSERT (id,group_id,user_id,role,is_join,join_mode,status,created_at,updated_at)
    ON public.group_member TO v5_fn_owner;
GRANT SELECT ON public.msg_journal_c2g_parent_authority_intent, public.channel TO v5_fn_owner;

CREATE FUNCTION public.fn_msg_journal_c2g_project_channel_admission(
    target_group bigint, target_epoch bigint, target_user bigint, target_seq bigint,
    target_event text, operation_token text, member_id bigint
) RETURNS bigint LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
DECLARE
    projected_revision bigint;
BEGIN
    SELECT a.revision INTO projected_revision
    FROM public.msg_journal_c2g_channel_admission a
    WHERE a.group_id=target_group AND a.cutover_epoch=target_epoch AND a.user_id=target_user
      AND a.partition_seq=target_seq AND a.event_id=target_event AND a.token=operation_token;
    IF FOUND THEN RETURN 0; END IF;

    SELECT i.revision INTO projected_revision
    FROM public.msg_journal_c2g_parent_authority_intent i
    JOIN public.msg_journal_c2g_channel_admission_intent a
      ON a.group_id=i.group_id AND a.cutover_epoch=i.cutover_epoch AND a.token=i.token
    WHERE a.user_id=target_user AND i.group_id=target_group AND i.cutover_epoch=target_epoch AND i.token=operation_token
      AND operation_token LIKE 'channel-admit:%' AND i.state='held'
      AND EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=i.group_id);
    IF NOT FOUND THEN RETURN NULL; END IF;

    INSERT INTO public.group_member(id,group_id,user_id,role,is_join,join_mode,status,created_at,updated_at)
    VALUES(member_id,target_group,target_user,1,true,'channel_discussion',1,now(),now());
    INSERT INTO public.msg_journal_c2g_channel_admission
        (group_id,cutover_epoch,user_id,partition_seq,event_id,token,revision)
    VALUES(target_group,target_epoch,target_user,target_seq,target_event,operation_token,projected_revision);
    RETURN projected_revision;
END
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_project_channel_admission(bigint,bigint,bigint,bigint,text,text,bigint)
    OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_project_channel_admission(bigint,bigint,bigint,bigint,text,text,bigint)
    FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_project_channel_admission(bigint,bigint,bigint,bigint,text,text,bigint)
    TO v5_app_runtime;
