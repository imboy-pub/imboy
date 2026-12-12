SET LOCAL lock_timeout = '5s';

CREATE INDEX i_eb_conversation_cs_owned_org ON public.enterprise_conversation (organization_id)
    WHERE journal_cs_owned;
CREATE INDEX i_eb_conversation_cs_owned_workspace ON public.enterprise_conversation (workspace_id)
    WHERE journal_cs_owned;

CREATE OR REPLACE FUNCTION public.fn_workspace_member_journal_revision_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    old_workspace bigint;
    old_user bigint;
    new_workspace bigint;
    new_user bigint;
    revision_context text := current_setting('imboy.workspace_member_revision', true);
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.workspace_id IS NOT DISTINCT FROM NEW.workspace_id
        AND OLD.user_id IS NOT DISTINCT FROM NEW.user_id
        AND OLD.status IS NOT DISTINCT FROM NEW.status THEN
        RETURN NEW;
    END IF;

    IF TG_OP <> 'INSERT' AND OLD.status = 'active' THEN
        old_workspace := OLD.workspace_id;
        old_user := OLD.user_id;
    END IF;
    IF TG_OP <> 'DELETE' AND NEW.status = 'active' THEN
        new_workspace := NEW.workspace_id;
        new_user := NEW.user_id;
    END IF;

    PERFORM id FROM public.workspace
    WHERE id IN (old_workspace, new_workspace) ORDER BY id FOR UPDATE;

    IF EXISTS (
        SELECT 1
        FROM (VALUES (old_workspace,old_user), (new_workspace,new_user)) AS member(workspace_id,user_id)
        WHERE revision_context IS DISTINCT FROM member.workspace_id::text || ':' || member.user_id::text
          AND (EXISTS (SELECT 1 FROM public.channel c WHERE c.workspace_id=member.workspace_id
                       AND c.scope='workspace' AND c.journal_feed_owned)
               OR EXISTS (SELECT 1 FROM public.enterprise_conversation e WHERE e.workspace_id=member.workspace_id
                          AND e.journal_cs_owned))
    ) THEN
        RAISE EXCEPTION 'prepare owned Workspace membership revision before changing eligibility'
            USING ERRCODE='55000';
    END IF;

    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE OR REPLACE FUNCTION public.fn_organization_channel_lifecycle_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.status IS NOT DISTINCT FROM NEW.status THEN
        RETURN NEW;
    END IF;
    IF current_setting('imboy.organization_lifecycle_revision', true) IS DISTINCT FROM OLD.id::text
        AND (EXISTS (
            SELECT 1 FROM public.workspace w
            JOIN public.channel c ON c.workspace_id = w.id AND c.scope = 'workspace'
            WHERE w.organization_id = OLD.id AND c.journal_feed_owned
        ) OR EXISTS (SELECT 1 FROM public.enterprise_conversation e
            WHERE e.organization_id=OLD.id AND e.journal_cs_owned)
          OR coalesce(public.fn_enterprise_nonce_authority_for_revocation(), -1) <> 0) THEN
        RAISE EXCEPTION 'prepare Organization lifecycle revision before changing Journal authority'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE OR REPLACE FUNCTION public.fn_organization_channel_member_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    old_org bigint;
    old_user bigint;
    new_org bigint;
    new_user bigint;
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.organization_id IS NOT DISTINCT FROM NEW.organization_id
        AND OLD.user_id IS NOT DISTINCT FROM NEW.user_id
        AND OLD.status IS NOT DISTINCT FROM NEW.status
        AND OLD.role IS NOT DISTINCT FROM NEW.role THEN
        RETURN NEW;
    END IF;
    IF TG_OP <> 'INSERT' AND OLD.status = 'active' THEN
        old_org := OLD.organization_id;
        old_user := OLD.user_id;
    END IF;
    IF TG_OP <> 'DELETE' AND NEW.status = 'active' THEN
        new_org := NEW.organization_id;
        new_user := NEW.user_id;
    END IF;
    PERFORM id FROM public.organization
    WHERE id IN (old_org, new_org) ORDER BY id FOR NO KEY UPDATE;
    IF EXISTS (
        SELECT 1 FROM (VALUES (old_org,old_user), (new_org,new_user)) AS m(org_id,user_id)
        WHERE m.org_id IS NOT NULL AND current_setting('imboy.organization_member_revision_' || m.org_id::text || '_' || m.user_id::text,
            true) IS DISTINCT FROM 'yes'
        AND (EXISTS (
            SELECT 1 FROM public.workspace w
            JOIN public.channel c ON c.workspace_id = w.id AND c.scope = 'workspace'
            WHERE w.organization_id = m.org_id AND c.journal_feed_owned
        ) OR EXISTS (SELECT 1 FROM public.enterprise_conversation e
            WHERE e.organization_id=m.org_id AND e.journal_cs_owned)
          OR coalesce(public.fn_enterprise_nonce_authority_for_revocation(), -1) <> 0)
    ) THEN
        RAISE EXCEPTION 'prepare Organization member revision before changing Journal authority'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE OR REPLACE FUNCTION public.fn_channel_feed_workspace_binding_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.organization_id IS DISTINCT FROM NEW.organization_id AND (EXISTS (
        SELECT 1 FROM public.channel
        WHERE workspace_id=OLD.id AND scope='workspace' AND journal_feed_owned
    ) OR EXISTS (SELECT 1 FROM public.enterprise_conversation e WHERE e.workspace_id=OLD.id
                 AND e.journal_cs_owned)) THEN
        RAISE EXCEPTION 'workspace organization binding cannot change with owned Journal resources'
            USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;
