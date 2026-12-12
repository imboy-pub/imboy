DO $$
BEGIN
    LOCK TABLE public.msg_journal_c2g_parent_authority_intent IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent WHERE state IN ('held','ready','published')) THEN
        RAISE EXCEPTION 'cannot remove the workspace parent fence while Journal authorization is initialized' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_organization_parent_ready ON public.organization;
DROP TRIGGER trg_organization_parent_hold ON public.organization;
DROP TRIGGER trg_organization_member_parent_ready ON public.organization_member;
DROP TRIGGER trg_organization_member_parent_hold ON public.organization_member;
DROP TRIGGER trg_workspace_parent_ready ON public.workspace;
DROP TRIGGER trg_workspace_parent_hold ON public.workspace;
DROP TRIGGER trg_workspace_member_parent_ready ON public.workspace_member;
DROP TRIGGER trg_workspace_member_parent_hold ON public.workspace_member;
DROP FUNCTION public.fn_workspace_parent_authority_fence();
