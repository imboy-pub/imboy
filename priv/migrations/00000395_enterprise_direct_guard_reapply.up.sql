-- Reapply the application avatar branch (00000246) and enterprise direct branch
-- (00000261) lost when 00000390 recreated fn_v5_pending_session_guard.
SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '15min';
DO $guard_reapply$
DECLARE
    v_definition text;
    v_app_before text := $app_before$                IF coalesce(v_subject->>'principal','') !~ '^[1-9][0-9]*$'
                   OR coalesce(v_subject->>'org_id','') !~ '^[1-9][0-9]*$'
                   OR v_subject->>'principal' IS DISTINCT FROM v_decl->>'application_id'
                   OR v_subject->>'org_id' IS DISTINCT FROM v_decl->>'org_id' THEN$app_before$;
    v_app_after text := $app_after$                IF NOT COALESCE((
                    (coalesce(v_subject->>'principal','') ~ '^[1-9][0-9]*$'
                     AND coalesce(v_subject->>'org_id','') ~ '^[1-9][0-9]*$')
                    OR (v_subject->>'org_id' = '0' AND v_p.scope = 'public'
                        AND (coalesce(v_subject->>'principal','') ~ '^[1-9][0-9]*$'
                             OR coalesce(v_subject->>'principal','') ~* '^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$')
                        AND left(v_p.object_key, length('app' || (v_subject->>'principal') || '/avatar/'))
                            = 'app' || (v_subject->>'principal') || '/avatar/')
                ), false) OR v_subject->>'principal' IS DISTINCT FROM v_decl->>'application_id'
                  OR v_subject->>'org_id' IS DISTINCT FROM v_decl->>'org_id' THEN$app_after$;
    v_marker text := $marker$ELSIF v_subject->>'kind' = 'application' AND v_p.creator_user_id = 0 THEN$marker$;
    v_branch text := $branch$ELSIF v_subject->>'kind' = 'enterprise' AND v_p.creator_user_id = 0 THEN
                IF NOT EXISTS (
                    SELECT 1 FROM public.enterprise_asset_direct_link l
                    JOIN public.enterprise_asset e ON e.id = l.asset_id
                    WHERE l.object_key = v_p.object_key
                      AND l.asset_id::text = v_decl->>'asset_id'
                      AND l.organization_id::text = v_subject->>'org_id'
                      AND l.workspace_id::text = v_decl->>'workspace_id'
                      AND l.conversation_id::text = v_decl->>'conversation_id'
                      AND l.subject->>'kind' = v_subject->>'actor_kind'
                      AND l.subject->>'principal' = v_subject->>'principal'
                      AND l.subject->>'org_id' = v_subject->>'org_id'
                      AND l.subject->>'session_id' IS NOT DISTINCT FROM v_subject->>'session_id'
                      AND e.organization_id = l.organization_id
                      AND e.workspace_id = l.workspace_id
                      AND e.conversation_id = l.conversation_id
                      AND e.object_key = l.object_key
                      AND e.upload_registration->>'protocol' = 'direct-v1'
                      AND e.upload_registration->'subject' = l.subject
                      AND e.status = 'pending_confirm' AND e.lifecycle_state = 'live'
                      AND public.fn_eb_direct_bound_scope_lock(l.organization_id, l.workspace_id,
                          l.conversation_id, l.asset_id, l.object_key, l.subject)
                ) THEN
                    RAISE EXCEPTION 'enterprise direct subject mismatch' USING ERRCODE = '23510';
                END IF;
                v_ref := nullif(v_decl->>'scope_ref', '');
            $branch$;
BEGIN
    SELECT pg_get_functiondef('public.fn_v5_pending_session_guard()'::regprocedure) INTO v_definition;
    IF v_definition IS NULL THEN
        RAISE EXCEPTION 'missing pending session guard' USING ERRCODE = '23510';
    END IF;
    IF position(v_app_before IN v_definition) > 0 THEN
        IF length(v_definition) - length(replace(v_definition, v_app_before, '')) <> length(v_app_before) THEN
            RAISE EXCEPTION 'ambiguous pending session guard avatar branch' USING ERRCODE = '23510';
        END IF;
        v_definition := replace(v_definition, v_app_before, v_app_after);
    ELSIF position(v_app_after IN v_definition) = 0 THEN
        RAISE EXCEPTION 'unexpected pending session guard avatar branch' USING ERRCODE = '23510';
    END IF;
    IF position(v_marker IN v_definition) = 0
       OR length(v_definition) - length(replace(v_definition, v_marker, '')) <> length(v_marker)
       OR position(v_branch IN v_definition) <> 0 THEN
        RAISE EXCEPTION 'cannot safely reapply enterprise direct guard' USING ERRCODE = '23510';
    END IF;
    v_definition := replace(v_definition, v_marker, v_branch || v_marker);
    EXECUTE v_definition;
END
$guard_reapply$;
