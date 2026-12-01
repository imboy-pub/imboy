-- V3 (B01 freeze §4 / S3S-20261130-V3): dv1 HTTP abort action support.
-- fn_dv1_cancel widens from GRANTED/FINALIZING to the full live set
-- (RESERVED/DECLARED/GRANTED/FINALIZING) so the abort action releases the
-- per-subject session quota for sessions that never reached grant.
-- RESERVED/DECLARED carry no attempts, so the staging/candidate cleanup
-- pass below is a natural no-op for them (winner attempts are never touched).
-- Expand-only: no column/table change; forward-only, contract-safe.
CREATE OR REPLACE FUNCTION fn_dv1_cancel(p_key text, p_reason text)
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
DECLARE v_a record; v_key text;
BEGIN
    PERFORM pg_advisory_xact_lock(hashtextextended(p_key, 168));
    -- 单语句双跳：分步 UPDATE 会落在 ck_dv1_direct_sync 违例态（CANCELLED
    -- 要求 session 已离 registered，反之亦然）；同语句满足 V5 guard 两跳语义。
    -- V3：RESERVED/DECLARED 亦计入 fn_dv1_quota_check 的 live 集，abort
    -- 必须能释放（无 attempt → 无清理账行，循环天然跳过）。
    UPDATE attach_pending SET
        direct_state = 'CANCELLED', session_state = 'rejected'
        WHERE object_key = p_key
          AND direct_state IN ('RESERVED', 'DECLARED', 'GRANTED', 'FINALIZING')
          AND session_state = 'registered';
    IF NOT FOUND THEN
        RAISE EXCEPTION 'dv1 cancel illegal state' USING ERRCODE = '23510';
    END IF;
    -- Lock every physical identity in the same order as attempt insertion.
    FOR v_key IN
        SELECT physical_key FROM (
            SELECT source_key AS physical_key FROM attach_direct_attempt
                WHERE object_key=p_key AND attempt_state <> 'WINNER'
            UNION
            SELECT target_key AS physical_key FROM attach_direct_attempt
                WHERE object_key=p_key AND attempt_state <> 'WINNER'
        ) keys ORDER BY physical_key
    LOOP
        PERFORM pg_advisory_xact_lock(hashtextextended(v_key,271));
    END LOOP;
    -- 物理身份先固化（全部未 WINNER attempt 的 staging+candidate）
    FOR v_a IN
        SELECT source_key, target_key, target_driver, target_namespace, target_container
            FROM attach_direct_attempt
            WHERE object_key = p_key AND attempt_state <> 'WINNER'
    LOOP
        INSERT INTO attach_direct_cleanup
            (object_key, physical_key, target_driver, target_namespace, target_container, reason)
            VALUES (p_key, v_a.source_key, v_a.target_driver, v_a.target_namespace,
                    v_a.target_container, coalesce(p_reason, 'cancel'))
            ON CONFLICT (physical_key) DO NOTHING;
        INSERT INTO attach_direct_cleanup
            (object_key, physical_key, target_driver, target_namespace, target_container, reason)
            VALUES (p_key, v_a.target_key, v_a.target_driver, v_a.target_namespace,
                    v_a.target_container, coalesce(p_reason, 'abort'))
            ON CONFLICT (physical_key) DO NOTHING;
    END LOOP;
END;
$$;
