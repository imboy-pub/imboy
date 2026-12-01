-- Down: restore the 00000267 form of fn_dv1_cancel (GRANTED/FINALIZING only).
CREATE OR REPLACE FUNCTION fn_dv1_cancel(p_key text, p_reason text)
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
DECLARE v_a record; v_key text;
BEGIN
    PERFORM pg_advisory_xact_lock(hashtextextended(p_key, 168));
    UPDATE attach_pending SET
        direct_state = 'CANCELLED', session_state = 'rejected'
        WHERE object_key = p_key
          AND direct_state IN ('GRANTED', 'FINALIZING')
          AND session_state = 'registered';
    IF NOT FOUND THEN
        RAISE EXCEPTION 'dv1 cancel illegal state' USING ERRCODE = '23510';
    END IF;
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
                    v_a.target_container, coalesce(p_reason, 'cancel'))
            ON CONFLICT (physical_key) DO NOTHING;
    END LOOP;
END;
$$;
