-- #326：direct-staging 暂存对象回收。直接上传的 Copy 验真后，staging
-- source 永不入清理账：WINNER attempt 的暂存副本永久残留（2x 存储），
-- 删除记录只回收 finalized 对象，暂存副本连同已删音频无限期留在桶里。
--
-- 修复面：
--   1. 新函数 fn_dv1_winner_staging_reclaim：confirm 事务内与
--      fn_dv1_winner_pin 同事务调用，把该 object_key 全部 attempt 的
--      staging source 入清理账（WINNER 的 source；非 WINNER 的
--      source+candidate）。fn_dv1_tombstone_claim 的状态门继续兜底：
--      live attachment 的 candidate 与活跃会话的键永不被删，迟到 PUT
--      由 done 墓碑的周期重扫收敛。
--   2. 存量孤儿回填：终态会话（不在 RESERVED..FINALIZING 活跃集）的
--      全部 attempt 物理键缺账即入账；live attachment 的 candidate 键
--      排除（与 claim 门同口径），已删记录的 candidate 已由删除意图
--      墓碑覆盖（ON CONFLICT 跳过），其 staging 副本由此补齐。
CREATE FUNCTION fn_dv1_winner_staging_reclaim(p_key text)
RETURNS integer LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
DECLARE
    v_a record;
    v_queued integer := 0;
BEGIN
    PERFORM pg_advisory_xact_lock(hashtextextended(p_key, 168));
    FOR v_a IN
        SELECT attempt_state, source_key, target_key, target_driver,
               target_namespace, target_container
            FROM attach_direct_attempt
            WHERE object_key = p_key
            ORDER BY attempt_no
    LOOP
        -- WINNER 的 candidate 是 live attachment 的物理键，永不可入账。
        IF v_a.attempt_state <> 'WINNER' THEN
            INSERT INTO attach_direct_cleanup
                (object_key, physical_key, target_driver, target_namespace,
                 target_container, reason)
                VALUES (p_key, v_a.source_key, v_a.target_driver,
                        v_a.target_namespace, v_a.target_container,
                        'staging_reclaim')
                ON CONFLICT (physical_key) DO NOTHING;
            IF FOUND THEN v_queued := v_queued + 1; END IF;
            INSERT INTO attach_direct_cleanup
                (object_key, physical_key, target_driver, target_namespace,
                 target_container, reason)
                VALUES (p_key, v_a.target_key, v_a.target_driver,
                        v_a.target_namespace, v_a.target_container,
                        'staging_reclaim')
                ON CONFLICT (physical_key) DO NOTHING;
            IF FOUND THEN v_queued := v_queued + 1; END IF;
        ELSE
            INSERT INTO attach_direct_cleanup
                (object_key, physical_key, target_driver, target_namespace,
                 target_container, reason)
                VALUES (p_key, v_a.source_key, v_a.target_driver,
                        v_a.target_namespace, v_a.target_container,
                        'winner_staging')
                ON CONFLICT (physical_key) DO NOTHING;
            IF FOUND THEN v_queued := v_queued + 1; END IF;
        END IF;
    END LOOP;
    RETURN v_queued;
END;
$$;

INSERT INTO attach_direct_cleanup
    (object_key, physical_key, target_driver, target_namespace, target_container, reason)
SELECT a.object_key, k.physical_key, a.target_driver, a.target_namespace,
       a.target_container, 'staging_backfill'
FROM attach_direct_attempt a
JOIN attach_pending p ON p.object_key = a.object_key
CROSS JOIN LATERAL (VALUES (a.source_key), (a.target_key)) AS k(physical_key)
WHERE p.direct_state NOT IN ('RESERVED', 'DECLARED', 'GRANTED', 'FINALIZING')
  AND NOT EXISTS (
      SELECT 1 FROM attach_direct_cleanup c WHERE c.physical_key = k.physical_key)
  AND NOT EXISTS (
      SELECT 1 FROM attachment t
       WHERE t.storage_physical_key = k.physical_key
         AND t.lifecycle_state <> 'deleted')
ON CONFLICT (physical_key) DO NOTHING;
