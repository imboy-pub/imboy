-- Safe only after the projector is stopped; the Journal devack partition
-- stream remains authoritative and can rebuild this projection from scratch.
DROP TABLE IF EXISTS public.device_sync_cursor;
