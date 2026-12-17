-- One-shot, isolated PG30 fixture only, after fixture_seed.sql. The PG owner,
-- not the RTC observer, supplies -v expected_db=... -v expected_system_id=...
-- to psql -X. Any conflict (including an existing RTC pair) aborts the seed.
\set ON_ERROR_STOP on
BEGIN;
SELECT current_database() = :'expected_db'
       AND (SELECT system_identifier::text FROM pg_control_system()) = :'expected_system_id'
       AND (SELECT count(*) FROM public."user"
            WHERE (id, account) IN ((900101, 'a5_alice'), (900102, 'a5_bob'),
                                    (900103, 'a5_carol'), (900104, 'a5_dave'))) = 4
       AS rtc_fixture_matches
\gset
\if :rtc_fixture_matches
\else
DO $$ BEGIN RAISE EXCEPTION 'RTC fixture does not match the owner-confirmed synthetic PG30 cluster'; END $$;
\endif

INSERT INTO public."user" (id, level_id, nickname, password, account, mobile, status, created_at, reg_ip, reg_cosv)
VALUES
  (900201, 1, 'rtc-a', 'lane-unusable-password', 'pg30_rtc_a', NULL, 1, now(), '127.0.0.1', ''),
  (900202, 1, 'rtc-b', 'lane-unusable-password', 'pg30_rtc_b', NULL, 1, now(), '127.0.0.1', '');

INSERT INTO public.user_device (id, user_id, device_type, device_id, device_vsn, device_name, last_login_at, last_active_at, status)
VALUES
  (88111, 900201, 'android', '88111', '1.0.0', 'rtc-a-1', now(), now(), 1),
  (88112, 900202, 'android', '88112', '1.0.0', 'rtc-b-1', now(), now(), 1);

INSERT INTO public.user_friend (id, from_user_id, to_user_id, status, created_at, updated_at)
VALUES
  (920000000201, 900201, 900202, 1, now(), now()),
  (920000000202, 900202, 900201, 1, now(), now());
COMMIT;
