-- Lane a5 synthetic fixture (unique ids; dedicated lane PG only)
BEGIN;
INSERT INTO public."user" (id, level_id, nickname, password, account, mobile, status, created_at, reg_ip, reg_cosv)
VALUES
  (900101, 1, 'a5-alice', 'lane-unusable-password', 'a5_alice', NULL, 1, now(), '127.0.0.1', ''),
  (900102, 1, 'a5-bob',   'lane-unusable-password', 'a5_bob',   NULL, 1, now(), '127.0.0.1', ''),
  (900103, 1, 'a5-carol', 'lane-unusable-password', 'a5_carol', NULL, 1, now(), '127.0.0.1', ''),
  (900104, 1, 'a5-dave',  'lane-unusable-password', 'a5_dave',  NULL, 1, now(), '127.0.0.1', '')
ON CONFLICT (id) DO NOTHING;

INSERT INTO public.user_device (id, user_id, device_type, device_id, device_vsn, device_name, last_login_at, last_active_at, status)
VALUES
  (88011, 900101, 'android', '88011', '1.0.0', 'a5-alice-1', now(), now(), 1),
  (88012, 900102, 'android', '88012', '1.0.0', 'a5-bob-1',   now(), now(), 1),
  (88021, 900102, 'android', '88021', '1.0.0', 'a5-bob-2',   now(), now(), 1),
  (88013, 900103, 'android', '88013', '1.0.0', 'a5-carol-1', now(), now(), 1),
  (88014, 900104, 'android', '88014', '1.0.0', 'a5-dave-1',  now(), now(), 1)
ON CONFLICT (id) DO NOTHING;

INSERT INTO public.user_friend (id, from_user_id, to_user_id, status, created_at, updated_at)
SELECT 920000000000 + row_number() OVER (ORDER BY a.u, b.u), a.u, b.u, 1, now(), now()
FROM (VALUES (900101::bigint),(900102),(900103),(900104)) a(u)
JOIN (VALUES (900101::bigint),(900102),(900103),(900104)) b(u) ON a.u <> b.u
WHERE NOT EXISTS (SELECT 1 FROM public.user_friend f WHERE f.from_user_id=a.u AND f.to_user_id=b.u);

INSERT INTO public."group" (id, type, join_limit, content_limit, owner_uid, creator_uid, member_max, member_count, introduction, avatar, title, chat_aes_key, status, created_at, e2ee_mode, scope)
VALUES (900500000001, 1, 2, 2, 900101, 900101, 1000, 4, 'a5 pg30 matrix group', '', 'a5-matrix-group', '', 1, now(), 0, 'personal')
ON CONFLICT (id) DO NOTHING;

INSERT INTO public.group_member (id, group_id, user_id, role, is_join, status, created_at, updated_at)
VALUES
  (930000000001, 900500000001, 900101, 4, true, 1, now(), now()),
  (930000000002, 900500000001, 900102, 1, true, 1, now(), now()),
  (930000000003, 900500000001, 900103, 1, true, 1, now(), now()),
  (930000000004, 900500000001, 900104, 1, true, 1, now(), now())
ON CONFLICT (id) DO NOTHING;
COMMIT;
