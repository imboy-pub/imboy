# journal_c2c_text msg_id contract & instance rotation (M08)

PLAN_ID: IMBOY_MVP03_SYNC25_WAL_ONLY_20261206 — GAP-2 / GAP-6.
Truth in code: `src/msg_journal_id_contract.erl` (this doc is the human summary).

## Contract supply (GAP-2)

`GET /api/v1/app/manifest` (`app_manifest_handler:build_manifest/0`) merges:
`"message_contracts": {"journal_c2c_text": 1, "instance_id":
"<cluster_name>@<node_name>", "message_id_prefix": "jXXXXXXXX_"}`
(X = lowercase hex).

- `instance_id` = `imboy_journal:server_id/0` (`{ClusterName, node()}`) rendered
  as `<cluster_name>@<node_name>`; deterministic, restart-stable, ≤128 bytes.
- `message_id_prefix` = `"j" ++ sha256(instance_id)[0..8 hex] ++ "_"` (10 bytes,
  `^j[0-9a-f]{8}_$`). Pure derivation: same instance ⇒ same prefix.
- Degradation: journal not started / Ra member not admission-ready / id >128 B
  ⇒ the key is **withheld** (clients fall back to the bare 20-char xid).
  Never a 500, never a malformed contract.
- The contract participates in the manifest ETag; rotation is picked up by
  `If-None-Match` clients on the next refresh.

## Client binding & instance rotation (GAP-6)

New C2C plain-text messages bind `prefix ++ candidate` (30-char msg_id) at
creation; retries keep the original full id across manifest changes
(Flutter `journal_message_contract.dart`). Rotation triggers: BEAM node rename
(vm.args), `imboy_journal.cluster_name` change, journal re-provisioning onto a
differently named node.

1. Prefix changes ⇒ NEW messages bind the new prefix; in-flight retries
   legitimately carry the old prefix.
2. The backend **never hard-rejects a foreign-instance prefix**
   (`msg_journal_id_contract:valid_namespaced_id/1` accepts any well-formed
   8-hex tag). Old-prefix retries keep landing.
3. Idempotency is rotation-immune: `msg_journal_writer:c2c_idempotency_key/3`
   and `msg_journal_c2c_event` event ids derive from the client msg_id string
   only; the same retry id maps to the same key before and after rotation.
4. Legacy bare 20-char xid stay valid forever (pre-contract clients and the
   withheld-contract fallback).

## Validation surface (lenient, GAP-6)

- WS C2C admission (`message_ds:validate_message_by_type`): **length-only**
  `≤ 40 bytes`, mirroring the existing C2G gate. Both client forms (20/30 B)
  and server-side UUIDv7 sender ids pass; only ids beyond the persistence
  budget are refused (`invalid_msgid`).
- Journal acceptance (`msg_journal_c2c_event`): unchanged — non-empty binary.
- Shape classification (`msg_journal_id_contract:msg_id_form/1`):
  `legacy_xid | namespaced | other` — advisory, not a gate.

## Length budget (why 30-char ids are safe)

Every persistence lane ≥ 40 bytes for msg_id — `msg_c2c.msg_id` /
`reply_to_msg_id`, `msg_c2g.msg_id`, `msg_s2c.msg_id`, `msg_delivery.msg_id`
(PK), `message_aux`, `forward_request.source/result_msg_id`, e2ee
`room_key_msg_id`: all `varchar(40)`; `c2c_reply_archive.reply_to_msg_id`
`varchar(50)`; `review_queue.msg_id` `text`. Journal event payload cap
`max_payload_bytes` (default 1 MiB); WS frames 2 MiB; protobuf
length-delimited `string`. 30 ≤ 40 everywhere; no migration needed.
