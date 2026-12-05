# Journal C2C Projector callback contract

## Durable ordering

1. A Journal event is accepted only after the Journal quorum has committed it.
2. The PostgreSQL callback projects one contiguous partition batch in one PG transaction.
3. The transaction locks the PG-side consumer checkpoint, validates the active immutable C2C cutover mapping, verifies any existing message identity, writes missing staging rows, and advances the PG-side checkpoint.
4. The callback returns success only after that transaction commits.
5. The Journal consumer checkpoint advances only after callback success.

A crash after PG commit but before the Journal checkpoint is safe: replay sees the PG checkpoint and verifies the existing rows byte-for-byte before returning success. A PG checkpoint ahead of its projected rows is treated as corruption and fails closed.

## Sequence mapping

For the active cutover epoch, the immutable mapping defines:

- `journal_start_seq`: first Journal sequence owned by this epoch;
- `conv_start_seq`: first legacy conversation sequence assigned to this epoch;
- `legacy_high_water_seq`: last legacy sequence observed while holding the same conversation advisory lock used by the legacy writer.

The mapping requires `conv_start_seq = legacy_high_water_seq + 1`. This MVP requires Journal start sequence 1; non-1 offset seeding is deliberately rejected.

## Idempotency and identity

Projection is at-least-once. The callback must verify message ID, sender/recipient, conversation sequence, message type/action, E2EE metadata, sender device, timestamps, reply snapshot, and original encrypted payload bytes. Existing formal/archive rows without staging evidence cannot prove a newly submitted action.

## Operational constraints

Journal and Projector remain disabled by default. PostgreSQL failure must not block Journal append or realtime delivery. Projector pool checkout, lock wait, transaction duration, batch count, and payload bytes are bounded. No PG checkpoint may advance over a sequence gap.
