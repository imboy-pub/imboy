# Journal Projector Callback Contract / Journal 投影回调合同

- Status: framework scaffold only; no production PostgreSQL projection is wired.
- Module: `msg_journal_projector`.

## Callback contract / 回调合同

Configure `application:get_env(imboy, projector_callback)` to a module exporting:

```erlang
-callback project_batch(binary(), binary(), [map()]) -> ok | {error, term()}.
```

Arguments are `ConsumerId`, `PartitionKey`, and a bounded ordered list of Journal events. The callback must:

1. Validate the event schema version and event type; reject unknown durable schemas without advancing either checkpoint.
2. Apply all event rows idempotently using `event_id` as the projection identity.
3. Update a PostgreSQL-side checkpoint for `(consumer_id, partition_key)` in the **same PostgreSQL transaction** as all projection writes.
4. Return `ok` only after PostgreSQL COMMIT is confirmed. If COMMIT outcome is unknown, return an error and allow the same page to replay.
5. Avoid non-transactional side effects (push, billing, webhooks) in the projector. Those require their own outbox/consumer and idempotency.

The runner advances the Journal checkpoint only after callback `ok`. If the process crashes after PG COMMIT but before Journal checkpoint, the page is replayed; callback idempotency and the PG checkpoint make replay safe.

## Backpressure and operation / 背压与运维

- The runner reads at most `batch_size` events per partition per poll.
- Projector callback failure leaves the Journal checkpoint unchanged and records `last_error`; the next poll retries.
- PostgreSQL unavailable means projection pauses; this worker must not be on the synchronous C2C acceptance path.
- Keep `projector_callback` unset and do not start the worker until a concrete schema-aware callback has been implemented and tested.
- Journal checkpoints are not a substitute for the PostgreSQL-side transaction checkpoint; both are required to close the crash window.

## Not yet delivered / 尚未交付

- No concrete PostgreSQL callback module exists.
- No schema mapping from Journal C2C envelope to `msg_store_staging` / `msg_c2c` exists.
- No migration/read merge or offline Journal backfill exists.
- No authorization lease exists.
- No 30-minute PostgreSQL outage acceptance test exists.

Do not enable this scaffold in production or claim PostgreSQL maintenance autonomy.