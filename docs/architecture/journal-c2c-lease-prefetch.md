# Journal C2C lease preflight

## Purpose

A native WebSocket connection must acquire a bounded authorization lease for a peer conversation while PostgreSQL is healthy. The lease is held in the Cowboy connection process and is never sent to the client.

## Flow

1. Flutter sends a non-content C2C action `journal_c2c_lease` when a conversation is opened.
2. The WebSocket handler injects an internal `journal_auth_context` derived only from the authenticated connection state. Client JSON cannot set this atom-keyed field.
3. Backend reads one authoritative writable-PostgreSQL snapshot. It validates the active human user, device, session epoch, both directions of the friend relation, denylist and effective plaintext policy.
4. Only after that PG snapshot succeeds does Backend call Journal `ensure_lease_versions/3`. Missing fences may be initialized from the validated snapshot; existing active/revoked versions are never overwritten.
5. Backend signs a lease scoped to tenant, actor, peer, device, session, versions, issue time and expiry (configured by journal_lease_ttl_seconds, default 1800, maximum 36000 seconds, bounded by access-token expiry), verifies it, and caches it in the current Cowboy process.
6. The preflight request receives an ordinary SERVER_ACK. The signed proof never crosses the client boundary.

## Outage behavior

- During PostgreSQL outage, an unexpired cached lease can be verified locally and checked atomically by the Journal Ra append command.
- An expired lease is never extended from cache. A fresh issue requires authoritative PG facts and therefore fails closed during outage.
- A lease for one peer cannot authorize another peer or device/session.
- Journal quorum loss or unknown partition ownership is not permission to fall back to PostgreSQL.

## Remaining integration

This preflight/cache slice does not itself switch C2C sends. The follow-up cutover must resolve ownership from Journal, call `append_context_with_lease/4`, ACK only after quorum commit, and drive online/offline delivery from committed events. Flutter invokes preflight on conversation open for Journal-owned conversations; Backend remains the authority for ownership and lease validation. No feature flag is used.
