-module(msg_journal_c2g_action_contract).
-moduledoc """
journal_c2g_actions manifest contract supply (PG30 C2G action lane).

Contract map (consumed verbatim by the Flutter group-action switch):

    #{<<"journal_c2g_actions">> => 1}

Presence tells the client that group read / revoke / edit are admitted through
the ordered Journal WAL (`journal_message_read` / `journal_message_revoke` /
`journal_message_edit`, `c2gact:` sequence) instead of the legacy PG action
path, and that the receipt arrives as `journal_action_accepted` / `_rejected`
with the business kind in `action_kind`.

The contract is always supplied: PG30 carries no business switch for it
(owner rule 2026-12-10 — no `imboy.c2g_action_wal`-style gate). The lane needs
every active group to have a WAL cutover record; a group without one answers a
transient rejection (`group_unavailable`) that the client retry queue would
repeat forever, and its read cursor would never advance. That prerequisite is
enforced operationally instead of at runtime: the pre-start
`imboy c2g-backfill` command must complete, and the startup health gate must
confirm `active groups - cutover groups = []`, before a release serves traffic.
Rollback is a binary rollback; there is no env value that withholds the key.
""".

-export([supply/0, contract/0]).

-define(CONTRACT_VERSION, 1).

-spec supply() -> {ok, Contract :: map()}.
supply() ->
    {ok, contract()}.

-spec contract() -> map().
contract() ->
    #{<<"journal_c2g_actions">> => ?CONTRACT_VERSION}.
