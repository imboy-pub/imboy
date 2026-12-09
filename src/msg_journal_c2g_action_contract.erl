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

Unlike the static contracts this one is switchable at the deployment level
(`imboy.c2g_action_wal`, default `false`). The lane needs every group to have a
WAL cutover record: a group without one answers a transient rejection
(`group_unavailable`) that the client retry queue would repeat forever, and its
read cursor would never advance. Flip the flag only after the cutover backfill
is complete.

A withheld key is the dormant state the client is built for: the legacy action
names stay authoritative and no new wire shape is ever produced.
""".

-export([supply/0, enabled/0, contract/0]).

-define(CONTRACT_VERSION, 1).

-spec supply() -> {ok, Contract :: map()} | {error, Reason :: term()}.
supply() ->
    case enabled() of
        true -> {ok, contract()};
        false -> {error, disabled}
    end.

-spec enabled() -> boolean().
enabled() ->
    application:get_env(imboy, c2g_action_wal, false) =:= true.

-spec contract() -> map().
contract() ->
    #{<<"journal_c2g_actions">> => ?CONTRACT_VERSION}.
