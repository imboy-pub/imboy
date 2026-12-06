-module(msg_journal_device_cursor_contract).
-moduledoc """
journal_device_cursor manifest contract supply (M08 / C-04 方案A 冻结稿 §7).

Contract map (consumed verbatim by the Flutter device-sync sleeper activation):

    #{<<"journal_device_cursor">> => #{<<"version">> => 1, <<"partitions">> => [<<"c2c">>]}}

This is a static contract with zero instance derivation (unlike
msg_journal_id_contract): the value is compiled into this deployment's release,
so `supply/0` cannot fail in practice. The `{error, _}` shape is kept for
uniformity with the per-contract supply-merge in
app_manifest_handler:message_contracts/0 — a failing supplier only withholds
its own key, never a 500 and never a malformed manifest.

Supply timing is the deployment contract (freeze §7): migration 316 runs before
the release boots (existing expand-then-contract order), so once the contract
appears the whole chain (Journal devack ingest -> projector CAS UPSERT ->
device_sync_cursor table) is already in place. There is deliberately no feature
flag: the contract's presence IS the activation switch, and a missing key means
the Flutter device-sync machine stays dormant (zero-touch for pre-M08 clients).
""".

-export([supply/0, contract/0]).

-define(CONTRACT_VERSION, 1).
-define(PARTITIONS, [<<"c2c">>]).

-spec supply() -> {ok, Contract :: map()} | {error, Reason :: term()}.
supply() ->
    try
        {ok, contract()}
    catch
        _Class:_Reason ->
            %% 不可能路径（纯静态值）：保留 withheld 形态与逐契约合并协议一致。
            {error, contract_unavailable}
    end.

-spec contract() -> map().
contract() ->
    #{
        <<"journal_device_cursor">> => #{
            <<"version">> => ?CONTRACT_VERSION,
            <<"partitions">> => ?PARTITIONS
        }
    }.
