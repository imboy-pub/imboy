-module(msg_journal_send_reply).

-moduledoc """
Reply mapping for Journal WAL-only send paths.

A deterministic policy denial (`plaintext_forbidden` from lease/proof
verification) keeps its documented `policy_violation` error mapping; every
other lease/transport failure stays `service_unavailable`.
""".

-export([lease_unavailable/3, policy_violation/2]).

-spec lease_unavailable(binary(), term(), term()) -> {reply, map()}.
lease_unavailable(MsgId, _To, plaintext_forbidden) ->
    policy_violation(MsgId, <<"encrypted_message_required">>);
lease_unavailable(MsgId, To, Reason) ->
    logger:warning("Journal C2C lease unavailable: ~p", [Reason]),
    {reply, message_ds:assemble_s2c(MsgId, <<"service_unavailable">>, To)}.

-spec policy_violation(binary(), binary()) -> {reply, map()}.
policy_violation(MsgId, Reason) ->
    {reply, #{
        <<"type">> => <<"S2C">>,
        <<"id">> => MsgId,
        <<"action">> => <<"policy_violation">>,
        <<"payload">> => #{<<"reason">> => Reason},
        <<"server_ts">> => elib_dt:millisecond()
    }}.
