-module(msg_journal_channel_revoke_ingress).
-moduledoc "HTTP message removal for WAL-owned channels, using the authenticated device lease.".
-export([revoke/4, delete/4]).

-spec revoke(pos_integer(), pos_integer(), pos_integer(), map()) ->
    ok | {error, {integer(), binary()}}.
revoke(Channel, Message, Actor, Auth) ->
    remove(<<"revoke">>, Channel, Message, Actor, Auth).

-spec delete(pos_integer(), pos_integer(), pos_integer(), map()) ->
    ok | {error, {integer(), binary()}}.
delete(Channel, Message, Actor, Auth) ->
    remove(<<"delete">>, Channel, Message, Actor, Auth).

remove(Kind, Channel, Message, Actor, #{current_uid := Actor} = Auth) when
    is_integer(Channel),
    Channel > 0,
    Channel =< 16#7fffffffffffffff,
    is_integer(Message),
    Message > 0,
    Message =< 16#7fffffffffffffff
->
    case
        {
            msg_journal_ws_session:proof(Auth),
            msg_journal_channel_cutover:mutation_status_precondition(Channel)
        }
    of
        {{ok, #{actor := Actor} = Proof}, {ok, Fence}} ->
            Request = <<Kind/binary, ":", (integer_to_binary(Message))/binary>>,
            Body = #{<<"kind">> => Kind, <<"message_id">> => Message, <<"actor_id">> => Actor},
            result(
                Kind,
                msg_journal_channel_feed_writer:append_authorized(
                    Channel, Request, Body, [Fence], Proof, msg_journal_projector:timeout_ms()
                )
            );
        _ ->
            unavailable(Kind)
    end;
remove(_, _, _, _, _) ->
    {error, {400, <<"invalid_channel_message">>}}.

result(_, {ok, {ok, Outcome, _, _, _}, _}) when Outcome =:= committed; Outcome =:= duplicate -> ok;
result(_, {error, channel_feed_window_expired}) ->
    {error, {409, <<"channel_revoke_window_expired">>}};
result(Kind, {error, channel_feed_mutation_forbidden}) ->
    {error, {403, <<"channel_", Kind/binary, "_forbidden">>}};
result(_, {error, channel_feed_message_origin_missing}) ->
    {error, {404, <<"channel_message_not_found">>}};
result(_, {error, channel_feed_already_deleted}) ->
    {error, {404, <<"channel_message_not_found">>}};
result(Kind, _) ->
    unavailable(Kind).

unavailable(Kind) ->
    {error, {503, <<"channel_", Kind/binary, "_unavailable">>}}.
