-module(msg_journal_cs_history_http).
-moduledoc "Shared HTTP error envelope for explicitly authorized Journal history.".
-export([reply_error/2]).

-include("error_code.hrl").

-define(SEQ(Seq), (is_integer(Seq) andalso Seq > 0 andalso Seq =< 16#7fffffffffffffff)).

-spec reply_error(cowboy_req:req(), term()) -> {ok, cowboy_req:req()} | unhandled.
reply_error(Req, {sequence_reclaimed, Floor}) when ?SEQ(Floor) ->
    Details = #{reclaimed_through_seq => integer_to_binary(Floor)},
    {ok,
        elib_response:error_with_status(
            Req,
            ?ERR_CONFLICT,
            <<"cs_history_recovery_required">>,
            Details,
            ?ERR_CONFLICT
        )};
reply_error(Req, {Reason, Seq}) when
    ?SEQ(Seq),
    (Reason =:= cs_pg_history_mapping_missing orelse Reason =:= cs_pg_history_message_missing orelse
        Reason =:= cs_pg_history_unsupported_assets)
->
    Details = #{first_unresolved_seq => integer_to_binary(Seq)},
    {ok,
        elib_response:error_with_status(
            Req,
            ?ERR_CONFLICT,
            <<"cs_history_recovery_incomplete">>,
            Details,
            ?ERR_CONFLICT
        )};
reply_error(Req, cs_history_gap_unverified) ->
    {ok,
        elib_response:error_with_status(
            Req, ?ERR_CONFLICT, <<"cs_history_gap_unverified">>, ?ERR_CONFLICT
        )};
reply_error(Req, invalid_page_cursor) ->
    {ok,
        elib_response:error_with_status(
            Req, ?ERR_BAD_REQUEST, <<"invalid_page_cursor">>, ?ERR_BAD_REQUEST
        )};
reply_error(_, _) ->
    unhandled.
