-module(msg_journal_c2c_sequence).
-moduledoc """
Maps a Journal partition sequence into the existing C2C conversation sequence
space across a controlled cutover boundary.

The mapping is affine and immutable for one conversation:
  conv_seq = conv_start_seq + (journal_seq - journal_start_seq)
Both start values identify the first Journal event accepted under Journal
authority and its corresponding next legacy conversation sequence.
""".
-export([map/3, validate/2]).

-spec map(pos_integer(), pos_integer(), pos_integer()) -> {ok, pos_integer()} | {error, term()}.
map(JournalSeq, JournalStartSeq, ConvStartSeq) when
    is_integer(JournalSeq),
    JournalSeq > 0,
    is_integer(JournalStartSeq),
    JournalStartSeq > 0,
    is_integer(ConvStartSeq),
    ConvStartSeq > 0
->
    case JournalSeq >= JournalStartSeq of
        true -> {ok, ConvStartSeq + JournalSeq - JournalStartSeq};
        false -> {error, journal_sequence_before_cutover}
    end;
map(_, _, _) ->
    {error, invalid_sequence_mapping}.

-spec validate(pos_integer(), pos_integer()) -> ok | {error, term()}.
validate(JournalStartSeq, ConvStartSeq) when
    is_integer(JournalStartSeq),
    JournalStartSeq > 0,
    is_integer(ConvStartSeq),
    ConvStartSeq > 0
->
    ok;
validate(_, _) ->
    {error, invalid_sequence_mapping}.
