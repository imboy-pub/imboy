-module(enterprise_announcement_delivery_repo).

-moduledoc "公告逐目标受理、重放和失败重试的数据库事务原语。".

-export([
    claim_tx/3,
    succeed_tx/3,
    fail_tx/4,
    list_tx/4,
    find_organization_message_tx/3,
    page_organization_messages_tx/4
]).

-type key() :: {
    pos_integer(), pos_integer(), binary(), group | channel | organization, pos_integer()
}.

-define(KEY_WHERE,
    "system_id=$1 AND organization_id=$2 AND announcement_id=$3 AND target_type=$4 AND target_id=$5"
).
-define(RETURNING,
    " RETURNING payload_digest,state,message_id,failure_code,retryable,"
    " to_char(finished_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.USZ') AS finished_at"
).
-define(ORGANIZATION_MESSAGES,
    "SELECT announcement_id,system_id,message_id,finished_at"
    " FROM public.enterprise_announcement_delivery WHERE organization_id=$1"
    " AND target_type='organization' AND state='succeeded'"
).

%% Authenticate and authorize inside the same transaction before claiming. A
%% claimed row must be finished before commit, together with the message and
%% notification facts on success.
-spec claim_tx(any(), key(), binary()) ->
    {ok, claimed | {replay, map()}} | {error, term()}.
claim_tx(Conn, Key, Digest) when is_binary(Digest), byte_size(Digest) =:= 32 ->
    Params = key_params(Key),
    Sql = <<
        "INSERT INTO public.enterprise_announcement_delivery"
        " (system_id,organization_id,announcement_id,target_type,target_id,payload_digest,state)"
        " VALUES ($1,$2,$3,$4,$5,$6,'pending') ON CONFLICT DO NOTHING RETURNING target_id"
    >>,
    case elib_pg:query(Conn, Sql, Params ++ [Digest]) of
        {ok, [_]} -> {ok, claimed};
        {ok, []} -> existing_claim(Conn, Params, Digest);
        {error, _} = Error -> Error
    end.

existing_claim(Conn, Params, Digest) ->
    Sql = <<
        "SELECT payload_digest,state,message_id,failure_code,retryable,"
        " to_char(finished_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.USZ') AS finished_at"
        " FROM public.enterprise_announcement_delivery WHERE ",
        ?KEY_WHERE,
        " FOR UPDATE"
    >>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [
            #{<<"payload_digest">> := Digest, <<"state">> := <<"failed">>, <<"retryable">> := true}
        ]} ->
            reopen(Conn, Params);
        {ok, [#{<<"payload_digest">> := Digest, <<"state">> := <<"pending">>}]} ->
            {error, unfinished_claim};
        {ok, [#{<<"payload_digest">> := Digest} = Row]} ->
            {ok, {replay, maps:remove(<<"payload_digest">>, Row)}};
        {ok, [_]} ->
            {error, idempotency_conflict};
        {ok, []} ->
            {error, missing_delivery};
        {error, _} = Error ->
            Error
    end.

reopen(Conn, Params) ->
    Sql = <<
        "UPDATE public.enterprise_announcement_delivery"
        " SET state='pending',failure_code=NULL,finished_at=NULL,retryable=false"
        " WHERE ",
        ?KEY_WHERE,
        " RETURNING target_id"
    >>,
    case elib_pg:query(Conn, Sql, Params) of
        {ok, [_]} -> {ok, claimed};
        {ok, []} -> {error, missing_delivery};
        {error, _} = Error -> Error
    end.

-spec succeed_tx(any(), key(), pos_integer()) -> {ok, map()} | {error, term()}.
succeed_tx(Conn, Key, MessageId) ->
    complete(
        Conn,
        Key,
        <<
            "state='succeeded',message_id=$6,finished_at=clock_timestamp()"
        >>,
        [MessageId]
    ).

-spec fail_tx(any(), key(), binary(), boolean()) -> {ok, map()} | {error, term()}.
fail_tx(Conn, Key, Reason, Retryable) ->
    complete(
        Conn,
        Key,
        <<
            "state='failed',failure_code=$6,retryable=$7,finished_at=clock_timestamp()"
        >>,
        [Reason, Retryable]
    ).

complete(Conn, Key, Assignment, Values) ->
    Sql = <<
        "UPDATE public.enterprise_announcement_delivery SET ",
        Assignment/binary,
        " WHERE ",
        ?KEY_WHERE,
        " AND state='pending'",
        ?RETURNING
    >>,
    case elib_pg:query(Conn, Sql, key_params(Key) ++ Values) of
        {ok, [Row]} -> {ok, maps:remove(<<"payload_digest">>, Row)};
        {ok, []} -> {error, missing_pending_delivery};
        {error, _} = Error -> Error
    end.

-spec list_tx(any(), pos_integer(), pos_integer(), binary()) -> {ok, [map()]} | {error, term()}.
list_tx(Conn, System, Org, Announcement) ->
    Sql = <<
        "SELECT target_type,target_id,state,message_id,failure_code,retryable,"
        " to_char(finished_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.USZ') AS finished_at"
        " FROM public.enterprise_announcement_delivery"
        " WHERE system_id=$1 AND organization_id=$2 AND announcement_id=$3 AND state<>'pending'"
        " ORDER BY target_type,target_id"
    >>,
    elib_pg:query(Conn, Sql, [System, Org, Announcement]).

%% Use only after the human reader's organization membership is verified.
-spec find_organization_message_tx(any(), pos_integer(), pos_integer()) ->
    {ok, map()} | {error, term()}.
find_organization_message_tx(Conn, OrgId, MessageId) ->
    Sql = <<
        ?ORGANIZATION_MESSAGES, " AND message_id=$2 LIMIT 2"
    >>,
    case elib_pg:query(Conn, Sql, [OrgId, MessageId]) of
        {ok, [Row]} -> {ok, Row};
        {ok, []} -> {error, not_found};
        {ok, _} -> {error, duplicate_message_reference};
        {error, _} = Error -> Error
    end.

-spec page_organization_messages_tx(
    any(), pos_integer(), pos_integer(), first | {binary(), pos_integer()}
) ->
    {ok, [map()]} | {error, term()}.
page_organization_messages_tx(Conn, OrgId, Limit, Cursor) when
    is_integer(Limit), Limit >= 1, Limit =< 100
->
    case Cursor of
        first ->
            Sql = <<?ORGANIZATION_MESSAGES, " ORDER BY finished_at DESC,message_id DESC LIMIT $2">>,
            elib_pg:query(Conn, Sql, [OrgId, Limit]);
        {FinishedAt, MessageId} ->
            Sql =
                <<?ORGANIZATION_MESSAGES,
                    " AND (finished_at,message_id) < ($3::timestamptz,$4)"
                    " ORDER BY finished_at DESC,message_id DESC LIMIT $2">>,
            elib_pg:query(Conn, Sql, [OrgId, Limit, FinishedAt, MessageId])
    end.

key_params({SystemId, OrgId, AnnouncementId, Type, TargetId}) ->
    [SystemId, OrgId, AnnouncementId, atom_to_binary(Type), TargetId].
