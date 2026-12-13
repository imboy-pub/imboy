-module(enterprise_receipt_snapshot_repo).
-moduledoc "Read the committed enterprise receipt snapshot over an operator connection.".

-export([state/1, page/4, message_origin/2, seal/4]).
-export_type([cursor/0]).

-type cursor() :: start | {pos_integer(), binary(), pos_integer(), binary()}.

-spec state(epgsql:connection()) ->
    {ok, pg | #{epoch := pos_integer(), total := non_neg_integer(), sealed_digest => <<_:256>>}}
    | {error, security_gate_closed}.
state(Conn) ->
    Sql =
        <<"SELECT epoch, total, sealed_digest FROM public.fn_enterprise_receipt_snapshot_state()">>,
    case elib_pg:query(Conn, Sql, []) of
        {ok, [#{<<"epoch">> := null, <<"total">> := null, <<"sealed_digest">> := null}]} ->
            {ok, pg};
        {ok, [
            #{
                <<"epoch">> := Epoch,
                <<"total">> := Total,
                <<"sealed_digest">> := <<_:32/binary>> = Digest
            }
        ]} when
            is_integer(Epoch), Epoch > 0, is_integer(Total), Total >= 0, Total =< 100000
        ->
            {ok, #{epoch => Epoch, total => Total, sealed_digest => Digest}};
        {ok, [#{<<"epoch">> := Epoch, <<"total">> := Total, <<"sealed_digest">> := null}]} when
            is_integer(Epoch), Epoch > 0, is_integer(Total), Total >= 0, Total =< 100000
        ->
            {ok, #{epoch => Epoch, total => Total}};
        _ ->
            {error, security_gate_closed}
    end.

-spec seal(epgsql:connection(), pos_integer(), non_neg_integer(), binary()) ->
    ok | {error, security_gate_closed}.
seal(Conn, Epoch, Total, <<_:32/binary>> = Digest) when
    is_integer(Epoch), Epoch > 0, is_integer(Total), Total >= 0, Total =< 100000
->
    Sql = <<"SELECT public.fn_seal_enterprise_receipt_snapshot($1,$2,$3) AS sealed">>,
    case elib_pg:query(Conn, Sql, [Epoch, Total, Digest]) of
        {ok, [#{<<"sealed">> := true}]} -> ok;
        _ -> {error, security_gate_closed}
    end;
seal(_, _, _, _) ->
    {error, security_gate_closed}.

-spec page(epgsql:connection(), pos_integer(), cursor(), 1..128) ->
    {ok, [map()], cursor()} | {error, security_gate_closed}.
page(Conn, Epoch, start, Limit) when
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Limit),
    Limit > 0,
    Limit =< 128
->
    read_page(Conn, Epoch, {0, <<>>, 0, <<>>}, start, Limit);
page(Conn, Epoch, {Org, Domain, Source, Key} = Cursor, Limit) when
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Org),
    Org > 0,
    (Domain =:= <<"application">> orelse Domain =:= <<"integration_system">>),
    is_integer(Source),
    Source > 0,
    is_binary(Key),
    byte_size(Key) > 0,
    byte_size(Key) =< 128,
    is_integer(Limit),
    Limit > 0,
    Limit =< 128
->
    read_page(Conn, Epoch, Cursor, Cursor, Limit);
page(_, _, _, _) ->
    {error, security_gate_closed}.

read_page(Conn, Epoch, {Org, Domain, Source, Key}, Cursor, Limit) ->
    Sql = <<"SELECT * FROM public.fn_enterprise_receipt_snapshot_page($1,$2,$3,$4,$5,$6)">>,
    case elib_pg:query(Conn, Sql, [Epoch, Org, Domain, Source, Key, Limit]) of
        {ok, Rows} when is_list(Rows), length(Rows) =< Limit ->
            case advance(Rows, Cursor) of
                {ok, Next} -> {ok, Rows, Next};
                error -> {error, security_gate_closed}
            end;
        _ ->
            {error, security_gate_closed}
    end.

advance([], Cursor) ->
    {ok, Cursor};
advance(
    [
        #{
            <<"organization_id">> := Org,
            <<"source_kind">> := Domain,
            <<"source_id">> := Source,
            <<"idempotency_key">> := Key
        }
        | Rows
    ],
    Previous
) when
    is_integer(Org),
    Org > 0,
    (Domain =:= <<"application">> orelse Domain =:= <<"integration_system">>),
    is_integer(Source),
    Source > 0,
    is_binary(Key),
    byte_size(Key) > 0,
    byte_size(Key) =< 128
->
    Cursor = {Org, Domain, Source, Key},
    case Previous =:= start orelse Cursor > Previous of
        true -> advance(Rows, Cursor);
        false -> error
    end;
advance(_, _) ->
    error.

%% The response contributes only the message ID to the lookup. The sender
%% and target must come from the exact formal message row and origin record.
-spec message_origin(epgsql:connection(), map()) ->
    {ok, {direct | group | channel, pos_integer(), pos_integer()}}
    | {error, invalid_receipt_origin}.
message_origin(Conn, #{
    <<"organization_id">> := Org,
    <<"source_kind">> := Domain,
    <<"source_id">> := Source,
    <<"resource_type">> := Type,
    <<"resource_id">> := Id,
    <<"response_body">> := Body
}) when
    is_integer(Org),
    Org > 0,
    is_integer(Source),
    Source > 0,
    (Domain =:= <<"application">> orelse Domain =:= <<"integration_system">>),
    (Type =:= <<"enterprise_message">> orelse Type =:= <<"enterprise_channel_message">>),
    is_binary(Body),
    byte_size(Body) =< 4096
->
    case response_identity(Id, Body) of
        {ok, RowId, MsgId} -> read_message_origin(Conn, Org, Domain, Source, Type, RowId, MsgId);
        error -> {error, invalid_receipt_origin}
    end;
message_origin(_, _) ->
    {error, invalid_receipt_origin}.

response_identity(Id, Body) ->
    try json:decode(Body) of
        #{<<"msg_id">> := MsgId} = Response when
            is_binary(MsgId), byte_size(MsgId) > 0, byte_size(MsgId) =< 40
        ->
            Candidate =
                case Id of
                    null -> maps:get(<<"webhook_resource_id">>, Response, undefined);
                    _ -> Id
                end,
            case
                is_integer(Candidate) andalso Candidate > 0 andalso Candidate =< 16#7fffffffffffffff
            of
                true -> {ok, Candidate, MsgId};
                false -> error
            end;
        _ ->
            error
    catch
        error:_ -> error
    end.

read_message_origin(Conn, Org, Domain, Source, Type, Id, MsgId) ->
    Sql = <<
        "WITH origin AS MATERIALIZED ("
        " SELECT conversation_kind, msg_row_id, msg_id FROM public.enterprise_message_origin"
        " WHERE organization_id=$1 AND msg_row_id=$5 AND msg_id=$6 AND non_e2ee"
        " AND (($4::text='enterprise_message' AND conversation_kind IN ('direct','group'))"
        " OR ($4::text='enterprise_channel_message' AND conversation_kind='channel'))"
        " AND (($2::text='application' AND origin_kind='enterprise_application' AND application_id=$3)"
        " OR ($2::text='integration_system' AND origin_kind='integration_system' AND integration_system_id=$3))"
        ") SELECT 'direct' AS kind, m.from_id AS actor, m.to_id AS target"
        " FROM origin o JOIN public.msg_c2c m ON m.id=o.msg_row_id AND m.msg_id=o.msg_id"
        " WHERE $4::text='enterprise_message' AND o.conversation_kind='direct'"
        " UNION ALL SELECT 'group', m.from_id, m.to_id"
        " FROM origin o JOIN public.msg_c2g m ON m.id=o.msg_row_id AND m.msg_id=o.msg_id"
        " WHERE $4::text='enterprise_message' AND o.conversation_kind='group'"
        " UNION ALL SELECT 'channel', m.from_id, m.channel_id"
        " FROM origin o JOIN public.enterprise_channel_message m"
        " ON m.id=o.msg_row_id AND m.msg_id=o.msg_id AND m.organization_id=$1"
        " WHERE $4::text='enterprise_channel_message' AND o.conversation_kind='channel' LIMIT 2"
    >>,
    case elib_pg:query(Conn, Sql, [Org, Domain, Source, Type, Id, MsgId]) of
        {ok, [#{<<"kind">> := Kind, <<"actor">> := Actor, <<"target">> := Target}]} when
            is_integer(Actor), Actor > 0, is_integer(Target), Target > 0
        ->
            origin_target(Kind, Actor, Target);
        _ ->
            {error, invalid_receipt_origin}
    end.

origin_target(<<"direct">>, Actor, Target) when Actor =/= Target ->
    {ok, {direct, Actor, Target}};
origin_target(<<"group">>, Actor, Target) ->
    {ok, {group, Actor, Target}};
origin_target(<<"channel">>, Actor, Target) ->
    {ok, {channel, Actor, Target}};
origin_target(_, _, _) ->
    {error, invalid_receipt_origin}.
