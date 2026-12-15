-module(organization_direct_conversation_logic).
-moduledoc "User-facing organization direct conversation use cases.".

-export([ensure/3, list/4, history/5, search/6, mark_read/5]).
-export([revoke_message/4, delete_message/4]).

-define(MAX_ID, 16#7fffffffffffffff).
-define(PAGE_MAX, 100).

-spec ensure(integer(), integer(), integer()) -> {ok, map()} | {error, pos_integer(), binary()}.
ensure(Org, Actor, Peer) when
    Org > 0, Org =< ?MAX_ID, Actor > 0, Actor =< ?MAX_ID, Peer > 0, Peer =< ?MAX_ID, Actor =/= Peer
->
    First = min(Actor, Peer),
    Second = max(Actor, Peer),
    case organization_direct_conversation_ds:ensure(Org, First, Second) of
        {ok, Id} ->
            _ = organization_direct_conversation_audit:record(
                Org, Id, <<"conversation.create">>, Actor, Peer, ok, null, #{}
            ),
            {ok, #{<<"id">> => Id, <<"organization_id">> => Org, <<"peer_user_id">> => Peer}};
        {error, organization_boundary_violation} ->
            _ = organization_direct_conversation_audit:record(
                Org,
                null,
                <<"conversation.create">>,
                Actor,
                Peer,
                denied,
                <<"organization_boundary_violation">>,
                #{}
            ),
            {error, 403, <<"organization_boundary_violation">>};
        _ ->
            unavailable()
    end;
ensure(_, _, _) ->
    {error, 400, <<"invalid_request">>}.

%% @doc Conversations of the caller in one organization, newest first.
%% Membership is read again on every call, so a removed member sees nothing.
-spec list(integer(), integer(), integer(), integer()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
list(Org, Actor, Before, Limit0) when
    Org > 0,
    Org =< ?MAX_ID,
    Actor > 0,
    Actor =< ?MAX_ID,
    Before >= 0,
    Before =< ?MAX_ID,
    Limit0 > 0
->
    Limit = min(?PAGE_MAX, Limit0),
    case organization_direct_conversation_repo:actor_eligible(Org, Actor) of
        {ok, true} ->
            case organization_direct_conversation_repo:list_for(Org, Actor, Before, Limit + 1) of
                {ok, Rows} -> {ok, page(lists:sublist(Rows, Limit), length(Rows) > Limit)};
                {error, _} -> unavailable()
            end;
        {ok, false} ->
            _ = organization_direct_conversation_audit:record(
                Org,
                null,
                <<"conversation.list">>,
                Actor,
                null,
                denied,
                <<"organization_boundary_violation">>,
                #{}
            ),
            {error, 403, <<"organization_boundary_violation">>};
        {error, _} ->
            unavailable()
    end;
list(_, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

%% @doc Messages of one organization direct conversation, after_seq ordered.
%% Membership and the visibility start are checked on every call.
-spec history(integer(), integer(), integer(), integer(), integer()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
history(Org, Actor, Conv, AfterSeq, Limit0) when
    Org > 0,
    Org =< ?MAX_ID,
    Actor > 0,
    Actor =< ?MAX_ID,
    Conv > 0,
    Conv =< ?MAX_ID,
    AfterSeq >= 0,
    AfterSeq =< ?MAX_ID,
    Limit0 > 0
->
    Limit = min(?PAGE_MAX, Limit0),
    case read_access(Org, Actor, Conv) of
        {ok, Peer, Since} ->
            ConvKey = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
            case visible_filter(Since) of
                empty ->
                    _ = organization_direct_conversation_audit:record(
                        Org,
                        Conv,
                        <<"conversation.history">>,
                        Actor,
                        null,
                        denied,
                        <<"not_visible">>,
                        #{}
                    ),
                    {ok, history_payload(Org, Conv, [], AfterSeq, false)};
                {ok, SinceMs} ->
                    case
                        organization_direct_conversation_repo:history_page(
                            Conv, ConvKey, AfterSeq, Limit + 1, SinceMs
                        )
                    of
                        {ok, Rows} ->
                            HasMore = length(Rows) > Limit,
                            PageRows = lists:sublist(Rows, Limit),
                            Messages = [
                                messaging_logic:encode_history_msg(Actor, Row)
                             || Row <- PageRows
                            ],
                            NextSeq =
                                case Messages of
                                    [] -> AfterSeq;
                                    _ -> maps:get(<<"conv_seq">>, lists:last(Messages), AfterSeq)
                                end,
                            {ok, history_payload(Org, Conv, Messages, NextSeq, HasMore)};
                        {error, _} ->
                            unavailable()
                    end
            end;
        {error, 403, _} = Error ->
            _ = organization_direct_conversation_audit:record(
                Org,
                Conv,
                <<"conversation.history">>,
                Actor,
                null,
                denied,
                <<"organization_boundary_violation">>,
                #{}
            ),
            Error;
        {error, _, _} = Error ->
            Error
    end;
history(_, _, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

%% @doc Full-text search inside one organization direct conversation.
-spec search(integer(), integer(), integer(), binary(), integer(), integer()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
search(Org, Actor, Conv, Keyword, Limit0, Offset) when
    Org > 0,
    Org =< ?MAX_ID,
    Actor > 0,
    Actor =< ?MAX_ID,
    Conv > 0,
    Conv =< ?MAX_ID,
    is_binary(Keyword),
    byte_size(Keyword) > 0,
    byte_size(Keyword) =< 200,
    Limit0 > 0,
    Offset >= 0,
    Offset =< ?MAX_ID
->
    Limit = min(?PAGE_MAX, Limit0),
    case read_access(Org, Actor, Conv) of
        {ok, Peer, Since} ->
            ConvKey = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
            case visible_filter(Since) of
                empty ->
                    _ = organization_direct_conversation_audit:record(
                        Org,
                        Conv,
                        <<"conversation.search">>,
                        Actor,
                        null,
                        denied,
                        <<"not_visible">>,
                        #{}
                    ),
                    {ok, search_payload(Org, Conv, [], 0, Limit, Offset)};
                {ok, SinceMs} ->
                    case
                        organization_direct_conversation_repo:search_page(
                            Conv, ConvKey, Keyword, SinceMs, Limit, Offset
                        )
                    of
                        {ok, Rows, Total} ->
                            Messages = [
                                messaging_logic:encode_history_msg(Actor, Row)
                             || Row <- Rows
                            ],
                            {ok, search_payload(Org, Conv, Messages, Total, Limit, Offset)};
                        {error, _} ->
                            unavailable()
                    end
            end;
        {error, 403, _} = Error ->
            _ = organization_direct_conversation_audit:record(
                Org,
                Conv,
                <<"conversation.search">>,
                Actor,
                null,
                denied,
                <<"organization_boundary_violation">>,
                #{}
            ),
            Error;
        {error, _, _} = Error ->
            Error
    end;
search(_, _, _, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

%% @doc Mark visible messages of one organization conversation as read by the
%% caller. Read state is stored in the existing msg_read table and synced to
%% the caller's and peer's devices as a body-free S2C action.
-spec mark_read(integer(), integer(), integer(), binary(), [binary()]) ->
    {ok, map()} | {error, pos_integer(), binary()}.
mark_read(Org, Actor, Conv, Did, MsgIds) when
    Org > 0,
    Org =< ?MAX_ID,
    Actor > 0,
    Actor =< ?MAX_ID,
    Conv > 0,
    Conv =< ?MAX_ID,
    is_binary(Did),
    byte_size(Did) > 0,
    byte_size(Did) =< 128,
    is_list(MsgIds),
    MsgIds =/= [],
    length(MsgIds) =< 64
->
    case read_access(Org, Actor, Conv) of
        {ok, Peer, Since} ->
            ConvKey = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
            case visible_filter(Since) of
                empty ->
                    _ = organization_direct_conversation_audit:record(
                        Org, Conv, <<"message.read">>, Actor, Peer, denied, <<"not_visible">>, #{}
                    ),
                    {error, 403, <<"organization_boundary_violation">>};
                {ok, SinceMs} ->
                    NowMs = elib_dt:millisecond(),
                    ReadAtRfc = elib_dt:to_rfc3339(NowMs),
                    case
                        organization_direct_conversation_repo:mark_read(
                            Conv, ConvKey, Actor, Peer, Did, MsgIds, SinceMs, ReadAtRfc
                        )
                    of
                        {ok, ReadIds} ->
                            Payload = #{
                                <<"organization_id">> => Org,
                                <<"conversation_id">> => Conv,
                                <<"conversation_kind">> => <<"organization_direct">>,
                                <<"peer">> => Peer,
                                <<"msg_ids">> => ReadIds,
                                <<"read_at">> => NowMs
                            },
                            case
                                %% Read sync is for the reader's own other devices,
                                %% mirroring personal msg_c2c_logic (send only to
                                %% CurrentUid). Sending it to Peer would make the
                                %% peer's client apply Actor's read ids locally.
                                msg_s2c_ds:send(
                                    0,
                                    [Actor],
                                    <<"message_read_sync">>,
                                    <<>>,
                                    null,
                                    Payload,
                                    save
                                )
                            of
                                ok ->
                                    _ = organization_direct_conversation_audit:record(
                                        Org,
                                        Conv,
                                        <<"message.read">>,
                                        Actor,
                                        Peer,
                                        ok,
                                        null,
                                        #{<<"msg_count">> => length(ReadIds)}
                                    ),
                                    {ok, #{
                                        <<"organization_id">> => Org,
                                        <<"conversation_id">> => Conv,
                                        <<"msg_ids">> => ReadIds,
                                        <<"read_at">> => NowMs
                                    }};
                                {error, _} ->
                                    unavailable()
                            end;
                        {error, invalid_read_target} ->
                            {error, 400, <<"invalid_read_target">>};
                        {error, _} ->
                            unavailable()
                    end
            end;
        {error, 403, _} = Error ->
            _ = organization_direct_conversation_audit:record(
                Org,
                Conv,
                <<"message.read">>,
                Actor,
                null,
                denied,
                <<"organization_boundary_violation">>,
                #{}
            ),
            Error;
        {error, _, _} = Error ->
            Error
    end;
mark_read(_, _, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

-spec revoke_message(integer(), integer(), integer(), binary()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
revoke_message(Org, Actor, Conv, MsgId) ->
    message_action(Org, Actor, Conv, MsgId, revoke).

-spec delete_message(integer(), integer(), integer(), binary()) ->
    {ok, map()} | {error, pos_integer(), binary()}.
delete_message(Org, Actor, Conv, MsgId) ->
    message_action(Org, Actor, Conv, MsgId, delete).

message_action(Org, Actor, Conv, MsgId, Action) when
    is_integer(Org),
    Org > 0,
    Org =< ?MAX_ID,
    is_integer(Actor),
    Actor > 0,
    Actor =< ?MAX_ID,
    is_integer(Conv),
    Conv > 0,
    Conv =< ?MAX_ID,
    is_binary(MsgId),
    byte_size(MsgId) > 0,
    byte_size(MsgId) =< 128,
    (Action =:= revoke orelse Action =:= delete)
->
    AuditAction = audit_action(Action),
    case read_access(Org, Actor, Conv) of
        {ok, Peer, Since} ->
            case visible_filter(Since) of
                empty ->
                    audit_message_action(
                        Org, Conv, Action, Actor, Peer, MsgId, denied, <<"not_visible">>
                    ),
                    {error, 403, <<"organization_boundary_violation">>};
                {ok, SinceFilter} ->
                    SinceArg =
                        case SinceFilter of
                            unbounded -> unbounded;
                            Ms when is_integer(Ms) -> Ms
                        end,
                    ConvKey = msg_archive_repo:conv_key(<<"c2c">>, Actor, Peer),
                    case
                        organization_direct_conversation_repo:message_action(
                            Conv, ConvKey, Actor, Peer, MsgId, Action, SinceArg
                        )
                    of
                        {ok, #{duplicate := Duplicate, conv_seq := _Seq}} ->
                            Result =
                                case Duplicate of
                                    true -> duplicate;
                                    false -> ok
                                end,
                            audit_message_action(
                                Org, Conv, Action, Actor, Peer, MsgId, Result, null
                            ),
                            NowMs = elib_dt:millisecond(),
                            {ok, #{
                                <<"organization_id">> => Org,
                                <<"conversation_id">> => Conv,
                                <<"msg_id">> => MsgId,
                                <<"action">> => atom_to_binary(Action, utf8),
                                <<"duplicate">> => Duplicate,
                                action_time_key(Action) => NowMs
                            }};
                        {error, forbidden} ->
                            audit_message_action(
                                Org,
                                Conv,
                                Action,
                                Actor,
                                Peer,
                                MsgId,
                                denied,
                                <<"message_action_forbidden">>
                            ),
                            {error, 403, <<"message_action_forbidden">>};
                        {error, not_found} ->
                            audit_message_action(
                                Org,
                                Conv,
                                Action,
                                Actor,
                                Peer,
                                MsgId,
                                denied,
                                <<"message_not_found">>
                            ),
                            {error, 404, <<"message_not_found">>};
                        {error, _} ->
                            unavailable()
                    end
            end;
        {error, 403, _} = Error ->
            _ = organization_direct_conversation_audit:record(
                Org,
                Conv,
                AuditAction,
                Actor,
                null,
                denied,
                <<"organization_boundary_violation">>,
                #{<<"msg_id">> => MsgId}
            ),
            Error;
        {error, _, _} = Error ->
            Error
    end;
message_action(Org, Actor, Conv, _MsgId, Action) when
    is_integer(Org), Org > 0, is_integer(Actor), Actor > 0, is_integer(Conv), Conv > 0
->
    _ = organization_direct_conversation_audit:record(
        Org,
        Conv,
        audit_action(Action),
        Actor,
        null,
        denied,
        <<"invalid_request">>,
        #{}
    ),
    {error, 400, <<"invalid_request">>};
message_action(_, _, _, _, _) ->
    {error, 400, <<"invalid_request">>}.

audit_action(revoke) -> <<"message.revoke">>;
audit_action(delete) -> <<"message.delete">>.

action_time_key(revoke) -> <<"revoked_at">>;
action_time_key(delete) -> <<"deleted_at">>.

audit_message_action(Org, Conv, Action, Actor, Peer, MsgId, Result, Reason) ->
    _ = organization_direct_conversation_audit:record(
        Org,
        Conv,
        audit_action(Action),
        Actor,
        Peer,
        Result,
        Reason,
        #{<<"msg_id">> => MsgId}
    ),
    ok.

read_access(Org, Actor, Conv) ->
    case organization_direct_conversation_access_ds:member(Org, Actor) of
        {ok, #{visible_since := Since}} ->
            case organization_direct_conversation_repo:conversation_peer(Org, Conv, Actor) of
                {ok, Peer} when is_integer(Peer), Peer > 0 ->
                    {ok, Peer, Since};
                not_found ->
                    {error, 403, <<"organization_boundary_violation">>};
                {error, _} ->
                    unavailable()
            end;
        {error, revoked} ->
            {error, 403, <<"organization_boundary_violation">>};
        {error, organization_inactive} ->
            {error, 403, <<"organization_boundary_violation">>};
        {error, _} ->
            unavailable()
    end.

visible_filter(unbounded) -> {ok, unbounded};
visible_filter({since, Ms}) when is_integer(Ms) -> {ok, Ms};
visible_filter(never) -> empty.

history_payload(Org, Conv, Messages, NextSeq, HasMore) ->
    #{
        <<"organization_id">> => Org,
        <<"conversation_id">> => Conv,
        <<"messages">> => Messages,
        <<"next_seq">> => NextSeq,
        <<"has_more">> => HasMore
    }.

search_payload(Org, Conv, Messages, Total, Limit, Offset) ->
    #{
        <<"organization_id">> => Org,
        <<"conversation_id">> => Conv,
        <<"messages">> => Messages,
        <<"total">> => Total,
        <<"limit">> => Limit,
        <<"offset">> => Offset,
        <<"has_more">> => Offset + length(Messages) < Total
    }.

page([], _More) ->
    #{<<"list">> => [], <<"has_more">> => false, <<"cursor">> => 0};
page(Rows, More) ->
    #{
        <<"list">> => Rows,
        <<"has_more">> => More,
        <<"cursor">> => maps:get(<<"id">>, lists:last(Rows))
    }.

unavailable() ->
    {error, 503, <<"direct_conversation_unavailable">>}.
