-module(organization_direct_conversation_access_ds).
-moduledoc """
Membership gate for the direct conversations of one organization.

Two ordered facts decide whether a user may take part:

* the member revision fence. Every membership mutation writes it in the Journal
  before its PostgreSQL transaction commits. Once a suspend or a removal
  commits, the next check is refused, and a check that meets an in-flight
  mutation waits for its outcome.
* the visibility start (migration 385), kept by a trigger. A message accepted
  before it is not shown: rights that are regained do not reach back.

The fence is read through Ra, so the gate keeps answering while PostgreSQL is
down. PostgreSQL is needed only to initialize a fence that does not exist yet
and to read a visibility start that is not cached yet.
""".

-export([
    admit/3, conversation_org/3, deliver/3, deliver_conversation/4, member/2, attachment_member/2
]).

-define(VISIBILITY_TTL_SECONDS, 3600).
-define(CONVERSATION_ORG_TTL_SECONDS, 86400).
-define(ELIGIBLE_TTL_SECONDS, 3600).

-type visible_since() :: unbounded | never | {since, integer()}.
-type member() :: #{
    role := binary(), revision := pos_integer(), visible_since := visible_since()
}.
-type refusal() :: revoked | organization_inactive | not_visible | unavailable.

%% @doc Both Human members must hold their rights at this moment.
-spec admit(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, #{sender := member(), peer := member()}} | {error, refusal()}.
admit(Org, Sender, Peer) when Org > 0, Sender > 0, Peer > 0, Sender =/= Peer ->
    case {member(Org, Sender), member(Org, Peer)} of
        {{ok, SenderState}, {ok, PeerState}} ->
            case lifecycle(Org) of
                ok -> {ok, #{sender => SenderState, peer => PeerState}};
                {error, _} = Error -> Error
            end;
        {{error, _} = Error, _} ->
            Error;
        {_, {error, _} = Error} ->
            Error
    end.

%% @doc May `User` receive a message of this organization that was accepted at
%% `AcceptedAtMs`? A message accepted while the member had no rights stays hidden.
-spec deliver(pos_integer(), pos_integer(), integer()) -> ok | {error, refusal()}.
deliver(Org, User, AcceptedAtMs) ->
    case member(Org, User) of
        {ok, #{visible_since := Since}} ->
            case visible(Since, AcceptedAtMs) of
                true -> lifecycle(Org);
                false -> {error, not_visible}
            end;
        {error, _} = Error ->
            Error
    end.

%% @doc Organization that owns conversation `Conv` when `Low`/`High` are its
%% two participants. Immutable rows are cached so delivery keeps answering while
%% PostgreSQL is down after the conversation has been seen once on this node.
-spec conversation_org(pos_integer(), pos_integer(), pos_integer()) ->
    {ok, pos_integer()} | not_found | {error, term()}.
conversation_org(Conv, Low, High) when
    is_integer(Conv), Conv > 0, is_integer(Low), Low > 0, is_integer(High), High > Low
->
    Key = {?MODULE, conversation_org, Conv, Low, High},
    case cached_visible_since(Key) of
        {ok, Org} when is_integer(Org), Org > 0 ->
            {ok, Org};
        _ ->
            case organization_direct_conversation_repo:pair_organization(Conv, Low, High) of
                {ok, Org} when is_integer(Org), Org > 0 ->
                    _ =
                        try
                            imboy_cache:set(Key, Org, ?CONVERSATION_ORG_TTL_SECONDS)
                        catch
                            _:_ -> ok
                        end,
                    {ok, Org};
                not_found ->
                    not_found;
                {error, _} = Error ->
                    Error;
                _ ->
                    {error, unavailable}
            end
    end;
conversation_org(_, _, _) ->
    not_found.

%% @doc Delivery gate addressed by the conversation key carried in the event.
-spec deliver_conversation(pos_integer(), pos_integer(), pos_integer(), integer()) ->
    ok | {error, refusal()}.
deliver_conversation(Conv, User, Peer, AcceptedAtMs) when
    is_integer(Conv),
    Conv > 0,
    is_integer(User),
    User > 0,
    is_integer(Peer),
    Peer > 0,
    User =/= Peer,
    is_integer(AcceptedAtMs)
->
    Low = min(User, Peer),
    High = max(User, Peer),
    case conversation_org(Conv, Low, High) of
        {ok, Org} -> deliver(Org, User, AcceptedAtMs);
        not_found -> {error, revoked};
        {error, _} -> {error, unavailable}
    end;
deliver_conversation(_, _, _, _) ->
    {error, unavailable}.

%% @doc Current rights of one member, or why the member has none.
-spec member(pos_integer(), pos_integer()) -> {ok, member()} | {error, refusal()}.
member(Org, User) when Org > 0, User > 0 ->
    case msg_journal_organization_member_revision:precondition(Org, User) of
        {ok, {_Key, Revision, Role}} ->
            visibility(Org, User, Revision, Role);
        {error, organization_membership_revoked} ->
            {error, revoked};
        {error, organization_membership_unavailable} ->
            %% No fence exists yet (or one cannot be settled): initialize it
            %% from the authoritative row under the same advisory lock.
            initialize(Org, User);
        {error, _} ->
            {error, unavailable}
    end.

%% A new attachment grant already requires PostgreSQL. Check the committed
%% membership and visibility rather than relying on a still-active Journal
%% revision to grant access to an object.
-spec attachment_member(pos_integer(), pos_integer()) -> {ok, member()} | {error, refusal()}.
attachment_member(Org, User) ->
    case organization_member_repo:find_active(Org, User, <<"role">>) of
        {ok, _} ->
            case {member(Org, User), read_visible_since(Org, User)} of
                {{ok, State}, {ok, Since}} -> {ok, State#{visible_since := Since}};
                {{error, _} = Error, _} -> Error;
                {_, {error, _} = Error} -> Error
            end;
        {error, not_found} ->
            {error, revoked};
        {error, _} ->
            {error, unavailable}
    end.

initialize(Org, User) ->
    Result = elib_pg:with_tx(fun(Conn) ->
        msg_journal_organization_member_revision:verified_tx(Conn, Org, User)
    end),
    case Result of
        {ok, {_Key, Revision, Role}} -> visibility(Org, User, Revision, Role);
        {error, organization_membership_revoked} -> {error, revoked};
        _ -> {error, unavailable}
    end.

visibility(Org, User, Revision, Role) ->
    Key = {?MODULE, visible_since, Org, User, Revision},
    case cached_visible_since(Key) of
        {ok, Since} ->
            member_state(Org, User, Revision, Role, Since);
        miss ->
            case read_visible_since(Org, User) of
                {ok, Since} ->
                    _ =
                        try
                            imboy_cache:set(Key, Since, ?VISIBILITY_TTL_SECONDS)
                        catch
                            _:_ -> ok
                        end,
                    member_state(Org, User, Revision, Role, Since);
                {error, _} = Error ->
                    Error
            end
    end.

member_state(Org, User, Revision, Role, Since) ->
    case eligible(Org, User) of
        ok -> {ok, #{role => Role, revision => Revision, visible_since => Since}};
        {error, _} = Error -> Error
    end.

%% The ordered member fence covers status changes on organization_member; the
%% workspace-guest eligibility rule is the same predicate T21 uses to create
%% conversations. Positive results are remembered for outage resilience.
eligible(Org, User) ->
    Key = {?MODULE, eligible, Org, User},
    case cached_visible_since(Key) of
        {ok, true} ->
            ok;
        _ ->
            case organization_direct_conversation_repo:actor_eligible(Org, User) of
                {ok, true} ->
                    _ =
                        try
                            imboy_cache:set(Key, true, ?ELIGIBLE_TTL_SECONDS)
                        catch
                            _:_ -> ok
                        end,
                    ok;
                {ok, false} ->
                    case lifecycle(Org) of
                        ok -> {error, revoked};
                        {error, _} = Error -> Error
                    end;
                {error, _} ->
                    {error, unavailable}
            end
    end.

cached_visible_since(Key) ->
    try imboy_cache:get(Key) of
        {ok, Value} -> {ok, Value};
        _ -> miss
    catch
        _:_ -> miss
    end.

%% Infinity is compared in SQL: the driver has no portable form for it.
read_visible_since(Org, User) ->
    Sql =
        <<
            "SELECT visible_since = 'infinity'::timestamptz AS blocked,",
            " visible_since = '-infinity'::timestamptz AS unbounded,",
            " CASE WHEN visible_since IN ('infinity'::timestamptz,'-infinity'::timestamptz)",
            " THEN NULL ELSE floor(extract(epoch FROM visible_since)*1000)::bigint END AS since_ms",
            " FROM public.organization_direct_conversation_visibility",
            " WHERE organization_id=$1 AND user_id=$2"
        >>,
    case elib_pg:query(Sql, [Org, User]) of
        {ok, [#{<<"blocked">> := true}]} ->
            {ok, never};
        {ok, [#{<<"unbounded">> := true}]} ->
            {ok, unbounded};
        {ok, [#{<<"since_ms">> := SinceMs}]} when is_integer(SinceMs) ->
            {ok, {since, SinceMs}};
        {ok, _} ->
            {error, unavailable};
        {error, _} ->
            {error, unavailable}
    end.

visible(unbounded, _AcceptedAtMs) ->
    true;
visible({since, SinceMs}, AcceptedAtMs) ->
    AcceptedAtMs >= SinceMs;
visible(never, _AcceptedAtMs) ->
    false.

lifecycle(Org) ->
    case msg_journal_organization_lifecycle_revision:precondition(Org) of
        {ok, _} ->
            ok;
        {error, organization_inactive} ->
            {error, organization_inactive};
        {error, organization_lifecycle_unavailable} ->
            initialize_lifecycle(Org);
        {error, _} ->
            {error, unavailable}
    end.

initialize_lifecycle(Org) ->
    Key = <<"organization-lifecycle:", (integer_to_binary(Org))/binary>>,
    Result = elib_pg:with_tx(fun(Conn) ->
        journal_revision_guard:verified_revision_tx(Conn, Key, fun(C) ->
            organization_repo:status_snapshot_tx(C, Org)
        end)
    end),
    %% verified_revision_tx/3 answers {ok, Revision, Value}.
    case Result of
        {ok, _Revision, <<"active">>} -> ok;
        {ok, _Revision, _} -> {error, organization_inactive};
        _ -> {error, unavailable}
    end.
