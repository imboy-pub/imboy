-module(attach_logic_scope_adapter).

-moduledoc """
Attachment scopes that `attach_logic` does not inline.

Today only organization direct conversations are decided here (T25: scope
`org_dm`, `scope_ref = org_dm:<orgId>:<convId>`). The caller must be a current
active non-guest member of the organization and a participant of the
conversation; the gate consumes the member revision fence and the visibility
start, so a member who lost and regained rights cannot reach attachments
created before the new visibility start.

`attach_logic` hands every scope it does not decide itself to this module,
which keeps the same fail-closed defaults (`{error, forbidden}` / `false`) for
unknown scopes: nothing falls back to the personal domain.
""".

-export([can_upload/3, authorize/3, admission_precondition/3]).

%% @doc Upload right; only scope_ref `org_dm:<orgId>:<convId>` can be granted.
-spec can_upload(integer(), binary(), binary() | undefined) -> ok | {error, forbidden}.
can_upload(Uid, <<"org_dm">>, ScopeRef) ->
    case parse_org_dm_ref(ScopeRef) of
        {ok, Org, Conv} ->
            case org_dm_participant(Uid, Org, Conv) of
                {ok, _Since} -> ok;
                false -> {error, forbidden}
            end;
        error ->
            {error, forbidden}
    end;
can_upload(_Uid, _Scope, _ScopeRef) ->
    {error, forbidden}.

%% @doc Read right re-checked before every view_url: member fence, conversation
%% participation and the visibility start against the attachment creation time.
-spec authorize(binary(), integer(), map()) -> boolean().
authorize(<<"org_dm">>, Uid, Rec) ->
    case {parse_org_dm_ref(scope_ref(Rec)), maps:get(<<"path">>, Rec, undefined)} of
        {{ok, Org, Conv}, Path} when is_binary(Path), Path =/= <<>> ->
            case org_dm_participant(Uid, Org, Conv) of
                {ok, Since} ->
                    org_dm_attachment_visible(Since, Path);
                _ ->
                    false
            end;
        _ ->
            false
    end;
authorize(_Scope, _Uid, _Rec) ->
    false.

%% New attachment send binds the exact member revision to the visibility
%% decision. The caller passes this tuple to the atomic Journal append.
-spec admission_precondition(binary(), integer(), map()) ->
    {ok, {binary(), pos_integer(), binary()}} | false.
admission_precondition(<<"org_dm">>, Uid, Rec) when is_integer(Uid), Uid > 0 ->
    case {parse_org_dm_ref(scope_ref(Rec)), maps:get(<<"path">>, Rec, undefined)} of
        {{ok, Org, Conv}, Path} when is_binary(Path), Path =/= <<>> ->
            case org_dm_participant_state(Uid, Org, Conv) of
                {ok, #{visible_since := Since, revision := Revision, role := Role}} ->
                    case org_dm_attachment_visible(Since, Path) of
                        true ->
                            %% A mutation during PG visibility inspection must
                            %% not mint a new-tenure guard for the old decision.
                            case msg_journal_organization_member_revision:precondition(Org, Uid) of
                                {ok, {_, Revision, Role} = Guard} -> {ok, Guard};
                                _ -> false
                            end;
                        false ->
                            false
                    end;
                _ ->
                    false
            end;
        _ ->
            false
    end;
admission_precondition(_, _, _) ->
    false.

parse_org_dm_ref(Ref) when is_binary(Ref) ->
    case binary:split(Ref, <<":">>, [global]) of
        [<<"org_dm">>, OrgBin, ConvBin] ->
            case {positive_decimal(OrgBin), positive_decimal(ConvBin)} of
                {{ok, Org}, {ok, Conv}} -> {ok, Org, Conv};
                _ -> error
            end;
        _ ->
            error
    end;
parse_org_dm_ref(_) ->
    error.

positive_decimal(Bin) when is_binary(Bin), byte_size(Bin) > 0, byte_size(Bin) =< 19 ->
    case re:run(Bin, <<"^[0-9]{1,19}$">>, [{capture, none}]) of
        match ->
            Value = binary_to_integer(Bin),
            case Value > 0 andalso Value =< 16#7fffffffffffffff of
                true -> {ok, Value};
                false -> error
            end;
        nomatch ->
            error
    end;
positive_decimal(_) ->
    error.

org_dm_participant(Uid, Org, Conv) ->
    case org_dm_participant_state(Uid, Org, Conv) of
        {ok, #{visible_since := Since}} -> {ok, Since};
        _ -> false
    end.

org_dm_participant_state(Uid, Org, Conv) when is_integer(Uid), Uid > 0 ->
    case organization_direct_conversation_access_ds:attachment_member(Org, Uid) of
        {ok, #{visible_since := Since} = State} when Since =/= never ->
            case organization_direct_conversation_repo:conversation_peer(Org, Conv, Uid) of
                {ok, Peer} when is_integer(Peer), Peer > 0 -> {ok, State};
                _ -> false
            end;
        _ ->
            false
    end;
org_dm_participant_state(_, _, _) ->
    false.

org_dm_attachment_visible(unbounded, _Path) ->
    true;
org_dm_attachment_visible({since, SinceMs}, Path) when is_integer(SinceMs) ->
    case attachment_ds:find_created_at_ms(Path) of
        {ok, CreatedMs} when is_integer(CreatedMs) -> CreatedMs >= SinceMs;
        _ -> false
    end;
org_dm_attachment_visible(_, _) ->
    false.

scope_ref(Rec) ->
    case maps:get(<<"scope_ref">>, Rec, undefined) of
        null -> undefined;
        V -> V
    end.
