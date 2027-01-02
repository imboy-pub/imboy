-module(owned_group_control_ct).
-moduledoc "Real signed human controls for personal groups in the isolated CT fixture.".
-export([with_group/3, role/6, remove/4, member_status/3, await/1, send_context/3,
    dissolve/4, set_mute/5, role_state/4, expect_muted/3, control_head/1]).
-include_lib("eunit/include/eunit.hrl").
-include("group_role.hrl").

with_group(Owner, Members, Run) ->
    true = imboy_pg_connection:role_projector_ready(),
    Wal = wal_eunit_support:install([Owner | Members]),
    try
        {ok, Gid} = group_logic:add(0, Owner, 1, [integer_to_binary(U) || U <- Members]),
        {ok, Epoch} = group_member_logic:journal_group_epoch(Gid),
        true = is_integer(Epoch) andalso Epoch > 0,
        Context = #{gid => Gid, epoch => Epoch, wal => Wal},
        lists:foreach(fun(U) -> {ok, {ok, active, 1}, _} = member_status(Context, U, 5000) end,
            [Owner | Members]),
        Run(Context)
    after wal_eunit_support:cleanup(Wal) end.

signed(#{wal := #{devices := Devices}}, Uid) ->
    [Did] = [D || #{uid := U, did := D} <- Devices, U =:= Uid],
    {ok, _} = elib_pg:execute(
        <<"INSERT INTO public.user_auth_epoch(user_id,epoch,updated_at) VALUES ($1,1,now()) "
          "ON CONFLICT (user_id) DO NOTHING">>, [Uid]),
    {ok, [#{<<"epoch">> := 1}]} = elib_pg:query(
        <<"SELECT epoch FROM public.user_auth_epoch WHERE user_id=$1">>, [Uid]),
    Now = erlang:system_time(second),
    Key = config_ds:env(jwt_key, <<>>),
    true = is_binary(Key) andalso byte_size(Key) >= 32,
    Token = imboy_jwt:sign(#{<<"uid">> => Uid, <<"did">> => Did,
        <<"ep">> => 1, <<"sub">> => <<"tk">>, <<"iat">> => Now,
        <<"exp">> => Now + 300}, Key),
    Authorization = <<"Bearer ", Token/binary>>,
    {ok, #{current_uid := Uid, auth_did := Did} = Identity} =
        auth_ds:native_journal_identity(Authorization),
    {ok, Auth} = msg_journal_ws_session:authorize_http(Identity),
    {Authorization, Did, Auth}.

role(#{gid := Gid, epoch := Epoch} = Context, Actor, Target, Kind, Role, Id) ->
    {_, _, Auth} = signed(Context, Actor),
    with_projector_paused(fun() ->
        Before = control_head(Gid),
        Result = group_member_logic:role_change_http(Gid, Target, Kind, Role, Id,
            #{journal_http_auth => Auth}),
        case Result of
            {ok, #{<<"result">> := <<"committed">>, <<"journal_event_id">> := EventId,
                <<"journal_control_seq">> := SeqBin}} ->
                Seq = Before + 1,
                ?assertEqual(Seq, binary_to_integer(SeqBin)),
                ?assertEqual(Seq, control_head(Gid)),
                {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
                Request = #{actor => Actor, actor_version => 1, target => Target, target_version => 1,
                    kind => Kind, rank => ?GROUP_ROLE_RANK(Role), request_id => Id},
                {ok, #{event_id := EventId} = Expected} =
                    imboy_journal_group_auth:role_change_event(Tenant, Gid, Epoch, Request),
                ?assertEqual(Expected#{partition_seq => Seq}, control_event(Gid, Seq));
            {ok, #{<<"result">> := <<"duplicate">>, <<"journal_event_id">> := EventId,
                <<"journal_control_seq">> := SeqBin}} ->
                %% Original operation has already had its exact canonical event checked.
                %% A replay may legitimately refer to reclaimed bytes; verify identity
                %% and original sequence are still bounded by the unchanged head.
                {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
                Request = #{actor => Actor, actor_version => 1, target => Target, target_version => 1,
                    kind => Kind, rank => ?GROUP_ROLE_RANK(Role), request_id => Id},
                {ok, #{event_id := EventId}} =
                    imboy_journal_group_auth:role_change_event(Tenant, Gid, Epoch, Request),
                Seq = binary_to_integer(SeqBin),
                true = Seq > 0 andalso Seq =< Before,
                ?assertEqual(Before, control_head(Gid));
            {error, _} -> ?assertEqual(Before, control_head(Gid))
        end,
        Result
    end).

%% CT runs on its own marker PG setup and one local Journal/projector.
%% Suspend only that projector for the short current-operation capture.
%% No retention configuration, checkpoint override, mock, or replay from 1.
with_projector_paused(Run) ->
    Projector = whereis(msg_journal_projector),
    true = is_pid(Projector),
    ok = sys:suspend(Projector, 5000),
    try Run()
    after ok = sys:resume(Projector, 5000) end.

control_event(Gid, Seq) ->
    Partition = <<"c2gctl:", (integer_to_binary(Gid))/binary>>,
    {ok, {ok, [#{partition_seq := Seq} = Event]}, _} =
        imboy_journal:read_partition_page(Partition, Seq, 1, 5000),
    Event.

control_head(#{gid := Gid}) -> control_head(Gid);
control_head(Gid) ->
    Partition = <<"c2gctl:", (integer_to_binary(Gid))/binary>>,
    {ok, {{_, _}, Head}, _} = msg_journal_route_lease:partition_head(Partition, 5000),
    true = is_integer(Head) andalso Head >= 0,
    Head.

removal_projection(Gid, Target) ->
    {ok, Rows} = elib_pg:query(<<"SELECT cutover_epoch,member_version,partition_seq "
        "FROM public.msg_journal_c2g_member_revocation WHERE group_id=$1 AND user_id=$2">>,
        [Gid, Target]),
    Rows.

remove(#{gid := Gid, epoch := Epoch} = Context, Actor, Target, Version) ->
    {Authorization, Did, _} = signed(Context, Actor),
    {Result, Capture} = with_projector_paused(fun() ->
        Before = control_head(Gid),
        ?assertEqual([], removal_projection(Gid, Target)),
        R = group_member_removal_logic:remove([Target], Gid, Actor,
            #{authorization => Authorization, did => Did,
              body => #{<<"journal_member_epoch">> => Epoch,
                <<"journal_actor_version">> => 1, <<"journal_member_version">> => Version}},
            #{current_uid => Actor, current_did => Did, jwt_purpose => human}),
        case R of
            {ok, #{<<"journal_member_version">> := 2, <<"projection_pending">> := true}}
                when Version =:= 1 ->
                Seq = Before + 1,
                ?assertEqual(Seq, control_head(Gid)),
                {ok, #{event_id := EventId} = Expected} = imboy_journal_group_removal:event(
                    Gid, Epoch, #{target => Target, actor_version => 1, target_version => Version},
                    #{actor => Actor}),
                #{event_id := EventId, partition_seq := Seq, schema_version := EventVersion} = Event =
                    control_event(Gid, Seq),
                true = EventVersion =:= 1 orelse EventVersion =:= 2,
                ?assertEqual(Expected#{partition_seq => Seq, schema_version => EventVersion}, Event),
                {ok, {ok, revoked, 2}, _} = member_status(Context, Target, 5000),
                ?assertNot(group_member_ds:is_receipt_member(Gid, Target)),
                ?assertEqual([], removal_projection(Gid, Target)),
                {R, {committed, Seq}};
            {error, _} ->
                ?assertEqual(Before, control_head(Gid)),
                ?assertEqual([], removal_projection(Gid, Target)),
                {R, denied}
        end
    end),
    case Capture of
        {committed, ProjectedSeq} ->
            ok = await(fun() ->
                case removal_projection(Gid, Target) of
                    [#{<<"cutover_epoch">> := Epoch, <<"member_version">> := 2,
                        <<"partition_seq">> := ProjectedSeq}] -> true;
                    [] -> false;
                    Other -> error({ct_removal_projection_inconsistent, Other})
                end
            end),
            ?assertNot(group_member_ds:is_receipt_member(Gid, Target));
        denied -> ok
    end,
    Result.

member_status(#{gid := Gid, epoch := Epoch}, Uid, Timeout) ->
    {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
    msg_journal_route_group_read:group_member_status(Gid, Tenant, Epoch, Uid, Timeout).

send_context(#{gid := Gid, epoch := Epoch} = Context, Actor, Timeout) ->
    {_, _, Auth} = signed(Context, Actor),
    {ok, Proof} = msg_journal_ws_session:proof(Auth),
    msg_journal_route_group_read:group_send_context(Gid, Epoch, Proof, Timeout).

role_state(Gid, Owner, Uid, Role) ->
    case elib_pg:query(<<"SELECT g.owner_uid AS owner,gm.role AS role "
        "FROM public.\"group\" g JOIN public.group_member gm ON gm.group_id=g.id "
        "WHERE g.id=$1 AND gm.user_id=$2">>, [Gid, Uid]) of
        {ok, [#{<<"owner">> := Owner, <<"role">> := Role}]} -> true;
        {ok, [_]} -> false;
        Other -> error({ct_role_probe_failed, Other})
    end.

await(Check) -> await(Check, erlang:monotonic_time(millisecond) + 15000).
await(Check, Deadline) ->
    true = erlang:monotonic_time(millisecond) < Deadline,
    Result = Check(),
    true = erlang:monotonic_time(millisecond) < Deadline,
    case Result of
        true -> ok;
        false -> timer:sleep(50), await(Check, Deadline)
    end.

dissolve(#{gid := Gid, epoch := Epoch} = Context, Owner, Members, _CheckMembers) ->
    {ok, [#{<<"status">> := 1, <<"owner_uid">> := Owner}]} = elib_pg:query(
        <<"SELECT status,owner_uid FROM public.\"group\" WHERE id=$1">>, [Gid]),
    {ok, [#{<<"n">> := Count}]} = elib_pg:query(
        <<"SELECT count(*)::int AS n FROM public.group_member_generation "
          "WHERE group_id=$1 AND end_seq IS NULL AND user_id=ANY($2::bigint[])">>, [Gid, Members]),
    ?assertEqual(length(Members), Count),
    {ExpectedId, ExpectedSeq} = with_projector_paused(fun() ->
        Before = control_head(Gid),
        {ok, []} = elib_pg:query(<<"SELECT group_id FROM public.msg_journal_c2g_dissolution WHERE group_id=$1">>,
            [Gid]),
        ok = group_logic:dissolve(Owner, Gid),
        {ok, {error, group_owner_mismatch}, _} = send_context(Context, Owner, 5000),
        Partition = <<"c2g:", (integer_to_binary(Gid))/binary>>,
        {ok, {ok, {retired, Epoch}}, _} = msg_journal_route_lease:partition_owner(Partition, 5000),
        lists:foreach(fun(Uid) -> ?assertNot(group_member_ds:is_receipt_member(Gid, Uid)) end, Members),
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok, #{event_id := Id} = Expected} = imboy_journal_group_auth:dissolve_event(Tenant, Gid, Epoch, Owner),
        Seq = Before + 1,
        ?assertEqual(Seq, control_head(Gid)),
        #{event_id := Id, partition_seq := Seq, schema_version := Version} = Event = control_event(Gid, Seq),
        true = Version =:= 1 orelse Version =:= 2,
        ?assertEqual(Expected#{partition_seq => Seq, schema_version => Version}, Event),
        {ok, [#{<<"status">> := 1}]} = elib_pg:query(<<"SELECT status FROM public.\"group\" WHERE id=$1">>, [Gid]),
        {ok, []} = elib_pg:query(<<"SELECT group_id FROM public.msg_journal_c2g_dissolution WHERE group_id=$1">>,
            [Gid]),
        {Id, Seq}
    end),
    await(fun() ->
        case elib_pg:query(<<"SELECT g.status,d.cutover_epoch AS epoch,d.actor_uid AS actor,"
            "d.event_id,d.partition_seq FROM public.\"group\" g LEFT JOIN "
            "public.msg_journal_c2g_dissolution d ON d.group_id=g.id WHERE g.id=$1">>, [Gid]) of
            {ok, [#{<<"status">> := -1, <<"epoch">> := Epoch, <<"actor">> := Owner,
                <<"event_id">> := Id, <<"partition_seq">> := Seq}]}
                when Id =:= ExpectedId, Seq =:= ExpectedSeq -> true;
            {ok, [#{<<"status">> := 1, <<"epoch">> := null}]} -> false;
            Other -> error({ct_dissolution_projection_inconsistent, Other})
        end
    end),
    {ok, [#{<<"open">> := 0, <<"closed">> := Count}]} = elib_pg:query(
        <<"SELECT count(*) FILTER (WHERE end_seq IS NULL)::int AS open,"
          "count(*) FILTER (WHERE end_seq IS NOT NULL AND close_reason='dissolve')::int AS closed "
          "FROM public.group_member_generation WHERE group_id=$1 AND user_id=ANY($2::bigint[])">>,
        [Gid, Members]),
    lists:foreach(fun(Uid) ->
        ?assertNot(group_member_ds:is_receipt_member(Gid, Uid)),
        ?assertMatch({error, {403, _}}, micro_community_access_logic:guard_group_detail(Uid, Gid))
    end, Members),
    ok.

mute_deadline(Gid, Target) ->
    {ok, [#{<<"deadline">> := Deadline}]} = elib_pg:query(
        <<"SELECT CASE WHEN mute_until IS NULL THEN NULL "
          "ELSE (extract(epoch from mute_until)*1000)::bigint END AS deadline "
          "FROM public.group_member WHERE group_id=$1 AND user_id=$2">>, [Gid, Target]),
    Deadline.

set_mute(#{gid := Gid, epoch := Epoch} = Context, Owner, Target, Seconds, Id) ->
    {_, _, Auth} = signed(Context, Owner),
    JournalUntil = with_projector_paused(fun() ->
        Before = control_head(Gid),
        OldDeadline = mute_deadline(Gid, Target),
        case Seconds of
            0 -> true = is_integer(OldDeadline) andalso OldDeadline > 0;
            _ -> ?assertEqual(null, OldDeadline)
        end,
        Now = elib_dt:millisecond(),
        Request = #{<<"request_id">> => Id, <<"issued_at_ms">> => Now},
        ok = group_member_logic:mute_http(Gid, Target, Seconds, Request, Auth),
        ok = expect_muted(Context, Target, Seconds > 0),
        Until = case Seconds of 0 -> 0; _ -> Now + Seconds * 1000 end,
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        ExpectedRequest = #{actor => Owner, actor_version => 1, target => Target,
            target_version => 1, until_ms => Until, request_id => Id},
        {ok, #{event_id := EventId} = Expected} =
            imboy_journal_group_auth:mute_event(Tenant, Gid, Epoch, ExpectedRequest),
        Seq = Before + 1,
        ?assertEqual(Seq, control_head(Gid)),
        #{event_id := EventId, partition_seq := Seq} = Event = control_event(Gid, Seq),
        ?assertEqual(Expected#{partition_seq => Seq}, Event),
        ?assertEqual({ok, Tenant, Gid, Epoch, ExpectedRequest}, imboy_journal_group_auth:decode_mute_event(Event)),
        ?assertEqual(OldDeadline, mute_deadline(Gid, Target)),
        Until
    end),
    Deadline = case JournalUntil of 0 -> null; _ -> JournalUntil end,
    await(fun() -> mute_deadline(Gid, Target) =:= Deadline end).

expect_muted(Context, Target, true) ->
    {ok, {error, group_member_muted}, _} = send_context(Context, Target, 5000), ok;
expect_muted(Context, Target, false) ->
    {ok, {ok, #{member_version := 1}}, _} = send_context(Context, Target, 5000), ok.
