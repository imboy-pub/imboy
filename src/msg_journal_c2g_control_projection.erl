-module(msg_journal_c2g_control_projection).
-moduledoc "Project immutable C2G control events in sequence order.".

-export([project/4]).

-define(MAX_BIGINT, 16#7fffffffffffffff).

-spec project(pid(), binary(), pos_integer(), map()) -> ok.
project(Conn, Partition, Seq, #{event_type := Type} = Event)
    when Type =:= <<"group.member.system.batch.v1">>; Type =:= <<"group.member.system.item.v1">> ->
    enterprise_group_system_mutation_projector:project(Conn, Partition, Seq, Event);
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.removed">>,
        payload := <<Group:64, Epoch:64, Target:64, TV:64, Actor:64, AV:64>>
    } = Event
) when is_integer(Seq), Seq > 0 ->
    Input = #{target => Target, target_version => TV, actor_version => AV},
    case imboy_journal_group_removal:event(Group, Epoch, Input, #{actor => Actor}) of
        {ok, #{partition_key := Partition} = Expected} when
            map_get(partition_seq, Event) =:= Seq; not is_map_key(partition_seq, Event)
        ->
            case maps:remove(partition_seq, Event) =:= Expected of
                true -> insert_revocation(Conn, Group, Epoch, Target, TV + 1, Seq, 2);
                false -> elib_pg:abort({rollback, invalid_c2g_control_event})
            end;
        _ ->
            elib_pg:abort({rollback, invalid_c2g_control_event})
    end;
project(Conn, Partition, Seq, #{
    event_type := <<"group.member.left">>,
    schema_version := Schema,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := <<Group:64, Epoch:64, Actor:64, Version:64>> = Payload
}) when
    (Schema =:= 1 orelse Schema =:= 2),
    Group > 0,
    Group =< ?MAX_BIGINT,
    Epoch > 0,
    Epoch =< ?MAX_BIGINT,
    Actor > 0,
    Actor =< ?MAX_BIGINT,
    Version > 0,
    Version < ?MAX_BIGINT
->
    case
        Partition =:= <<"c2gctl:", (integer_to_binary(Group))/binary>> andalso
            Producer =:= integer_to_binary(Actor) andalso
            Id =:= <<"group-leave:", (binary:encode_hex(Payload))/binary>>
    of
        true -> insert_revocation(Conn, Group, Epoch, Actor, Version + 1, Seq, Schema);
        false -> elib_pg:abort({rollback, invalid_c2g_control_event})
    end;
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.parent.revoked">>,
        payload := <<Group:64, Epoch:64, Uid:64, Version:64>>
    } = Event
) when is_integer(Seq), Seq > 0 ->
    Canonical = maps:remove(partition_seq, Event),
    case imboy_journal_parent_auth:revocation_event(Group, Epoch, Uid, Version) of
        {ok, #{partition_key := Partition} = Canonical} ->
            insert_revocation(Conn, Group, Epoch, Uid, Version + 1, Seq, 2);
        _ ->
            elib_pg:abort({rollback, invalid_c2g_parent_revocation_event})
    end;
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.admitted">>,
        payload :=
            <<Group:64, Epoch:64, Actor:64, TenantLength:8, Tenant:TenantLength/binary,
                Token/binary>>
    } = Event
) when is_integer(Seq), Seq > 0 ->
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            imboy_journal_group_auth:admission_event(Tenant, Group, Epoch, Actor, Token)
        }
    of
        {{ok, {dedicated, Tenant}}, {ok, #{partition_key := Partition, event_id := Id} = Expected}} ->
            case maps:remove(partition_seq, Event) =:= Expected of
                true -> project_channel_admission(Conn, Group, Epoch, Actor, Seq, Id, Token);
                false -> elib_pg:abort({rollback, invalid_c2g_channel_admission_event})
            end;
        _ ->
            elib_pg:abort({rollback, invalid_c2g_channel_admission_event})
    end;
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.rejoined">>,
        payload := <<Group:64, Epoch:64, Actor:64, Revoked:64, Position:64, Tenant/binary>>
    } = Event
) when is_integer(Seq), Seq > 0 ->
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            imboy_journal_group_auth:rejoin_event(Tenant, Group, Epoch, Actor, Revoked, Position)
        }
    of
        {{ok, {dedicated, Tenant}}, {ok, #{partition_key := Partition, event_id := Id} = Expected}} ->
            case maps:remove(partition_seq, Event) =:= Expected of
                true -> insert_rejoin(Conn, Group, Epoch, Actor, Revoked + 1, Position, Seq, Id);
                false -> elib_pg:abort({rollback, invalid_c2g_rejoin_event})
            end;
        _ ->
            elib_pg:abort({rollback, invalid_c2g_rejoin_event})
    end;
project(Conn, Partition, Seq, #{event_type := <<"group.member.alias.changed">>} = Event) when
    is_integer(Seq), Seq > 0
->
    case decode_alias(Partition, Event) of
        {ok, Group, Epoch, Actor, Version, Alias, Description} ->
            apply_alias(Conn, Group, Epoch, Actor, Version, Alias, Description);
        error ->
            elib_pg:abort({rollback, invalid_c2g_alias_event})
    end;
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.mute.changed">>,
        partition_key := Partition,
        partition_seq := Seq
    } = Event
) when is_integer(Seq), Seq > 0 ->
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            imboy_journal_group_auth:decode_mute_event(Event)
        }
    of
        {{ok, {dedicated, Tenant}}, {ok, Tenant, Group, Epoch, Request}} ->
            apply_mute(Conn, Group, Epoch, Request);
        _ ->
            elib_pg:abort({rollback, invalid_c2g_mute_event})
    end;
project(Conn, Partition, Seq, #{
    event_type := <<"group.encryption.enabled">>,
    schema_version := 1,
    partition_key := Partition,
    partition_seq := Seq,
    event_id := Id,
    idempotency_key := Id,
    producer_id := Producer,
    payload := <<Group:64, Epoch:64, Actor:64>> = Payload
}) when Seq > 0, Group > 0, Epoch > 0, Actor > 0 ->
    case
        Partition =:= <<"c2gctl:", (integer_to_binary(Group))/binary>> andalso
            Producer =:= integer_to_binary(Actor) andalso
            Id =:= <<"group-encrypt:", (binary:encode_hex(Payload))/binary>>
    of
        true -> msg_journal_c2g_cutover_repo:project_encryption_tx(Conn, Group, Epoch);
        false -> elib_pg:abort({rollback, invalid_c2g_encryption_event})
    end;
project(
    Conn,
    Partition,
    Seq,
    #{
        event_type := <<"group.member.role.changed">>,
        partition_key := Partition,
        partition_seq := Seq
    } = Event
) when is_integer(Seq), Seq > 0 ->
    case decode_role_change(Partition, Event) of
        {ok, Group, Epoch, Request} -> apply_role_change(Conn, Group, Epoch, Request);
        error -> elib_pg:abort({rollback, invalid_c2g_role_change_event})
    end;
project(
    Conn, Partition, Seq, #{event_type := <<"group.dissolved">>, payload := Payload} = Event
) when
    is_integer(Seq), Seq > 0, is_binary(Payload)
->
    case decode_dissolution(Partition, Event, Payload) of
        {ok, Group, Epoch, Actor, Id, Version} ->
            insert_dissolution(Conn, Group, Epoch, Actor, Seq, Id, Version);
        error ->
            elib_pg:abort({rollback, invalid_c2g_dissolution_event})
    end;
project(_, _, _, _) ->
    elib_pg:abort({rollback, invalid_c2g_control_event}).

decode_alias(Partition, #{payload := Payload} = Event) when byte_size(Payload) =< 4096 ->
    try
        {Tenant, Group, Epoch, Actor, Version, RequestId, Alias, Description} =
            binary_to_term(Payload, [safe]),
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        Request = #{request_id => RequestId, alias => Alias, description => Description},
        {ok, #{partition_key := Partition} = Expected} =
            imboy_journal_group_auth:alias_event(Tenant, Group, Epoch, Actor, Version, Request),
        true = maps:remove(partition_seq, Event) =:= Expected,
        {ok, Group, Epoch, Actor, Version, Alias, Description}
    catch
        error:_ -> error
    end;
decode_alias(_, _) ->
    error.

apply_alias(Conn, Group, Epoch, Actor, Version, Alias, Description) ->
    Sql = <<"SELECT public.fn_msg_journal_c2g_project_member_alias($1,$2,$3,$4,$5,$6) AS updated">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Actor, Version, Alias, Description]) of
        {ok, [#{<<"updated">> := true}]} ->
            ok;
        {ok, [#{<<"updated">> := false}]} ->
            elib_pg:abort({rollback, c2g_alias_generation_projection_mismatch});
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_alias_projection_failed, Reason}})
    end.

apply_mute(Conn, Group, Epoch, #{target := Target, target_version := Version, until_ms := Until}) ->
    Sql =
        <<"SELECT public.fn_msg_journal_c2g_project_member_mute($1,$2,$3,$4,$5::text::timestamptz) AS updated">>,
    Deadline =
        case Until of
            0 -> null;
            _ -> elib_dt:to_rfc3339(Until, millisecond)
        end,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Target, Version, Deadline]) of
        {ok, [#{<<"updated">> := true}]} ->
            ok;
        {ok, [#{<<"updated">> := false}]} ->
            elib_pg:abort({rollback, c2g_mute_generation_projection_mismatch});
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_mute_projection_failed, Reason}})
    end.

decode_role_change(Partition, #{payload := Payload} = Event) when
    is_binary(Payload), byte_size(Payload) =< 4096
->
    try
        {Tenant, Group, Epoch, #{kind := Kind} = Request} = binary_to_term(Payload, [safe]),
        true = Kind =:= set_role orelse Kind =:= transfer,
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok, #{partition_key := Partition} = Expected} =
            imboy_journal_group_auth:role_change_event(Tenant, Group, Epoch, Request),
        true = maps:remove(partition_seq, Event) =:= Expected,
        {ok, Group, Epoch, Request}
    catch
        error:_ -> error
    end;
decode_role_change(_, _) ->
    error.

apply_role_change(Conn, Group, Epoch, #{
    actor := Actor,
    actor_version := ActorVersion,
    target := Target,
    target_version := TargetVersion,
    kind := Kind,
    rank := Rank
}) ->
    Sql =
        <<"SELECT public.fn_msg_journal_c2g_project_member_role($1,$2,$3,$4,$5,$6,$7,$8) AS updated">>,
    case
        elib_pg:query(Conn, Sql, [
            Group,
            Epoch,
            Actor,
            ActorVersion,
            Target,
            TargetVersion,
            atom_to_binary(Kind),
            Rank
        ])
    of
        {ok, [#{<<"updated">> := true}]} -> ok;
        {ok, _} -> elib_pg:abort({rollback, c2g_role_change_projection_mismatch});
        {error, Reason} -> elib_pg:abort({rollback, {c2g_role_change_projection_failed, Reason}})
    end.

project_channel_admission(Conn, Group, Epoch, Actor, Seq, Id, Token) ->
    MemberId = elib_tsid:generate(group_member),
    Sql =
        <<"SELECT public.fn_msg_journal_c2g_project_channel_admission($1,$2,$3,$4,$5,$6,$7) AS revision">>,
    case elib_pg:query(Conn, Sql, [Group, Epoch, Actor, Seq, Id, Token, MemberId]) of
        {ok, [#{<<"revision">> := 0}]} ->
            ok;
        {ok, [#{<<"revision">> := Revision}]} when is_integer(Revision), Revision > 0 ->
            ok = refresh_member_count(Conn, Group),
            case
                group_parent_authority_logic:stage_channel_tx(Conn, Group, Epoch, Revision, Token)
            of
                ok ->
                    elib_pg:after_commit(Conn, {group_members, Group}, fun() ->
                        _ = group_ds:join(Actor, Group),
                        ok
                    end);
                {error, Reason} ->
                    elib_pg:abort({rollback, Reason})
            end;
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_channel_admission_projection_failed, Reason}});
        _ ->
            elib_pg:abort({rollback, c2g_channel_admission_projection_mismatch})
    end.

insert_rejoin(Conn, Group, Epoch, Actor, Version, Position, Seq, Id) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_rejoin ",
            "(group_id,cutover_epoch,user_id,member_version,journal_position,partition_seq,event_id) ",
            "SELECT fence.group_id,fence.cutover_epoch,$3,$4,$5,$6,$7 ",
            "FROM public.msg_journal_c2g_cutover fence ",
            "JOIN public.msg_journal_c2g_member_revocation prior USING (group_id,cutover_epoch) ",
            "WHERE fence.group_id=$1 AND fence.cutover_epoch=$2 AND prior.user_id=$3 ",
            "AND prior.member_version=$4::bigint-1 AND prior.partition_seq<$6 ",
            "ON CONFLICT (group_id,partition_seq) DO NOTHING">>,
    Args = [Group, Epoch, Actor, Version, Position, Seq, Id],
    case elib_pg:execute(Conn, Sql, Args) of
        {ok, 1} ->
            ok = refresh_member_count(Conn, Group),
            elib_pg:after_commit(Conn, {group_members, Group}, fun() ->
                _ = group_ds:join(Actor, Group),
                ok
            end);
        {ok, 0} ->
            verify_rejoin_replay(Conn, Args);
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_rejoin_projection_failed, Reason}})
    end.

verify_rejoin_replay(Conn, Args) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_member_rejoin ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 AND member_version=$4 ",
            "AND journal_position=$5 AND partition_seq=$6 AND event_id=$7">>,
    case elib_pg:query(Conn, Sql, Args) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        {ok, []} -> elib_pg:abort({rollback, c2g_rejoin_projection_mismatch});
        {error, Reason} -> elib_pg:abort({rollback, {c2g_rejoin_projection_failed, Reason}})
    end.

insert_revocation(Conn, Group, Epoch, Actor, NewVersion, Seq, Schema) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_member_revocation ",
            "(group_id,cutover_epoch,user_id,member_version,partition_seq) ",
            "SELECT group_id,cutover_epoch,$3,$4,$5 FROM public.msg_journal_c2g_cutover ",
            "WHERE group_id=$1 AND cutover_epoch=$2 ",
            "ON CONFLICT (group_id,partition_seq) DO NOTHING">>,
    Args = [Group, Epoch, Actor, NewVersion, Seq],
    case elib_pg:execute(Conn, Sql, Args) of
        {ok, 1} ->
            ok = refresh_member_count(Conn, Group),
            stage_leave_notice(Conn, Group, Epoch, Actor, NewVersion, Schema);
        {ok, 0} ->
            verify_replay(Conn, Args);
        {error, Reason} ->
            elib_pg:abort({rollback, {c2g_control_projection_failed, Reason}})
    end.

stage_leave_notice(_, _, _, _, _, 2) ->
    ok;
stage_leave_notice(Conn, Group, Epoch, Actor, Version, 1) ->
    case group_event_handler:stage_journal_leave_tx(Conn, Group, Epoch, Actor, Version) of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {c2g_leave_notice_projection_failed, Reason}})
    end.

refresh_member_count(Conn, Group) ->
    Sql = <<"SELECT public.fn_msg_journal_c2g_refresh_member_count($1) AS updated">>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, [#{<<"updated">> := true}]} -> ok;
        Other -> elib_pg:abort({rollback, {c2g_member_count_projection_failed, Other}})
    end.

verify_replay(Conn, Args) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_member_revocation ",
            "WHERE group_id=$1 AND cutover_epoch=$2 AND user_id=$3 ",
            "AND member_version=$4 AND partition_seq=$5">>,
    case elib_pg:query(Conn, Sql, Args) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        {ok, []} -> elib_pg:abort({rollback, c2g_control_projection_mismatch});
        {error, Reason} -> elib_pg:abort({rollback, {c2g_control_projection_failed, Reason}})
    end.

decode_dissolution(Partition, Event, Payload) ->
    try
        {Tenant, Group, Epoch, Actor} = binary_to_term(Payload, [safe]),
        {ok, {dedicated, Tenant}} = application:get_env(imboy, journal_lease_tenant),
        {ok, Expected} = imboy_journal_group_auth:dissolve_event(Tenant, Group, Epoch, Actor),
        #{event_id := Id, partition_key := Partition} = Expected,
        Version = maps:get(schema_version, Event),
        true = Version =:= 1 orelse Version =:= 2,
        true = maps:without([partition_seq], Event) =:= Expected#{schema_version := Version},
        {ok, Group, Epoch, Actor, Id, Version}
    catch
        error:_ -> error
    end.

insert_dissolution(Conn, Group, Epoch, Actor, Seq, Id, Version) ->
    Sql =
        <<"INSERT INTO public.msg_journal_c2g_dissolution ",
            "(group_id,cutover_epoch,actor_uid,partition_seq,event_id) ",
            "SELECT group_id,cutover_epoch,$3,$4,$5 FROM public.msg_journal_c2g_cutover ",
            "WHERE group_id=$1 AND cutover_epoch=$2 ON CONFLICT (group_id) DO NOTHING">>,
    Args = [Group, Epoch, Actor, Seq, Id],
    case elib_pg:execute_count(Conn, Sql, Args) of
        {ok, 1} -> apply_dissolution(Conn, Group, Epoch, Actor, Id, Version);
        {ok, 0} -> verify_dissolution_replay(Conn, Args);
        {error, Reason} -> elib_pg:abort({rollback, {c2g_dissolution_projection_failed, Reason}})
    end.

apply_dissolution(Conn, Group, Epoch, Actor, Id, Version) ->
    Recipients =
        case Version of
            1 -> dissolution_recipients(Conn, Group);
            2 -> []
        end,
    Sql = <<"UPDATE public.\"group\" SET status=-1 WHERE id=$1 AND status=1">>,
    case elib_pg:execute_count(Conn, Sql, [Group]) of
        {ok, 1} ->
            ok = group_member_ds:close_group_history_generations(Conn, Group, <<"dissolve">>),
            ok = resource_create_receipt_repo:mark_deleted_by_resource_tx(
                Conn, <<"create_group">>, Group
            ),
            ok = stage_dissolution_notice(Conn, Group, Epoch, Actor, Id, Recipients, Version),
            elib_pg:after_commit(Conn, {group_dissolved, Group}, fun() ->
                group_ds:dissolve(Group)
            end);
        Other ->
            elib_pg:abort({rollback, {c2g_dissolution_group_update_failed, Other}})
    end.

dissolution_recipients(Conn, Group) ->
    Active = msg_journal_c2g_cutover_repo:active_member_sql(<<"gm.group_id">>, <<"gm.user_id">>),
    Sql = <<
        "SELECT gm.user_id FROM public.group_member gm "
        "JOIN public.group_member_generation gg ON gg.group_id=gm.group_id "
        "AND gg.user_id=gm.user_id AND gg.end_seq IS NULL "
        "WHERE gm.group_id=$1 AND gm.status=1 AND ",
        Active/binary,
        " ORDER BY gm.user_id"
    >>,
    case elib_pg:query(Conn, Sql, [Group]) of
        {ok, Rows} -> lists:usort([Uid || #{<<"user_id">> := Uid} <- Rows]);
        Other -> elib_pg:abort({rollback, {c2g_dissolution_audience_failed, Other}})
    end.

%% Version 2 already committed the exact audience to Ra with the control event.
stage_dissolution_notice(_, _, _, _, _, _, 2) ->
    ok;
stage_dissolution_notice(Conn, Group, Epoch, Actor, Id, Recipients, 1) ->
    Payload = #{<<"gid">> => Group, <<"group_terminal_epoch">> => Epoch},
    case msg_s2c_ds:send_tx(Conn, Actor, Recipients, <<"group_dissolve">>, Payload, Id) of
        ok -> ok;
        {error, Reason} -> elib_pg:abort({rollback, {c2g_dissolution_notice_failed, Reason}})
    end.

verify_dissolution_replay(Conn, Args) ->
    Sql =
        <<"SELECT 1 AS exact FROM public.msg_journal_c2g_dissolution d ",
            "JOIN public.\"group\" g ON g.id=d.group_id AND g.status=-1 ",
            "WHERE d.group_id=$1 AND d.cutover_epoch=$2 AND d.actor_uid=$3 ",
            "AND d.partition_seq=$4 AND d.event_id=$5">>,
    case elib_pg:query(Conn, Sql, Args) of
        {ok, [#{<<"exact">> := 1}]} -> ok;
        Other -> elib_pg:abort({rollback, {c2g_dissolution_replay_mismatch, Other}})
    end.
