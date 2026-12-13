-module(msg_journal_s2c_notice).
-moduledoc "Admit committed S2C notification intents to the recipient WAL.".

-export([personal_notice_refresh/2, group_edit_offline_payload/2]).
-export([
    wake_due_recipients/0,
    recover_reminder_holds/0,
    hold_schedule_reminders/1,
    register_scheduled_reminders/0, register_scheduled_reminders/1
]).
-export([
    owns_action/1,
    uses_wal/1, uses_wal/2,
    append_staged/1, append_staged/2,
    deliver/2,
    projection_id/2,
    delivery_allowed/3,
    delivery_payload/3, delivery_payload/4,
    channel_publication_payload/3
]).

-define(RECIPIENT_HINT_BATCH_SIZE, 64).

-spec wake_due_recipients() -> ok | {error, term()}.
wake_due_recipients() ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            drain_due_hints(Tenant, Deadline);
        _ ->
            {error, journal_tenant_unavailable}
    end.

drain_due_hints(Tenant, Deadline) ->
    case remaining(Deadline) of
        0 ->
            {error, recipient_hint_timeout};
        Timeout ->
            case imboy_journal:due_recipient_hints(?RECIPIENT_HINT_BATCH_SIZE, Timeout) of
                {ok, {ok, Hints}, _} ->
                    case wake_hints(Hints, Tenant, Deadline) of
                        ok when length(Hints) =:= ?RECIPIENT_HINT_BATCH_SIZE ->
                            drain_due_hints(Tenant, Deadline);
                        Result ->
                            Result
                    end;
                {ok, {error, Reason}, _} ->
                    {error, Reason};
                {error, _} = Error ->
                    Error;
                {timeout, _} ->
                    {error, recipient_hint_timeout};
                _ ->
                    {error, invalid_recipient_hint_reply}
            end
    end.

wake_hints([], _, _) ->
    ok;
wake_hints([{Due, Id, Tenant, Recipient} | Rest], Tenant, Deadline) ->
    case remaining(Deadline) of
        0 ->
            {error, recipient_hint_timeout};
        _ ->
            case notify_replay_recipient(Recipient) of
                ok ->
                    case imboy_journal:complete_recipient_hint(Due, Id, remaining(Deadline)) of
                        {ok, ok, _} -> wake_hints(Rest, Tenant, Deadline);
                        {ok, {error, Reason}, _} -> {error, Reason};
                        {error, _} = Error -> Error;
                        {timeout, _} -> {error, recipient_hint_timeout};
                        _ -> {error, invalid_recipient_hint_reply}
                    end;
                {error, _} = Error ->
                    Error
            end
    end;
wake_hints(_, _, _) ->
    {error, recipient_hint_tenant_mismatch}.

notify_replay_recipient({c2c_mutation, Actor, Peer}) ->
    case imboy_syn:notify_offline_pull(Actor, notify_wal_offline_pull) of
        ok -> imboy_syn:notify_offline_pull(Peer, notify_wal_offline_pull);
        Error -> Error
    end;
notify_replay_recipient({wal_group, Recipients}) when is_list(Recipients) ->
    notify_group_replay_recipients(Recipients);
notify_replay_recipient({Kind, Recipient}) when
    (Kind =:= group_terminal orelse Kind =:= wal_recipient), is_integer(Recipient), Recipient > 0
->
    imboy_syn:notify_offline_pull(Recipient, notify_wal_offline_pull);
notify_replay_recipient(Recipient) when is_integer(Recipient), Recipient > 0 ->
    imboy_syn:notify_offline_pull(Recipient);
notify_replay_recipient(_) ->
    {error, invalid_recipient_hint}.

notify_group_replay_recipients([]) ->
    ok;
notify_group_replay_recipients([Recipient | Rest]) ->
    case notify_replay_recipient({wal_recipient, Recipient}) of
        ok -> notify_group_replay_recipients(Rest);
        Error -> Error
    end.

remaining(Deadline) ->
    max(0, Deadline - erlang:monotonic_time(millisecond)).

-spec register_scheduled_reminders() -> ok | {error, term()}.
register_scheduled_reminders() ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    case
        {
            application:get_env(imboy, journal_lease_tenant),
            group_schedule_ds:list_unregistered_reminders()
        }
    of
        {{ok, {dedicated, Tenant}}, {ok, Rows}} -> register_reminders(Rows, Tenant, Deadline);
        {_, {error, _} = Error} -> Error;
        _ -> {error, journal_tenant_unavailable}
    end.

-spec register_scheduled_reminders(binary()) -> ok | pending.
register_scheduled_reminders(ScheduleId) ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    case group_schedule_ds:list_unregistered_reminders(ScheduleId) of
        {ok, []} ->
            ok;
        {ok, Rows} ->
            case application:get_env(imboy, journal_lease_tenant) of
                {ok, {dedicated, Tenant}} ->
                    finish_schedule_registration(
                        ScheduleId, register_reminders(Rows, Tenant, Deadline)
                    );
                _ ->
                    pending
            end;
        {error, _} ->
            pending
    end.

finish_schedule_registration(ScheduleId, ok) ->
    case group_schedule_ds:list_unregistered_reminders(ScheduleId) of
        {ok, []} -> ok;
        _ -> pending
    end;
finish_schedule_registration(_, {error, _}) ->
    pending.

register_reminders([], _, _) ->
    ok;
register_reminders([#{<<"id">> := Id, <<"user_id">> := User} | Tail], Tenant, Deadline) ->
    case remaining(Deadline) of
        0 ->
            {error, reminder_registration_timeout};
        _ ->
            Append = fun(Source, Payload, Due) ->
                append_scheduled(Tenant, User, Source, Payload, Due, Deadline)
            end,
            case group_schedule_ds:register_reminder(Id, User, Append) of
                {written, _} -> register_reminders(Tail, Tenant, Deadline);
                skipped -> register_reminders(Tail, Tenant, Deadline);
                {error, _} = Error -> Error
            end
    end.

append_scheduled(Tenant, User, Source, Payload, Due, Deadline) ->
    Body = jsone:encode(#{
        <<"from_id">> => 0, <<"action">> => <<"schedule_remind">>, <<"payload">> => Payload
    }),
    case imboy_journal:append_recipient_at(Tenant, User, Source, Body, Due, remaining(Deadline)) of
        {ok, {ok, Status, _, _, _}, _} when Status =:= committed; Status =:= duplicate -> ok;
        {ok, {error, Reason}, _} -> {error, Reason};
        {error, _} = Error -> Error
    end.

-spec hold_schedule_reminders([map()]) -> ok | {error, term()}.
hold_schedule_reminders([]) ->
    ok;
hold_schedule_reminders(Rows) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
            hold_schedule_reminders(Rows, Tenant, crypto:strong_rand_bytes(16), Deadline);
        _ ->
            {error, journal_tenant_unavailable}
    end.

hold_schedule_reminders([], _, _, _) ->
    ok;
hold_schedule_reminders(
    [
        #{
            <<"id">> := Id,
            <<"user_id">> := User,
            <<"journal_registered_at">> := Registered
        }
        | Tail
    ],
    Tenant,
    Token,
    Deadline
) ->
    Source = <<"schedule-remind:", (integer_to_binary(Id))/binary>>,
    case remaining(Deadline) of
        0 ->
            {error, reminder_hold_timeout};
        Timeout ->
            case
                imboy_journal:scheduled_recipient_mutation(
                    Tenant, User, Source, hold, Token, Timeout
                )
            of
                {ok, ok, _} ->
                    hold_schedule_reminders(Tail, Tenant, Token, Deadline);
                {ok, {error, scheduled_recipient_already_due}, _} ->
                    hold_schedule_reminders(Tail, Tenant, Token, Deadline);
                {ok, {error, scheduled_recipient_not_found}, _} when Registered =:= null ->
                    hold_schedule_reminders(Tail, Tenant, Token, Deadline);
                {ok, {error, Reason}, _} ->
                    {error, Reason};
                {error, _} = Error ->
                    Error
            end
    end.

-spec recover_reminder_holds() -> ok | {error, term()}.
recover_reminder_holds() ->
    Deadline = erlang:monotonic_time(millisecond) + msg_journal_projector:timeout_ms(),
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} -> recover_hold_pages(Tenant, <<>>, Deadline);
        _ -> {error, journal_tenant_unavailable}
    end.

recover_hold_pages(Tenant, Cursor, Deadline) ->
    case remaining(Deadline) of
        0 -> {error, reminder_hold_timeout};
        Timeout -> recover_hold_page(Tenant, Cursor, Deadline, Timeout)
    end.

recover_hold_page(Tenant, Cursor, Deadline, Timeout) ->
    case imboy_journal:scheduled_recipient_holds(Tenant, Cursor, 64, Timeout) of
        {ok, {ok, Holds, Last}, _} ->
            case recover_holds(Holds, Tenant, Deadline) of
                ok when length(Holds) =:= 64, Last =/= Cursor ->
                    recover_hold_pages(Tenant, Last, Deadline);
                Result ->
                    Result
            end;
        {error, _} = Error ->
            Error
    end.

recover_holds([], _, _) ->
    ok;
recover_holds(
    [{_, {Recipient, <<"schedule-remind:", Value/binary>> = Source, Token, _}} | Tail],
    Tenant,
    Deadline
) ->
    case {reminder_id(Value), remaining(Deadline)} of
        {_, 0} ->
            {error, reminder_hold_timeout};
        {{ok, RemindId}, _} ->
            Resolve = fun(Action) ->
                case
                    imboy_journal:scheduled_recipient_mutation(
                        Tenant, Recipient, Source, Action, Token, remaining(Deadline)
                    )
                of
                    {ok, ok, _} -> ok;
                    {ok, {error, Reason}, _} -> {error, Reason};
                    {error, _} = Error -> Error
                end
            end,
            case group_schedule_ds:resolve_reminder_hold(RemindId, Recipient, Resolve) of
                {written, ok} -> recover_holds(Tail, Tenant, Deadline);
                skipped -> recover_holds(Tail, Tenant, Deadline);
                {written, {error, _} = Error} -> Error;
                {error, _} = Error -> Error
            end;
        {error, _} ->
            {error, invalid_reminder_hold_source}
    end;
recover_holds([_ | Tail], Tenant, Deadline) ->
    recover_holds(Tail, Tenant, Deadline).

reminder_id(Value) ->
    try binary_to_integer(Value) of
        Id when Id > 0, Id =< 16#7fffffffffffffff -> {ok, Id};
        _ -> error
    catch
        error:badarg -> error
    end.

-spec owns_action(term()) -> boolean().
owns_action(<<"channel_admin_added">>) -> true;
owns_action(<<"channel_admin_removed">>) -> true;
owns_action(<<"channel_admin_role_updated">>) -> true;
owns_action(<<"moment_new">>) -> true;
owns_action(<<"moment_deleted">>) -> true;
owns_action(<<"moment_at">>) -> true;
owns_action(<<"moment_comment">>) -> true;
owns_action(<<"schedule_remind">>) -> true;
owns_action(<<"channel_deleted">>) -> true;
owns_action(<<"channel_message_deleted">>) -> true;
owns_action(<<"channel_message_revoked">>) -> true;
owns_action(<<"channel_message_edited">>) -> true;
owns_action(<<"channel_message">>) -> true;
owns_action(<<"group_notice_published">>) -> true;
owns_action(<<"group_dissolve">>) -> true;
owns_action(<<"group_member_leave">>) -> true;
owns_action(<<"group_member_tenure">>) -> true;
owns_action(<<"group_member_alias">>) -> true;
owns_action(<<"group_member_mute">>) -> true;
owns_action(<<"group_member_role">>) -> true;
owns_action(<<"group_transfer">>) -> true;
owns_action(<<"apply_friend">>) -> true;
owns_action(<<"apply_friend_confirm">>) -> true;
owns_action(<<"channel_invitation_created">>) -> true;
owns_action(<<"group_edit">>) -> true;
owns_action(_) -> false.

-spec uses_wal(term()) -> boolean().
%% Other historical producers of group_member_leave remain separate from the
%% authenticated self-leave control event already appended directly in Ra.
uses_wal(<<"group_member_leave">>) -> false;
uses_wal(<<"group_member_tenure">>) -> false;
uses_wal(<<"group_member_alias">>) -> false;
uses_wal(<<"group_member_mute">>) -> false;
uses_wal(<<"group_member_role">>) -> false;
uses_wal(<<"group_transfer">>) -> false;
uses_wal(Action) -> owns_action(Action).

%% Older staged publications predate recipient generation capture. Drain only
%% those historical rows through their original PG path.
-spec uses_wal(term(), term()) -> boolean().
uses_wal(<<"channel_message">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"channel_edit_recipient">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"channel_message_edited">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"channel_edit_revision">>, Object);
        {error, _} -> true
    end;
uses_wal(Action, Payload) when
    Action =:= <<"channel_message_deleted">>;
    Action =:= <<"channel_message_revoked">>
->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"channel_delete_recipient">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"group_notice_published">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"notice_member_generation">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"group_dissolve">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"group_terminal_epoch">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"moment_comment">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"author_uid">>, Object);
        {error, _} -> true
    end;
uses_wal(Action, Payload) when
    Action =:= <<"apply_friend">>; Action =:= <<"apply_friend_confirm">>
->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"friend_notice_recipient">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"channel_invitation_created">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"invitation_notice_recipient">>, Object);
        {error, _} -> true
    end;
uses_wal(<<"group_edit">>, Payload) ->
    case decode_payload(Payload) of
        {ok, Object} -> maps:is_key(<<"group_edit_revision">>, Object);
        {error, _} -> true
    end;
uses_wal(Action, _) ->
    uses_wal(Action).

-spec projection_id(binary(), pos_integer()) -> binary().
projection_id(Id, Recipient) ->
    <<"s2c-", Digest/binary>> = msg_s2c_ds:deterministic_msg_id(Id, Recipient),
    <<"s2cw-", Digest/binary>>.

-spec delivery_allowed(binary(), map(), pos_integer()) -> {ok, boolean()} | {error, term()}.
delivery_allowed(Action, #{<<"friend_notice_recipient">> := Recipient}, To) when
    is_integer(Recipient),
    Recipient > 0,
    (Action =:= <<"apply_friend">> orelse Action =:= <<"apply_friend_confirm">>)
->
    {ok, Recipient =:= To};
delivery_allowed(Action, _, _) when
    Action =:= <<"apply_friend">>; Action =:= <<"apply_friend_confirm">>
->
    {error, invalid_friend_notice};
delivery_allowed(
    <<"channel_invitation_created">>,
    #{
        <<"invitation_notice_recipient">> := Recipient,
        <<"channel_id">> := Channel,
        <<"invitation_id">> := Id
    },
    To
) when
    is_integer(Recipient), Recipient > 0, is_binary(Channel), is_binary(Id)
->
    {ok, Recipient =:= To};
delivery_allowed(<<"channel_invitation_created">>, _, _) ->
    {error, invalid_invitation_notice};
delivery_allowed(
    <<"group_edit">>,
    #{
        <<"gid">> := Group,
        <<"notice_member_generation">> := Generation,
        <<"group_edit_epoch">> := Epoch,
        <<"group_edit_member_version">> := Version
    } = Payload,
    To
) when
    is_integer(Group),
    Group > 0,
    is_integer(Generation),
    Generation > 0,
    is_integer(Epoch),
    Epoch >= 0,
    is_integer(Version),
    Version > 0
->
    case msg_journal_c2g_cutover_repo:current_member(Group, To, Epoch, Version) of
        ok ->
            micro_community_access_ds:delivery_allowed_strict(To, #{
                <<"type">> => <<"S2C">>,
                <<"action">> => <<"group_notice_published">>,
                <<"payload">> => Payload
            });
        {error, denied} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end;
delivery_allowed(<<"group_edit">>, _, _) ->
    {error, invalid_group_edit_generation};
delivery_allowed(Action, Payload, To) when
    Action =:= <<"moment_new">>; Action =:= <<"moment_deleted">>
->
    moment_notice_revision:timeline_visible(Action, Payload, To);
delivery_allowed(
    <<"moment_comment">>,
    #{
        <<"moment_id">> := Post,
        <<"comment_id">> := Comment,
        <<"from_uid">> := Actor,
        <<"author_uid">> := Author
    },
    To
) when
    is_integer(Post),
    Post > 0,
    is_integer(Comment),
    Comment > 0,
    is_integer(Actor),
    Actor > 0,
    is_integer(Author),
    Author > 0,
    Actor =/= Author
->
    {ok, To =:= Author};
delivery_allowed(<<"moment_comment">>, _, _) ->
    {error, invalid_moment_comment_notice};
delivery_allowed(
    <<"moment_at">>,
    #{
        <<"moment_id">> := Post,
        <<"author_uid">> := Author,
        <<"visibility_witness">> := Witness
    },
    To
) when
    is_integer(Post), Post > 0, is_integer(Author), Author > 0, is_binary(Witness)
->
    moment_notice_revision:visible(Post, Author, To, Witness);
delivery_allowed(<<"moment_at">>, #{<<"moment_id">> := Post, <<"author_uid">> := Author}, To) when
    is_integer(Post), Post > 0, is_integer(Author), Author > 0
->
    moment_post_repo:mention_visible(Post, Author, To);
delivery_allowed(<<"moment_at">>, _, _) ->
    {error, invalid_recipient_notice};
delivery_allowed(
    <<"channel_message_edited">>,
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Msg,
        <<"channel_edit_recipient">> := Recipient,
        <<"channel_edit_generation">> := Generation,
        <<"channel_edit_revision">> := Revision,
        <<"content">> := Content,
        <<"edited_at">> := At
    },
    To
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Msg),
    Msg > 0,
    is_integer(Recipient),
    Recipient > 0,
    is_integer(Generation),
    Generation >= 0,
    is_binary(Revision),
    byte_size(Revision) =:= 32,
    is_binary(Content),
    is_binary(At),
    At =/= <<>>
->
    case Recipient =:= To of
        true ->
            channel_subscription_repo:edit_recipient_current(
                Channel, Msg, To, Generation, Revision
            );
        false ->
            {ok, false}
    end;
delivery_allowed(<<"channel_message_edited">>, _, _) ->
    {error, invalid_channel_edit_notice};
delivery_allowed(
    <<"channel_message_deleted">>,
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Msg,
        <<"channel_delete_recipient">> := Recipient
    } = Payload,
    To
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Msg),
    Msg > 0,
    is_integer(Recipient),
    Recipient > 0,
    map_size(Payload) =:= 3
->
    {ok, Recipient =:= To};
delivery_allowed(
    <<"channel_message_revoked">>,
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Msg,
        <<"channel_delete_recipient">> := Recipient,
        <<"revoked_by">> := Revoker,
        <<"revoked_at">> := At
    } = Payload,
    To
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Msg),
    Msg > 0,
    is_integer(Recipient),
    Recipient > 0,
    is_integer(Revoker),
    Revoker > 0,
    is_binary(At),
    At =/= <<>>,
    map_size(Payload) =:= 5
->
    {ok, Recipient =:= To};
delivery_allowed(Action, _, _) when
    Action =:= <<"channel_message_deleted">>;
    Action =:= <<"channel_message_revoked">>
->
    {error, invalid_channel_message_removal_notice};
delivery_allowed(<<"channel_deleted">>, #{<<"channel_id">> := Id} = Payload, _) when
    is_integer(Id), Id > 0, map_size(Payload) =:= 1
->
    case channel_admin_revision:channel_live(Id) of
        {ok, false} -> {ok, true};
        {ok, true} -> {error, channel_delete_not_committed};
        {error, _} = Error -> Error
    end;
delivery_allowed(<<"channel_deleted">>, _, _) ->
    {error, invalid_channel_deletion_notice};
delivery_allowed(
    <<"group_notice_published">>, #{<<"notice_member_generation">> := Generation} = Payload, To
) when
    is_integer(Generation), Generation > 0
->
    micro_community_access_ds:delivery_allowed_strict(To, #{
        <<"type">> => <<"S2C">>,
        <<"action">> => <<"group_notice_published">>,
        <<"payload">> => Payload
    });
delivery_allowed(<<"group_notice_published">>, _, _) ->
    {error, invalid_group_notice_generation};
delivery_allowed(
    <<"group_dissolve">>, #{<<"gid">> := Group, <<"group_terminal_epoch">> := Epoch} = Payload, _
) when
    is_integer(Group), Group > 0, is_integer(Epoch), Epoch > 0, map_size(Payload) =:= 2
->
    Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
    case imboy_journal:partition_owner(Partition, msg_journal_projector:timeout_ms()) of
        {ok, {ok, {retired, Epoch}}, _} -> {ok, true};
        {ok, {ok, {active, Epoch}}, _} -> {error, group_dissolution_not_committed};
        {ok, {ok, _}, _} -> {ok, false};
        _ -> {error, group_dissolution_authority_unavailable}
    end;
delivery_allowed(<<"group_dissolve">>, _, _) ->
    {error, invalid_group_dissolution_notice};
delivery_allowed(
    <<"group_member_leave">>,
    #{
        <<"gid">> := Group,
        <<"leave_uid">> := Actor,
        <<"leave_epoch">> := Epoch,
        <<"leave_version">> := Version
    },
    Actor
) when
    is_integer(Group),
    Group > 0,
    is_integer(Actor),
    Actor > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Version),
    Version > 1
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} -> current_leave_notice(Group, Tenant, Epoch, Actor, Version);
        _ -> {error, journal_tenant_unavailable}
    end;
delivery_allowed(<<"group_member_leave">>, _, _) ->
    {error, invalid_group_leave_notice};
delivery_allowed(<<"group_member_tenure">>, Payload, Recipient) ->
    try
        #{
            <<"gid">> := Group0,
            <<"user_id">> := User0,
            <<"journal_member_epoch">> := Epoch0,
            <<"journal_member_version">> := Version0
        } = Payload,
        true = map_size(Payload) =:= 4,
        Recipient = binary_to_integer(User0),
        Epoch = binary_to_integer(Epoch0),
        Version = binary_to_integer(Version0),
        Group = binary_to_integer(Group0),
        true = Group > 0 andalso Epoch > 0 andalso Version > 2,
        case
            msg_journal_c2g_cutover_repo:current_member(
                Group, Recipient, Epoch, Version
            )
        of
            ok -> {ok, true};
            {error, denied} -> {ok, false};
            {error, _} = Error -> Error
        end
    catch
        error:_ -> {error, invalid_group_tenure_notice}
    end;
delivery_allowed(<<"group_member_alias">>, Payload, Recipient) ->
    alias_notice_allowed(Payload, Recipient);
delivery_allowed(<<"group_member_mute">>, Payload, Recipient) ->
    mute_notice_allowed(Payload, Recipient);
delivery_allowed(Action, Payload, Recipient) when
    Action =:= <<"group_member_role">>; Action =:= <<"group_transfer">>
->
    case role_notice_payload(Action, Payload, Recipient) of
        {ok, Allowed} -> {ok, is_map(Allowed)};
        {error, _} = Error -> Error
    end;
delivery_allowed(Action, _, _) ->
    {ok, owns_action(Action)}.

role_notice_payload(
    Action,
    #{
        <<"gid">> := Group0,
        <<"journal_member_epoch">> := Epoch0,
        <<"journal_member_version">> := RecipientVersion0,
        <<"journal_subject_member_version">> := TargetVersion0,
        <<"journal_control_seq">> := Revision0
    } = Payload,
    Recipient
) ->
    try
        [Group, Epoch, RecipientVersion, TargetVersion, _Revision] =
            lists:map(fun positive_decimal/1, [
                Group0, Epoch0, RecipientVersion0, TargetVersion0, Revision0
            ]),
        Subjects = role_notice_subjects(Action, Payload, TargetVersion),
        check_role_notice(Group, Epoch, [{Recipient, RecipientVersion} | Subjects], Payload)
    catch
        error:_ -> {error, invalid_group_role_notice}
    end;
role_notice_payload(_, _, _) ->
    {error, invalid_group_role_notice}.

role_notice_subjects(
    <<"group_member_role">>, #{<<"user_id">> := User, <<"role">> := Role} = Payload, Version
) when
    map_size(Payload) =:= 7, is_integer(Role), Role >= 1, Role =< 5, Role =/= 4
->
    [{positive_decimal(User), Version}];
role_notice_subjects(
    <<"group_transfer">>,
    #{
        <<"from_owner_uid">> := Former,
        <<"to_owner_uid">> := Target,
        <<"journal_former_owner_version">> := FormerVersion,
        <<"former_owner_role">> := Role
    } = Payload,
    TargetVersion
) when
    map_size(Payload) =:= 9,
    Former =/= Target,
    (Role =:= 1 orelse Role =:= 5)
->
    [
        {positive_decimal(Target), TargetVersion},
        {positive_decimal(Former), positive_decimal(FormerVersion)}
    ].

check_role_notice(Group, Epoch, Members, Payload) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            case
                imboy_journal:check_group_role_notice(
                    Tenant, Group, Epoch, Members, msg_journal_projector:timeout_ms()
                )
            of
                {ok, {ok, Current}, _} when length(Current) =:= length(Members) ->
                    authorized_role_notice(Current, Payload);
                _ ->
                    {error, group_role_authority_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

authorized_role_notice([true, true], Payload) ->
    {ok, Payload};
authorized_role_notice([true, true, true], Payload) ->
    {ok, Payload};
authorized_role_notice([true, true, false], Payload) ->
    {ok,
        maps:without(
            [
                <<"from_owner_uid">>,
                <<"journal_former_owner_version">>,
                <<"former_owner_role">>
            ],
            Payload
        )};
authorized_role_notice(_, _) ->
    {ok, false}.

mute_notice_allowed(
    #{
        <<"gid">> := Group0,
        <<"user_id">> := Target0,
        <<"mute_until">> := Until,
        <<"journal_member_epoch">> := Epoch0,
        <<"journal_member_version">> := RecipientVersion0,
        <<"journal_subject_member_version">> := TargetVersion0,
        <<"journal_control_seq">> := Revision0
    } = Payload,
    Recipient
) when
    map_size(Payload) =:= 7,
    is_integer(Until),
    Until >= 0,
    Until =< 16#7fffffffffffffff
->
    try
        [Group, Target, Epoch, RecipientVersion, TargetVersion, _Revision] =
            lists:map(
                fun positive_decimal/1,
                [Group0, Target0, Epoch0, RecipientVersion0, TargetVersion0, Revision0]
            ),
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, Tenant}} ->
                case
                    imboy_journal:check_group_mute_notice(
                        Tenant,
                        Group,
                        Epoch,
                        Target,
                        TargetVersion,
                        Recipient,
                        RecipientVersion,
                        msg_journal_projector:timeout_ms()
                    )
                of
                    {ok, {ok, Allowed}, _} when is_boolean(Allowed) -> {ok, Allowed};
                    _ -> {error, group_mute_authority_unavailable}
                end;
            _ ->
                {error, journal_tenant_unavailable}
        end
    catch
        error:_ -> {error, invalid_group_mute_notice}
    end;
mute_notice_allowed(_, _) ->
    {error, invalid_group_mute_notice}.

alias_notice_allowed(
    #{
        <<"gid">> := Group0,
        <<"user_id">> := Actor0,
        <<"journal_member_epoch">> := Epoch0,
        <<"journal_member_version">> := RecipientVersion0,
        <<"journal_subject_member_version">> := ActorVersion0,
        <<"journal_control_seq">> := Revision0,
        <<"alias">> := Alias,
        <<"description">> := Description
    } = Payload,
    Recipient
) when map_size(Payload) =:= 8, is_binary(Alias), is_binary(Description) ->
    try
        [Group, Actor, Epoch, RecipientVersion, ActorVersion, _Revision] =
            lists:map(
                fun positive_decimal/1,
                [Group0, Actor0, Epoch0, RecipientVersion0, ActorVersion0, Revision0]
            ),
        case application:get_env(imboy, journal_lease_tenant) of
            {ok, {dedicated, Tenant}} ->
                Timeout = msg_journal_projector:timeout_ms(),
                case
                    imboy_journal:check_group_alias_notice(
                        Tenant,
                        Group,
                        Epoch,
                        Actor,
                        ActorVersion,
                        Recipient,
                        RecipientVersion,
                        Timeout
                    )
                of
                    {ok, {ok, Allowed}, _} when is_boolean(Allowed) -> {ok, Allowed};
                    _ -> {error, group_alias_authority_unavailable}
                end;
            _ ->
                {error, journal_tenant_unavailable}
        end
    catch
        error:_ -> {error, invalid_group_alias_notice}
    end;
alias_notice_allowed(_, _) ->
    {error, invalid_group_alias_notice}.

positive_decimal(Bin) when is_binary(Bin), byte_size(Bin) =< 19 ->
    Number = binary_to_integer(Bin),
    true = Number > 0 andalso Number =< 16#7fffffffffffffff,
    Bin = integer_to_binary(Number),
    Number.

current_leave_notice(Group, Tenant, Epoch, Actor, Version) ->
    Timeout = msg_journal_projector:timeout_ms(),
    case imboy_journal:group_member_status(Group, Tenant, Epoch, Actor, Timeout) of
        {ok, {ok, revoked, Version}, _} ->
            {ok, true};
        {ok, {ok, _, _}, _} ->
            {ok, false};
        {ok, {ok, absent}, _} ->
            {ok, false};
        {ok, {error, group_owner_mismatch}, _} ->
            Partition = <<"c2g:", (integer_to_binary(Group))/binary>>,
            case imboy_journal:partition_owner(Partition, Timeout) of
                {ok, {ok, {retired, Epoch}}, _} -> {ok, false};
                {ok, {ok, {active, Current}}, _} when Current > Epoch -> {ok, false};
                _ -> {error, group_leave_authority_unavailable}
            end;
        _ ->
            {error, group_leave_authority_unavailable}
    end.

%% Peer delivery requires the original WAL occurrence. The actor-only check in
%% delivery_allowed/3 is reserved for the departing device's own notification.
-spec delivery_payload(binary(), binary(), map(), pos_integer()) ->
    {ok, map() | false} | {error, term()}.
delivery_payload(
    <<"s2cnotice:", _/binary>> = Id,
    <<"group_member_leave">>,
    #{
        <<"gid">> := Group,
        <<"leave_uid">> := Actor,
        <<"leave_epoch">> := Epoch,
        <<"leave_version">> := Version
    } = Payload,
    Recipient
) when
    Recipient =/= Actor, map_size(Payload) =:= 4
->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            Timeout = msg_journal_projector:timeout_ms(),
            case
                imboy_journal:peer_leave_status(
                    Id, Tenant, Recipient, Group, Epoch, Actor, Version, Timeout
                )
            of
                {ok, {ok, Current}, _} when is_integer(Current), Current > 0 -> {ok, Payload};
                {ok, {ok, false}, _} -> {ok, false};
                _ -> {error, group_leave_authority_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end;
delivery_payload(_, Action, Payload, Uid) ->
    delivery_payload(Action, Payload, Uid).

-spec delivery_payload(binary(), map(), pos_integer()) -> {ok, map() | false} | {error, term()}.
delivery_payload(
    Action, #{<<"channel_id">> := Channel, <<"role_revision">> := Revision} = Payload, Uid
) when
    (Action =:= <<"channel_admin_added">> orelse Action =:= <<"channel_admin_removed">> orelse
        Action =:= <<"channel_admin_role_updated">>),
    is_integer(Channel),
    Channel > 0,
    is_binary(Revision),
    byte_size(Revision) =< 19
->
    case string:to_integer(Revision) of
        {Minimum, <<>>} when Minimum > 0 ->
            channel_role_payload(Channel, Uid, Minimum, Payload);
        _ ->
            {error, invalid_channel_role_revision}
    end;
delivery_payload(Action, Payload, Uid) when
    Action =:= <<"moment_new">>; Action =:= <<"moment_deleted">>
->
    moment_notice_revision:timeline_payload(Action, Payload, Uid);
delivery_payload(<<"moment_comment">> = Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} ->
            %% Decimal strings preserve 64-bit IDs when decoded by browsers.
            Fields = maps:with(
                [<<"moment_id">>, <<"comment_id">>, <<"from_uid">>, <<"author_uid">>], Payload
            ),
            {ok, maps:map(fun(_, Value) -> integer_to_binary(Value) end, Fields)};
        Other ->
            Other
    end;
delivery_payload(<<"group_notice_published">> = Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} ->
            {ok,
                maps:without(
                    [
                        <<"notice_personal_epoch">>,
                        <<"notice_ra_epoch">>,
                        <<"notice_ra_version">>,
                        <<"notice_ra_scope">>
                    ],
                    Payload
                )};
        {error, {storage_unavailable, _}} ->
            personal_notice_refresh(Payload, Uid);
        Other ->
            Other
    end;
delivery_payload(<<"channel_message">>, Payload, To) ->
    channel_publication_payload(Payload, To, true);
delivery_payload(<<"channel_message_edited">> = Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} ->
            {ok,
                maps:with(
                    [<<"channel_id">>, <<"message_id">>, <<"content">>, <<"edited_at">>], Payload
                )};
        Other ->
            Other
    end;
delivery_payload(Action, Payload, Uid) when
    Action =:= <<"channel_message_deleted">>;
    Action =:= <<"channel_message_revoked">>
->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} -> {ok, maps:remove(<<"channel_delete_recipient">>, Payload)};
        Other -> Other
    end;
delivery_payload(<<"channel_invitation_created">> = Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} -> {ok, maps:remove(<<"invitation_notice_recipient">>, Payload)};
        Other -> Other
    end;
delivery_payload(<<"group_edit">> = Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} -> {ok, public_group_edit(Payload)};
        Other -> Other
    end;
delivery_payload(Action, Payload, Uid) when
    Action =:= <<"apply_friend">>; Action =:= <<"apply_friend_confirm">>
->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} -> {ok, maps:remove(<<"friend_notice_recipient">>, Payload)};
        Other -> Other
    end;
delivery_payload(Action, Payload, Uid) when
    Action =:= <<"group_member_role">>; Action =:= <<"group_transfer">>
->
    role_notice_payload(Action, Payload, Uid);
delivery_payload(Action, Payload, Uid) ->
    case delivery_allowed(Action, Payload, Uid) of
        {ok, true} -> {ok, maps:remove(<<"visibility_witness">>, Payload)};
        Other -> Other
    end.

-spec channel_publication_payload(map(), pos_integer(), boolean()) ->
    {ok, map() | false} | {error, term()}.
channel_publication_payload(
    #{
        <<"channel_id">> := Channel,
        <<"message_id">> := Msg,
        <<"channel_edit_recipient">> := Recipient,
        <<"channel_edit_generation">> := Generation
    } = Payload,
    To,
    PgAvailable
) when
    is_integer(Channel),
    Channel > 0,
    is_integer(Msg),
    Msg > 0,
    is_integer(Recipient),
    Recipient > 0,
    is_integer(Generation),
    Generation >= 0,
    map_size(Payload) =:= 4
->
    case Recipient =:= To of
        true ->
            case
                msg_journal_channel_message_origin:delivery_message(
                    Channel, Msg, To, Generation, PgAvailable
                )
            of
                {ok, Message} when is_map(Message) -> {ok, Message#{<<"type">> => <<"CHANNEL">>}};
                Other -> Other
            end;
        false ->
            {ok, false}
    end;
channel_publication_payload(_, _, _) ->
    {error, invalid_channel_message_notice}.

-spec group_edit_offline_payload(map(), pos_integer()) -> {ok, map() | false} | {error, term()}.
group_edit_offline_payload(
    #{
        <<"gid">> := Group,
        <<"group_edit_epoch">> := Epoch,
        <<"group_edit_member_version">> := Version,
        <<"group_edit_standalone">> := true
    } = Payload,
    Uid
) when
    is_integer(Group),
    Group > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Version),
    Version > 0
->
    case group_edit_personal_scope(Group, Epoch) of
        {ok, true} ->
            case msg_journal_c2g_cutover_repo:current_member(Group, Uid, Epoch, Version) of
                ok -> {ok, public_group_edit(Payload)};
                {error, denied} -> {ok, false};
                {error, _} = Error -> Error
            end;
        {ok, false} ->
            {error, deferred};
        {error, _} = Error ->
            Error
    end;
group_edit_offline_payload(_, _) ->
    {error, deferred}.

%% The PostgreSQL cutover triggers fence scope and discussion bindings.
%% The recipient WAL witness was captured under that same group write lock.
group_edit_personal_scope(Group, Epoch) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} ->
            try imboy_journal:personal_group_scope_ready(Tenant, Group, Epoch, 1000) of
                {ok, {ok, Ready}, _} when is_boolean(Ready) -> {ok, Ready};
                _ -> {error, group_edit_scope_unavailable}
            catch
                error:undef -> {error, group_edit_scope_unavailable}
            end;
        _ ->
            {error, journal_tenant_unavailable}
    end.

public_group_edit(#{<<"gid">> := Group} = Payload) ->
    maps:without(
        [
            <<"notice_member_generation">>,
            <<"group_edit_epoch">>,
            <<"group_edit_member_version">>,
            <<"group_edit_standalone">>
        ],
        Payload#{<<"gid">> => integer_to_binary(Group)}
    ).

%% A publication event can trigger a device refresh while the current
%% announcement body is unavailable. Never send cached body/title on this path.
-spec personal_notice_refresh(map(), pos_integer()) -> {ok, map() | false} | {error, term()}.
personal_notice_refresh(
    #{
        <<"gid">> := Group,
        <<"notice_ra_epoch">> := Epoch,
        <<"notice_ra_version">> := Version,
        <<"notice_ra_scope">> := Scope,
        <<"notice_member_generation">> := Generation,
        <<"notice_id">> := Id,
        <<"publisher_id">> := Publisher
    } = Payload,
    Uid
) when
    is_integer(Group),
    Group > 0,
    is_integer(Epoch),
    Epoch > 0,
    is_integer(Version),
    Version > 0,
    is_integer(Generation),
    Generation > 0,
    is_integer(Id),
    Id > 0,
    is_integer(Publisher),
    Publisher > 0
->
    case msg_journal_c2g_cutover_repo:current_member(Group, Uid, Epoch, Version) of
        ok ->
            case notice_scope_ready(Scope, Group, Uid, Epoch, Version) of
                {ok, true} ->
                    {ok,
                        maps:with(
                            [
                                <<"gid">>,
                                <<"notice_id">>,
                                <<"publisher_id">>,
                                <<"notice_member_generation">>,
                                <<"notice_ra_epoch">>,
                                <<"notice_ra_version">>,
                                <<"notice_ra_scope">>
                            ],
                            Payload
                        )};
                _ ->
                    {error, {storage_unavailable, group_notice_authority_unavailable}}
            end;
        {error, denied} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end;
personal_notice_refresh(
    #{
        <<"gid">> := Group,
        <<"notice_personal_epoch">> := Epoch,
        <<"notice_member_generation">> := 1
    } = Payload,
    Uid
) when
    is_integer(Group), Group > 0, is_integer(Epoch), Epoch > 0
->
    case msg_journal_c2g_cutover_repo:current_member(Group, Uid, Epoch) of
        ok ->
            {ok,
                maps:with(
                    [
                        <<"gid">>,
                        <<"notice_id">>,
                        <<"publisher_id">>,
                        <<"notice_personal_epoch">>,
                        <<"notice_member_generation">>
                    ],
                    Payload
                )};
        {error, denied} ->
            {ok, false};
        {error, _} = Error ->
            Error
    end;
personal_notice_refresh(_, _) ->
    {error, {storage_unavailable, group_notice_authority_unavailable}}.

%% A missing or expired grant can be refreshed after PG comes back.
notice_scope_ready(<<"personal">>, Group, _, Epoch, _) ->
    group_edit_personal_scope(Group, Epoch);
notice_scope_ready(<<"parent">>, Group, Uid, Epoch, Version) ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            try imboy_journal:check_group_parent_authority(Tenant, Group, Epoch, Uid, 1000) of
                {ok, {ok, _, Version}, _} -> {ok, true};
                _ -> {ok, false}
            catch
                _:_ -> {ok, false}
            end;
        _ ->
            {ok, false}
    end;
notice_scope_ready(_, _, _, _, _) ->
    {ok, false}.

channel_role_payload(Channel, Uid, Minimum, Payload) ->
    case channel_admin_revision:read_live_role(Channel, Uid, Minimum) of
        {ok, Revision, Role} ->
            {ok, Payload#{
                <<"current_role">> => Role,
                <<"current_role_revision">> => integer_to_binary(Revision)
            }};
        Other ->
            Other
    end.

-spec deliver(binary(), map()) -> ok | {error, term()}.
deliver(Id, #{
    <<"to_id">> := To,
    <<"from_id">> := From,
    <<"action">> := Action,
    <<"payload">> := Payload
}) ->
    case decode_payload(Payload) of
        {ok, Object} ->
            case delivery_payload(Id, Action, Object, To) of
                {ok, Authorized} when is_map(Authorized) ->
                    Frame = message_ds:assemble_msg(
                        <<"S2C">>,
                        integer_to_binary(From),
                        integer_to_binary(To),
                        Authorized,
                        Id,
                        <<>>,
                        Action,
                        null
                    ),
                    message_ds:send_next(To, Id, jsone:encode(Frame), delivery_intervals(Action));
                {ok, false} ->
                    ok;
                Error ->
                    Error
            end;
        Error ->
            Error
    end.

delivery_intervals(<<"moment_new">>) -> [0];
delivery_intervals(<<"moment_deleted">>) -> [0];
delivery_intervals(<<"moment_at">>) -> [0];
delivery_intervals(_) -> [0, 1000, 3000].

-spec append_staged(map()) -> {ok, binary()} | {error, term()}.
append_staged(Notice) ->
    append_staged(Notice, msg_journal_projector:timeout_ms()).

-spec append_staged(map(), pos_integer()) -> {ok, binary()} | {error, term()}.
append_staged(
    #{
        <<"msg_id">> := Source,
        <<"to_id">> := To,
        <<"from_id">> := From,
        <<"action">> := Action,
        <<"payload">> := Payload
    },
    Timeout
) when
    is_integer(Timeout),
    Timeout > 0,
    is_binary(Source),
    byte_size(Source) > 0,
    is_integer(To),
    To > 0,
    is_integer(From),
    From >= 0
->
    case {owns_action(Action), application:get_env(imboy, journal_lease_tenant)} of
        {true, {ok, {dedicated, Tenant}}} ->
            case decode_payload(Payload) of
                {ok, Object} ->
                    Body = jsone:encode(#{
                        <<"from_id">> => From, <<"action">> => Action, <<"payload">> => Object
                    }),
                    append(Tenant, To, Source, Body, Timeout);
                Error ->
                    Error
            end;
        {true, _} ->
            {error, journal_tenant_unavailable};
        {false, _} ->
            {error, unsupported_recipient_notice}
    end;
append_staged(_, _) ->
    {error, invalid_recipient_notice}.

decode_payload(Object) when is_map(Object) ->
    {ok, Object};
decode_payload(Binary) when is_binary(Binary) ->
    try json:decode(Binary) of
        Object when is_map(Object) -> {ok, Object};
        Wrapped when is_binary(Wrapped) ->
            case json:decode(Wrapped) of
                Object when is_map(Object) -> {ok, Object};
                _ -> {error, invalid_recipient_notice}
            end;
        _ ->
            {error, invalid_recipient_notice}
    catch
        error:_ -> {error, invalid_recipient_notice}
    end;
decode_payload(_) ->
    {error, invalid_recipient_notice}.

append(Tenant, To, Source, Body, Timeout) ->
    case imboy_journal:append_recipient(Tenant, To, Source, Body, Timeout) of
        {ok, {ok, Status, Id, _, _}, _} when Status =:= committed; Status =:= duplicate ->
            {ok, Id};
        {ok, {error, Reason}, _} ->
            {error, Reason};
        {error, _} = Error ->
            Error;
        {timeout, _} ->
            {error, recipient_notice_timeout}
    end.
