-module(msg_journal_s2c_reminder).
-moduledoc "Register, hold, recover and wake scheduled reminder hints for the recipient WAL.".

-export([
    wake_due_recipients/0,
    recover_reminder_holds/0,
    hold_schedule_reminders/1,
    register_scheduled_reminders/0, register_scheduled_reminders/1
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
            case
                msg_journal_route:request(due_recipient_hints, [?RECIPIENT_HINT_BATCH_SIZE, Timeout])
            of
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
                    case
                        msg_journal_route:request(complete_recipient_hint, [
                            Due, Id, remaining(Deadline)
                        ])
                    of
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
    %% 定时提醒（schedule_remind）等预定 recipient 事件在 WAL 已提交后才到期。
    %% 走 notify_wal_offline_pull 的 150ms 批量提示（携 wal_committed=true）；
    %% 退回 1-arg notify_offline_pull 会落入 OFFLINE_PULL_RETRY_MS=35000 的
    %% 背压重试定时器：到期后 ~35s 才发通知，且停库窗内定时器触发时若
    %% 租约校验失败会被静默丢弃（到期无通知）。
    imboy_syn:notify_offline_pull(Recipient, notify_wal_offline_pull);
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
    case append_recipient_at(Tenant, User, Source, Body, Due, remaining(Deadline)) of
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
                msg_journal_route:request(scheduled_recipient_mutation, [
                    Tenant, User, Source, hold, Token, Timeout
                ])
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
    case msg_journal_route:request(scheduled_recipient_holds, [Tenant, Cursor, 64, Timeout]) of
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
                    msg_journal_route:request(scheduled_recipient_mutation, [
                        Tenant, Recipient, Source, Action, Token, remaining(Deadline)
                    ])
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

append_recipient_at(Tenant, Recipient, Source, Payload, Due, Timeout) ->
    msg_journal_route:request(append_recipient_at, [
        Tenant, Recipient, Source, Payload, Due, Timeout
    ]).
