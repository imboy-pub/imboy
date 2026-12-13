-module(channel_journal_departure_logic).
-moduledoc "Retire a discussion membership before committing the loss of its subscription.".

-export([change/4, change/5]).

change(Channel, Uid, Validate, Mutate) ->
    change(Channel, Uid, {unsubscribe, Uid}, Validate, Mutate).

change(Channel, Uid, Key, Validate, Mutate) ->
    case elib_pg:with_tx(fun(Conn) -> prepare(Conn, Channel, Uid, Key, Validate, Mutate) end) of
        {channel_departure_snapshot, preserve} ->
            workspace_journal_lifecycle:change_channel(
                Channel,
                Key,
                Validate,
                fun(Conn) -> Mutate(Conn, preserve) end
            );
        {channel_departure, Target, Activation, Token} ->
            case workspace_journal_departure_logic:prepare_targets([Target], Uid, Token) of
                {ok, [Proof]} -> finish(Channel, Uid, Activation, Token, Validate, Mutate, Proof);
                {error, _} -> {error, channel_journal_departure_pending}
            end;
        Result ->
            Result
    end.

prepare(Conn, Channel, Uid, Key, Validate, Mutate) ->
    ok = require_ok(Validate(Conn)),
    case discussion_context(Conn, Channel, Uid) of
        {ok, unowned} ->
            ok = require_ok(Validate(Conn)),
            Mutate(Conn, legacy);
        {ok, #{
            activation := Activation,
            subscribed := Subscribed,
            intent_state := State,
            tenant := Tenant
        }} ->
            ok = require_ok(Validate(Conn)),
            case micro_community_access_repo:manager_eligible_tx(Conn, Channel, Uid) of
                {ok, true} ->
                    {channel_departure_snapshot, preserve};
                {ok, false} ->
                    prepare_target(Conn, Channel, Uid, Activation, Subscribed, State, Tenant, Key);
                {error, Reason} ->
                    abort(Reason)
            end;
        {error, Reason} ->
            abort(Reason)
    end.

prepare_target(Conn, Channel, Uid, Activation, Subscribed, State, Tenant, Key) ->
    case workspace_journal_departure_repo:targets_tx(Conn, {channel, Channel}, Uid) of
        {ok, []} ->
            {channel_departure_snapshot, preserve};
        {ok, [[_, _, _, _]]} when
            not Subscribed, (State =:= <<"published">> orelse State =:= <<"ready">>)
        ->
            case Key of
                {unsubscribe, Uid} -> noop;
                _ -> {channel_departure_snapshot, preserve}
            end;
        {ok, [Target]} ->
            [Group, Epoch, Version | Existing] = Target,
            Original =
                case Existing of
                    [] -> Version;
                    [_] -> Version - 1
                end,
            DepartureKey = {Channel, Uid, Activation, Group, Epoch, Original},
            Token =
                <<"channel-departure:",
                    (binary:encode_hex(
                        crypto:hash(sha256, term_to_binary(DepartureKey, [deterministic]))
                    ))/binary>>,
            case group_parent_authority_intent_repo:reserve_tx(Conn, Tenant, Group, Epoch, Token) of
                {ok, _, Phase} when Phase =:= <<"reserved">>; Phase =:= <<"held">> ->
                    {channel_departure, Target, Activation, Token};
                _ ->
                    abort(channel_journal_departure_pending)
            end;
        {error, Reason} ->
            abort(Reason)
    end.

finish(Channel, Uid, Activation, Token, Validate, Mutate, Proof) ->
    elib_pg:with_tx(fun(Conn) ->
        ok = require_ok(Validate(Conn)),
        {Group, Epoch, Uid, _, _, _, Token, _} = Proof,
        case discussion_context(Conn, Channel, Uid) of
            {ok, #{group := Group, epoch := Epoch, activation := Activation}} ->
                ok = require_ok(Validate(Conn)),
                finish_proved(Conn, Token, Mutate, Proof);
            _ ->
                {error, channel_journal_departure_pending}
        end
    end).

finish_proved(Conn, Token, Mutate, Proof) ->
    case group_parent_authority_logic:lock_departure_tx(Conn, Proof) of
        ok ->
            ok = require_ok(workspace_journal_departure_repo:bind_operation_tx(Conn, Token)),
            case Mutate(Conn, preserve) of
                Change when Change =:= changed; Change =:= noop ->
                    ok = require_ok(group_parent_authority_logic:stage_departure_tx(Conn, Proof)),
                    Change;
                {error, Reason} ->
                    abort(Reason)
            end;
        {error, group_parent_revocation_not_projected} ->
            abort(channel_journal_departure_pending);
        {error, Reason} ->
            abort(Reason)
    end.

discussion_context(Conn, Channel, Uid) ->
    case micro_community_access_repo:lock_channel_tx(Conn, Channel) of
        null ->
            {ok, unowned};
        Group ->
            Sql =
                <<"SELECT c.cutover_epoch,i.state,i.tenant,COALESCE(s.activation_version,-1) AS activation, ",
                    "COALESCE(s.status=1,false) AS subscribed FROM public.msg_journal_c2g_cutover c ",
                    "JOIN LATERAL (SELECT state,tenant FROM public.msg_journal_c2g_parent_authority_intent ",
                    "WHERE group_id=c.group_id AND cutover_epoch=c.cutover_epoch ORDER BY revision DESC LIMIT 1) i ON true ",
                    "LEFT JOIN public.channel_subscription s ON s.channel_id=$2 AND s.user_id=$3 ",
                    "WHERE c.group_id=$1">>,
            case elib_pg:query(Conn, Sql, [Group, Channel, Uid]) of
                {ok, [
                    #{
                        <<"cutover_epoch">> := Epoch,
                        <<"activation">> := Activation,
                        <<"subscribed">> := Subscribed,
                        <<"state">> := State,
                        <<"tenant">> := Tenant
                    }
                ]} ->
                    {ok, #{
                        group => Group,
                        epoch => Epoch,
                        activation => Activation,
                        subscribed => Subscribed,
                        intent_state => State,
                        tenant => Tenant
                    }};
                {ok, []} ->
                    {ok, unowned};
                {error, _} = Error ->
                    Error
            end
    end.

require_ok(ok) -> ok;
require_ok({error, Reason}) -> abort(Reason).

abort(Reason) -> throw({abort_tx, Reason}).
