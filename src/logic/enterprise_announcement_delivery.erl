-module(enterprise_announcement_delivery).

-moduledoc "按公告业务 ID 与目标独立受理、审计并重放。".

-export([submit/3, status/2]).

-define(REPO, enterprise_announcement_delivery_repo).
-define(INVALID, <<"invalid_request">>).
-define(FAILED, <<"internal_error">>).
-define(DENIED, <<"organization_boundary_violation">>).

-spec submit(map(), binary(), map()) -> {ok, map()} | {error, binary()}.
submit(Ctx, Announcement, Params) ->
    case parse(Announcement, Params) of
        {ok, Content, Targets} ->
            case authorized(Ctx, fun(_) -> ok end) of
                ok ->
                    Results = [deliver(Ctx, Announcement, Target, Content) || Target <- Targets],
                    {ok, #{<<"announcement_id">> => Announcement, <<"targets">> => Results}};
                {error, _} = Error ->
                    Error
            end;
        {error, _} = Error ->
            Error
    end.

-spec status(map(), binary()) -> {ok, map()} | {error, binary()}.
status(Ctx, Announcement) ->
    case valid_announcement(Announcement) of
        true ->
            case authorized(Ctx, fun(Conn) -> get_status(Conn, Ctx, Announcement) end) of
                {ok, Rows} ->
                    {ok, #{<<"announcement_id">> => Announcement, <<"targets">> => Rows}};
                {error, _} = Error ->
                    Error
            end;
        false ->
            {error, ?INVALID}
    end.

get_status(Conn, #{source_id := System, organization_id := Org}, Announcement) ->
    case ?REPO:list_tx(Conn, System, Org, Announcement) of
        {ok, []} -> {error, <<"resource_not_found">>};
        {ok, Rows} -> {ok, Rows};
        {error, _} -> {error, ?FAILED}
    end.

authorized(#{authentication := hmac, source_kind := integration_system} = Ctx, Work) ->
    elib_pg:with_tx(fun(Conn) ->
        case enterprise_internal_access_repo:organization_tx(Conn, Ctx) of
            ok -> Work(Conn);
            {error, organization_boundary_violation} -> {error, ?DENIED};
            {error, _} -> {error, ?FAILED}
        end
    end);
authorized(_, _) ->
    {error, ?DENIED}.

deliver(#{organization_id := Org}, _, {organization, Id} = Target, _) when Id =/= Org ->
    render_delivery(Target, {error, ?DENIED});
deliver(
    #{source_id := System, organization_id := Org} = Ctx, Announcement, {Type, Id} = Target, Content
) ->
    Key = {System, Org, Announcement, Type, Id},
    {ok, Digest} = enterprise_announcement_digest:digest(Target, Content),
    Result =
        try authorized(Ctx, fun(Conn) -> claim(Conn, Ctx, Key, Digest, Content) end) of
            {rollback, Code} when is_binary(Code) -> {error, Code};
            Known -> Known
        catch
            Class:_ ->
                logger:warning("enterprise announcement target transaction outcome unknown", #{
                    target_type => Type, failure_class => Class
                }),
                unknown
        end,
    render_delivery(Target, Result).

claim(Conn, Ctx, Key, Digest, Content) ->
    case ?REPO:claim_tx(Conn, Key, Digest) of
        {ok, {replay, Row}} ->
            {ok, Row};
        {ok, claimed} ->
            attempt(Conn, Ctx, Key, Digest, Content);
        {error, idempotency_conflict} ->
            {error, <<"idempotency_conflict">>};
        {error, _} ->
            elib_pg:abort({rollback, ?FAILED})
    end.

attempt(Conn, Ctx, {_, _, _, Type, Target} = Key, Digest, Content) ->
    case enterprise_announcement_send_scope:authorize_tx(Conn, Ctx, Type, Target) of
        ok ->
            case pg_message_write_allowed(Conn, Type) of
                true ->
                    write(Conn, Ctx, Key, Digest, Content);
                false ->
                    %% Non-transient WAL ownership policy rejection: never reopen
                    %% the claim or advertise a retry that cannot succeed.
                    finish(Conn, Key, Digest, {failed, <<"security_gate_closed">>, false})
            end;
        {error, denied} ->
            finish(Conn, Key, Digest, {failed, ?DENIED});
        {error, _} ->
            elib_pg:abort({rollback, ?FAILED})
    end.

%% Group and channel messages must not bypass the existing WAL ownership gate.
%% Organization feed storage is a separate authority and has no group/channel row.
pg_message_write_allowed(_, organization) ->
    true;
pg_message_write_allowed(Conn, _) ->
    case enterprise_internal_signature_repo:authority_for_revocation_tx(Conn) of
        {ok, pg} -> journal_not_ready();
        _ -> false
    end.

journal_not_ready() ->
    case application:get_env(imboy, journal_lease_tenant) of
        {ok, {dedicated, Tenant}} when is_binary(Tenant), byte_size(Tenant) > 0 ->
            Timeout = application:get_env(imboy_journal, default_timeout, 5000),
            try msg_journal_route_enterprise:enterprise_nonce_cutover(Tenant, status, Timeout) of
                {ok, missing, _} -> true;
                _ -> false
            catch
                _:_ -> false
            end;
        _ ->
            true
    end.

write(Conn, Ctx, Key, Digest, Content) ->
    {ok, _} = elib_pg:query(Conn, <<"SAVEPOINT announcement_message">>, []),
    case write_message(Conn, Ctx, Key, Content) of
        {ok, MessageId} ->
            {ok, _} = elib_pg:query(Conn, <<"RELEASE SAVEPOINT announcement_message">>, []),
            finish(Conn, Key, Digest, {succeeded, MessageId});
        {error, Code} ->
            {ok, _} = elib_pg:query(Conn, <<"ROLLBACK TO SAVEPOINT announcement_message">>, []),
            {ok, _} = elib_pg:query(Conn, <<"RELEASE SAVEPOINT announcement_message">>, []),
            finish(Conn, Key, Digest, {failed, Code})
    end.

write_message(Conn, Ctx, {System, Org, Announcement, Type, Id}, Content) ->
    Input = input(Content),
    case Type of
        group ->
            write_group(Conn, Ctx, Id, Input);
        channel ->
            message_row(enterprise_channel_message_logic:channel_tx(Conn, Ctx, Id, Input));
        organization ->
            organization_message(Conn, Ctx, System, Org, Announcement, Content, Input)
    end.

write_group(Conn, Ctx, Group, Input) ->
    case enterprise_message_logic:group_tx(Conn, Ctx, Group, Input) of
        {ok, #{<<"msg_id">> := WireId}} = Result ->
            ok = elib_pg:after_commit(Conn, {announcement_group_online, WireId}, fun() ->
                enterprise_message_logic:online_system_group_after_commit(WireId)
            end),
            message_row(Result);
        Error ->
            message_row(Error)
    end.

organization_message(Conn, Ctx, System, Org, Announcement, Content, Input) ->
    case enterprise_message_logic:resolve_sender(Conn, Ctx, Input) of
        {ok, Kind, Sender, Extra} ->
            case enterprise_message_logic:build_payload(Conn, Ctx, Input, Kind, Sender, Extra) of
                {ok, _, Payload} ->
                    case
                        enterprise_organization_announcement_repo:insert_tx(
                            Conn, Org, System, Announcement, Payload, maps:get(important, Content)
                        )
                    of
                        {ok, Id} -> enqueue_organization_push(Conn, Org, Id, Content);
                        {error, _} -> {error, ?FAILED}
                    end;
                {error, {Code, _}} ->
                    {error, Code}
            end;
        {error, {Code, _}} ->
            {error, Code}
    end.

enqueue_organization_push(Conn, Org, Id, #{important := true}) ->
    case enterprise_announcement_delivery_state_repo:enqueue_tx(Conn, Org, Id) of
        ok -> {ok, Id};
        {error, _} -> {error, ?FAILED}
    end;
enqueue_organization_push(_, _, Id, _) ->
    {ok, Id}.

message_row({ok, #{<<"webhook_resource_id">> := Id}}) -> {ok, Id};
message_row({error, {Code, _}}) -> {error, Code}.

finish(Conn, Key, Digest, {succeeded, Id}) ->
    finish_with_audit(Conn, Key, Digest, ?REPO:succeed_tx(Conn, Key, Id));
finish(Conn, Key, Digest, {failed, Code}) ->
    finish(Conn, Key, Digest, {failed, Code, true});
finish(Conn, Key, Digest, {failed, Code, Retryable}) ->
    finish_with_audit(Conn, Key, Digest, ?REPO:fail_tx(Conn, Key, Code, Retryable)).

finish_with_audit(Conn, {System, Org, Announcement, Type, Target}, Digest, {ok, Row}) ->
    Keys = #{
        resource_type => <<"enterprise_announcement">>,
        resource_id => Target,
        action => <<"announcement.delivery.decided">>,
        actor_role => <<"enterprise_integration_system">>
    },
    Detail = Row#{
        <<"system_id">> => System,
        <<"target_type">> => atom_to_binary(Type),
        <<"target_id">> => Target,
        <<"announcement_id">> => Announcement,
        <<"payload_digest">> => binary:encode_hex(Digest, lowercase)
    },
    case enterprise_audit_event_repo:append_tx(Conn, Org, Keys#{detail => Detail}) of
        {ok, _} -> {ok, Row};
        {error, _} -> elib_pg:abort({rollback, ?FAILED})
    end;
finish_with_audit(_, _, _, {error, _}) ->
    elib_pg:abort({rollback, ?FAILED}).

render_delivery({Type, Id}, Result) ->
    Base = #{<<"target_type">> => atom_to_binary(Type), <<"target_id">> => Id},
    case Result of
        {ok, Row} ->
            maps:merge(Base, Row);
        {error, <<"idempotency_conflict">> = Code} ->
            Base#{
                <<"state">> => <<"conflict">>, <<"failure_code">> => Code, <<"retryable">> => false
            };
        {error, Code} when is_binary(Code) ->
            Base#{<<"state">> => <<"failed">>, <<"failure_code">> => Code, <<"retryable">> => true};
        _ ->
            Base#{
                <<"state">> => <<"unknown">>, <<"failure_code">> => ?FAILED, <<"retryable">> => true
            }
    end.

input(#{title := Title, body := Body, url := Url}) ->
    #{
        sender_mode => <<"system">>,
        msg_type => <<"link_card">>,
        title => Title,
        description => Body,
        url => Url
    }.

parse(
    Announcement,
    #{
        <<"title">> := Title, <<"body">> := Body, <<"url">> := Url, <<"targets">> := Targets0
    } = Params
) when is_list(Targets0), length(Targets0) >= 1, length(Targets0) =< 50 ->
    Important = maps:get(<<"important">>, Params, false),
    Content = #{title => Title, body => Body, url => Url, important => Important},
    Targets = [parse_target(Target) || Target <- Targets0],
    KnownKeys = [<<"title">>, <<"body">>, <<"url">>, <<"targets">>, <<"important">>],
    case
        valid_announcement(Announcement) andalso valid_content(Content) andalso
            not lists:member(invalid, Targets) andalso
            length(lists:usort(Targets)) =:= length(Targets) andalso
            maps:without(KnownKeys, Params) =:= #{}
    of
        true -> {ok, Content, Targets};
        false -> {error, ?INVALID}
    end;
parse(_, _) ->
    {error, ?INVALID}.

valid_announcement(Announcement) when is_binary(Announcement), byte_size(Announcement) =< 128 ->
    re:run(Announcement, <<"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$">>, [{capture, none}]) =:= match;
valid_announcement(_) ->
    false.

valid_content(#{title := Title, body := Body, url := Url, important := Important}) ->
    is_boolean(Important) andalso valid_text(Title, 200) andalso valid_text(Body, 2000) andalso
        valid_text(Url, 2048).

valid_text(Value, Max) when is_binary(Value), byte_size(Value) >= 1, byte_size(Value) =< Max ->
    case unicode:characters_to_binary(Value) of
        Value -> true;
        _ -> false
    end;
valid_text(_, _) ->
    false.

parse_target(#{<<"type">> := Type0, <<"id">> := Id} = Target) when
    map_size(Target) =:= 2, is_integer(Id), Id >= 1, Id =< 9223372036854775807
->
    case Type0 of
        <<"group">> -> {group, Id};
        <<"channel">> -> {channel, Id};
        <<"organization">> -> {organization, Id};
        _ -> invalid
    end;
parse_target(_) ->
    invalid.
