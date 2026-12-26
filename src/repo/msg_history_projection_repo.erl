-module(msg_history_projection_repo).

-export([project_history_result/1, project_history_rows/3, list_c2g_projected_rows/5]).

%% Apply terminal actions after selecting the authorized page. A group revoke can
%% commit before the original reaches the archive, so the fact is the read authority.
project_history_result({ok, Rows}) ->
    try
        {ok, project_history_rows(undefined, Rows, undefined)}
    catch
        error:{rollback, Reason} -> {error, Reason}
    end;
project_history_result(Error) ->
    Error.

project_history_rows(Conn, Rows, Floor) ->
    Visible = c2c_action_receipt_repo:project_visible_rows(Conn, Rows),
    PersonalRows = project_personal_reads(Conn, Visible),
    case
        lists:usort([
            {Gid, Id, history_row_floor(Floor, Gid)}
         || Row <- Rows, {Gid, Id} <- group_revoke_key(Row)
        ])
    of
        [] ->
            PersonalRows;
        Targets ->
            {Revokes, Edits} = load_group_history_facts(Conn, Targets),
            [project_group_history_row(Row, Revokes, Edits) || Row <- PersonalRows]
    end.

%% Only return a boolean for a confirmed read in the original direction.
project_personal_reads(Conn, Rows) ->
    case lists:usort([K || Row <- Rows, K <- read_key(Row)]) of
        [] ->
            Rows;
        Keys ->
            {Ids, Senders, Recipients} = lists:unzip3(Keys),
            Sql = <<
                "SELECT t.msg_id,t.from_id,t.to_id FROM "
                "unnest($1::varchar[],$2::bigint[],$3::bigint[]) AS t(msg_id,from_id,to_id) "
                "WHERE EXISTS (SELECT 1 FROM public.msg_read r WHERE r.msg_id=t.msg_id "
                "AND r.from_uid=t.from_id AND r.to_uid=t.to_id AND r.read_at IS NOT NULL)"
            >>,
            Facts = query_facts(Conn, Sql, [Ids, Senders, Recipients]),
            Reads = maps:from_keys(
                [
                    {Id, From, To}
                 || #{<<"msg_id">> := Id, <<"from_id">> := From, <<"to_id">> := To} <- Facts
                ],
                true
            ),
            [apply_read(Row, read_key(Row), Reads) || Row <- Rows]
    end.

read_key(#{history_action := revoke}) ->
    [];
read_key(#{
    <<"chat_type">> := <<"c2c">>,
    <<"msg_id">> := Id,
    <<"from_id">> := From,
    <<"to_id">> := To
}) when
    is_binary(Id), is_integer(From), is_integer(To)
->
    [{Id, From, To}];
read_key(_) ->
    [].

apply_read(Row, [Key], Reads) when is_map_key(Key, Reads) ->
    Row#{<<"c2c_read">> => true};
apply_read(Row, _, _) ->
    Row.

history_row_floor(Floors, Gid) when is_map(Floors) ->
    maps:get(Gid, Floors, 0);
history_row_floor(Floor, _Gid) when is_integer(Floor) ->
    Floor;
history_row_floor(undefined, _Gid) ->
    0.

group_revoke_key(#{<<"chat_type">> := <<"c2g">>, <<"group_id">> := Gid, <<"msg_id">> := Id}) when
    is_integer(Gid), is_binary(Id)
->
    [{Gid, Id}];
group_revoke_key(_) ->
    [].

load_group_history_facts(Conn, Targets) ->
    {Groups, Ids, Floors} = lists:unzip3(Targets),
    Facts = query_facts(Conn, group_history_facts_sql(), [Groups, Ids, Floors]),
    Revokes = maps:from_list([
        {{Gid, Id}, Fact}
     || #{<<"group_id">> := Gid, <<"msg_id">> := Id, <<"revoked_original_id">> := Original} = Fact <-
            Facts,
        Original =/= null
    ]),
    Edits = maps:from_list([
        {{Gid, Id}, Fact}
     || #{<<"group_id">> := Gid, <<"msg_id">> := Id, <<"original_msg_id">> := Original} = Fact <-
            Facts,
        Original =/= null
    ]),
    {Revokes, Edits}.

query_facts(Conn, Sql, Params) ->
    Result =
        case Conn of
            undefined -> elib_pg:query(Sql, Params);
            _ -> elib_pg:query(Conn, Sql, Params)
        end,
    case Result of
        {ok, Rows} -> Rows;
        {error, Reason} -> error({rollback, Reason})
    end.

%% Read action facts and their authorized original positions from one snapshot.
group_history_facts_sql() ->
    <<
        "SELECT t.group_id, t.msg_id, direct_rev.original_msg_id AS revoked_original_id,"
        " direct_rev.actor_uid AS revoke_actor_uid, direct_rev.accepted_seq AS revoke_action_seq,"
        " direct_rev.accepted_at AS row_revoked_at,"
        " EXISTS (SELECT 1 FROM public.msg_store original"
        " WHERE original.chat_type='c2g' AND original.group_id=direct_rev.group_id"
        " AND original.msg_id=direct_rev.original_msg_id AND original.from_id=direct_rev.actor_uid"
        " AND original.conv_key='c2g:'||direct_rev.group_id::text"
        " AND original.conv_seq >= t.floor_seq AND original.conv_seq < direct_rev.accepted_seq"
        " AND (original.expire_at IS NULL OR original.expire_at > statement_timestamp())"
        " AND t.floor_seq > 0 AND direct_rev.action_msg_id=t.msg_id) AS revoke_target_visible,"
        " e.original_msg_id, e.actor_uid, e.accepted_seq,"
        " floor(extract(epoch FROM target_rev.accepted_at)*1000)::bigint AS target_revoked_at_ms,"
        " EXISTS (SELECT 1 FROM public.msg_store original"
        " WHERE original.chat_type='c2g' AND original.group_id=e.group_id"
        " AND original.msg_id=e.original_msg_id AND original.from_id=e.actor_uid"
        " AND original.conv_key='c2g:'||e.group_id::text"
        " AND t.floor_seq > 0 AND original.conv_seq >= t.floor_seq"
        " AND original.conv_seq < e.accepted_seq"
        " AND (original.expire_at IS NULL OR original.expire_at > statement_timestamp()))"
        " AS target_visible"
        " FROM unnest($1::bigint[],$2::varchar[],$3::bigint[]) AS t(group_id,msg_id,floor_seq)"
        " LEFT JOIN LATERAL (SELECT r.* FROM public.c2g_revoke_fact r"
        " WHERE r.group_id=t.group_id AND (r.original_msg_id=t.msg_id OR r.action_msg_id=t.msg_id)"
        " ORDER BY (r.original_msg_id=t.msg_id) DESC LIMIT 1) direct_rev ON true"
        " LEFT JOIN public.c2g_forward_edit_fact e"
        " ON e.group_id=t.group_id AND e.action_msg_id=t.msg_id"
        " LEFT JOIN public.c2g_revoke_fact target_rev"
        " ON target_rev.group_id=e.group_id AND target_rev.original_msg_id=e.original_msg_id"
        " WHERE direct_rev.original_msg_id IS NOT NULL OR e.action_msg_id IS NOT NULL"
    >>.

project_group_history_row(Row, Revokes, Edits) ->
    case project_group_revoke(Row, Revokes) of
        Row -> project_group_history_edit_or_legacy_revoke(Row, Edits);
        Projected -> Projected
    end.

project_group_history_edit_or_legacy_revoke(
    #{
        <<"chat_type">> := <<"c2g">>,
        <<"msg_id">> := Id,
        <<"msg_type">> := <<"custom">>,
        <<"payload">> := Payload
    } = Row,
    Edits
) ->
    case decode_group_control_envelope(Payload, <<"message_revoke_ack">>) of
        #{
            <<"id">> := Id,
            <<"type">> := <<"C2G">>,
            <<"action">> := <<"message_revoke_ack">>,
            <<"payload">> := #{<<"original_msg_id">> := Original}
        } when is_binary(Original), Original =/= Id ->
            skipped_group_revoke(Row);
        _ ->
            project_group_history_edit(Row, Edits)
    end;
project_group_history_edit_or_legacy_revoke(Row, Edits) ->
    project_group_history_edit(Row, Edits).

project_group_history_edit(
    #{
        <<"chat_type">> := <<"c2g">>,
        <<"group_id">> := Gid,
        <<"msg_id">> := Id,
        <<"e2ee">> := E2EE,
        <<"payload">> := Payload
    } = Row,
    Edits
) when
    E2EE =:= null;
    E2EE =:= <<"null">>;
    E2EE =:= #{};
    E2EE =:= <<"{}">>;
    E2EE =:= <<>>;
    E2EE =:= <<"\"\"">>
->
    case maps:find({Gid, Id}, Edits) of
        {ok, Fact} ->
            project_confirmed_group_edit(Row, Fact);
        error ->
            %% A legacy envelope cannot establish authority. It can identify
            %% an edit-shaped row that should be withheld until verified.
            case decode_group_control_envelope(Payload, <<"message_edit">>) of
                #{<<"action">> := Action} when
                    Action =:= <<"message_edit_ack">>; Action =:= <<"message_edit">>
                ->
                    skipped_group_history_edit(Row);
                _ ->
                    Row
            end
    end;
project_group_history_edit(Row, _Edits) ->
    Row.

project_confirmed_group_edit(
    #{<<"from_id">> := Actor, <<"conv_seq">> := Seq} = Row,
    #{
        <<"actor_uid">> := Actor,
        <<"accepted_seq">> := Seq,
        <<"original_msg_id">> := Original,
        <<"target_visible">> := true,
        <<"target_revoked_at_ms">> := RevokedAt
    }
) when is_integer(Seq), Seq > 0, is_binary(Original), Original =/= <<>> ->
    case RevokedAt of
        null ->
            project_group_edit_body(Row, Original);
        At when is_integer(At), At > 0 ->
            group_history_edit(Row, group_edit_revoked, #{
                <<"original_msg_id">> => Original, <<"revoked_at">> => At
            });
        _ ->
            skipped_group_history_edit(Row)
    end;
project_confirmed_group_edit(Row, _Fact) ->
    skipped_group_history_edit(Row).

project_group_edit_body(
    #{<<"msg_id">> := Id, <<"group_id">> := Gid, <<"from_id">> := Actor, <<"payload">> := Payload} =
        Row,
    Original
) when is_integer(Actor), Actor > 0, is_integer(Gid), Gid > 0 ->
    ActorBinary = integer_to_binary(Actor),
    GroupBinary = integer_to_binary(Gid),
    case decode_group_control_envelope(Payload, <<"message_edit">>) of
        #{
            <<"id">> := Id,
            <<"type">> := <<"C2G">>,
            <<"action">> := <<"message_edit_ack">>,
            <<"from">> := From,
            <<"to">> := To,
            <<"payload">> := #{
                <<"original_msg_id">> := Original,
                <<"content">> := Content,
                <<"edited_at">> := EditedAt
            }
        } when
            is_binary(Content),
            is_integer(EditedAt),
            EditedAt > 0
        ->
            %% guard_operators: actor/target 的 or 语义置于函数体（guard 保持纯 and 链）。
            FromOk = (From =:= ActorBinary) orelse (From =:= Actor),
            ToOk = (To =:= GroupBinary) orelse (To =:= Gid),
            case FromOk andalso ToOk of
                true ->
                    group_history_edit(Row, group_edit, #{
                        <<"original_msg_id">> => Original,
                        <<"content">> => Content,
                        <<"edited_at">> => EditedAt
                    });
                false ->
                    skipped_group_history_edit(Row)
            end;
        _ ->
            skipped_group_history_edit(Row)
    end;
project_group_edit_body(Row, _Original) ->
    skipped_group_history_edit(Row).

decode_group_control_envelope(Value, _Marker) when is_map(Value) ->
    Value;
decode_group_control_envelope(Bin, Marker) when is_binary(Bin) ->
    case binary:match(Bin, Marker) of
        nomatch ->
            undefined;
        _ ->
            try
                jsone:decode(Bin, [{object_format, map}])
            catch
                _:_ -> undefined
            end
    end;
decode_group_control_envelope(_, _Marker) ->
    undefined.

skipped_group_history_edit(Row) ->
    Redacted = maps:without([<<"from_id">>, <<"sender_did">>], Row),
    group_history_edit(Redacted, group_edit_skipped, #{}).

group_history_edit(Row, Marker, Body) ->
    Row#{
        history_action => Marker,
        <<"action">> => <<"message_edit_ack">>,
        <<"payload">> => Body
    }.

project_group_revoke(Row, Revokes) ->
    case group_revoke_key(Row) of
        [{_Gid, Id} = Key] when is_map_key(Key, Revokes) ->
            project_revoke_fact(Row, Id, maps:get(Key, Revokes));
        _ ->
            Row
    end.

project_revoke_fact(Row, Id, #{<<"revoked_original_id">> := Id, <<"row_revoked_at">> := At}) ->
    revoke_envelope(Row, Id, Id, At, revoke);
project_revoke_fact(
    #{<<"from_id">> := Actor, <<"conv_seq">> := Seq} = Row,
    Id,
    #{
        <<"revoked_original_id">> := Original,
        <<"row_revoked_at">> := At,
        <<"revoke_actor_uid">> := Actor,
        <<"revoke_action_seq">> := Seq,
        <<"revoke_target_visible">> := true
    }
) ->
    Projected = revoke_envelope(Row, Id, Original, At, group_revoke_action),
    Projected#{<<"action">> => <<"message_revoke_ack">>};
project_revoke_fact(Row, _Id, _Fact) ->
    skipped_group_revoke(Row).

skipped_group_revoke(Row) ->
    Position = maps:with(
        [
            <<"msg_id">>,
            <<"chat_type">>,
            <<"group_id">>,
            <<"conv_seq">>,
            <<"conv_key">>,
            <<"created_at">>,
            <<"server_ts">>,
            <<"accepted_at">>
        ],
        Row
    ),
    Position#{
        history_action => group_revoke_skipped,
        <<"msg_type">> => <<"custom">>,
        <<"e2ee">> => null,
        <<"payload">> => #{}
    }.

revoke_envelope(Row, Id, Original, At, Marker) ->
    Payload = #{
        <<"id">> => Id,
        <<"type">> => <<"C2G">>,
        <<"action">> => <<"message_revoke_ack">>,
        <<"payload">> => #{
            <<"original_msg_id">> => Original,
            <<"content">> => <<>>,
            <<"revoked_at">> => elib_dt:rfc3339_to(At)
        }
    },
    Row#{
        <<"msg_type">> => <<"custom">>,
        <<"e2ee">> => null,
        <<"payload">> => jsone:encode(Payload, [native_utf8]),
        history_action => Marker
    }.

list_c2g_projected_rows(Tb, Ids, Column, EditColumns, EditJoin) ->
    % 使用安全的参数化查询，避免SQL注入
    Placeholders = iolist_to_binary(
        lists:join(
            <<",">>,
            [<<"$", (integer_to_binary(I))/binary>> || I <- lists:seq(1, length(Ids))]
        )
    ),
    %% 正文和动作事实共用同一条查询的快照。保留原行以推进离线游标。
    Sql = <<
        "SELECT ",
        Column/binary,
        ", rev.c2g_revoked_id, rev.c2g_revoked_at_ms, rev.c2g_terminal",
        EditColumns/binary,
        " FROM ",
        Tb/binary,
        " m LEFT JOIN LATERAL ("
        "SELECT r.original_msg_id AS c2g_revoked_id,"
        " CASE WHEN r.original_msg_id=m.msg_id THEN 'revoke' ELSE 'revoke_action' END AS c2g_terminal,"
        " floor(extract(epoch FROM r.accepted_at)*1000)::bigint AS c2g_revoked_at_ms"
        " FROM public.c2g_revoke_fact r"
        " WHERE r.group_id=m.to_id AND (r.original_msg_id=m.msg_id OR r.action_msg_id=m.msg_id)"
        " ORDER BY (r.original_msg_id=m.msg_id) DESC LIMIT 1"
        ") rev ON true",
        EditJoin/binary,
        " WHERE m.msg_id IN (",
        Placeholders/binary,
        ")"
        " AND (m.expire_at IS NULL OR m.expire_at > NOW())"
        " ORDER BY m.created_at ASC"
    >>,
    case elib_pg:query(Sql, Ids) of
        {ok, Rows} -> {ok, lists:map(fun project_offline_revoke/1, Rows)};
        {error, _} = Error -> Error
    end.

project_offline_revoke(
    #{
        <<"c2g_revoked_id">> := Original,
        <<"c2g_revoked_at_ms">> := At,
        <<"c2g_terminal">> := Terminal
    } = Row
) ->
    Visible = maps:without(
        [<<"c2g_revoked_id">>, <<"c2g_revoked_at_ms">>, <<"c2g_terminal">>], Row
    ),
    case Original of
        null ->
            Visible;
        _ ->
            Action = <<"message_revoke_ack">>,
            Tombstone = jsone:encode(
                #{
                    <<"action">> => Action,
                    <<"original_msg_id">> => Original,
                    <<"content">> => <<>>,
                    <<"revoked_at">> => At
                },
                [native_utf8]
            ),
            Restricted = #{
                <<"payload">> => Tombstone,
                <<"e2ee">> => null,
                <<"msg_type">> => <<"custom">>,
                <<"reply_snippet">> => null
            },
            Projected = maps:merge(Visible, maps:with(maps:keys(Visible), Restricted)),
            case maps:is_key(<<"payload">>, Visible) of
                true -> Projected#{<<"action">> => Action, <<"offline_terminal">> => Terminal};
                false -> Projected
            end
    end.
