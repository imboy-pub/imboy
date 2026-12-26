-module(enterprise_announcement_channel_http_pg_tests).

-include_lib("eunit/include/eunit.hrl").

-define(H, intbe02_http_support).
-define(G, enterprise_announcement_group_http_pg_tests).

channel_announcement_http_test_() ->
    {timeout, 900,
        {setup, fun ?H:setup_all/0, fun cleanup/1, fun(State) ->
            {"signed channel link-card requires a separate grant and stores system snapshot",
                fun() -> delivery(State) end}
        end}}.

cleanup(State) ->
    try
        ?H:teardown_all(State)
    after
        inttest_marker_db:release(State)
    end.

delivery(#{conn := C, port := Port} = State) ->
    Org = ?H:fixture(org_a, State),
    Channel = ?H:fixture(chn_a1, State),
    Group = ?H:fixture(grp_human, State),
    {System, Source} = ?G:source(C, Org, <<"t17-announcement-system">>),
    FeedName = binary:copy(<<"a">>, 200),
    DisplayName = <<FeedName/binary, "b">>,
    ok = ?H:sql_exec(
        C,
        <<"UPDATE enterprise_integration_system SET display_name=$1 WHERE id=$2">>,
        [DisplayName, System]
    ),

    Path = <<"/api/internal/v1/channels/", (integer_to_binary(Channel))/binary, "/messages">>,
    BaseUrl = <<"https://oa.example.test/notice/">>,
    PathPadding = binary:copy(<<"a">>, 2048 - byte_size(BaseUrl)),
    Url = <<BaseUrl/binary, PathPadding/binary>>,
    Params = #{
        <<"sender_mode">> => <<"system">>,
        <<"msg_type">> => <<"link_card">>,
        <<"title">> => <<"Maintenance notice">>,
        <<"description">> => <<"Scheduled service update">>,
        <<"url">> => Url
    },
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, [{group, Group}]),
    #{status := 403} = ?G:signed(State, Source, Path, Params, <<"group-grant-only">>),
    ok = enterprise_announcement_target_grant_repo:replace_tx(C, System, Org, [{channel, Channel}]),
    #{status := 400} = ?G:signed(
        State,
        Source,
        Path,
        Params#{<<"url">> => <<"https://look-alike.example.test@oa.example.test/notice">>},
        <<"userinfo">>
    ),
    #{status := 400} = ?G:signed(
        State, Source, Path, Params#{<<"url">> => <<Url/binary, "a">>}, <<"too-long-url">>
    ),
    #{status := 200, body := Accepted} = ?G:signed(
        State, Source, Path, Params, <<"accepted-channel">>
    ),
    #{<<"msg_id">> := MessageId, <<"sender_kind">> := <<"system">>} = jsone:decode(Accepted),
    #{<<"payload">> := Raw, <<"id">> := Row, <<"from_id">> := SystemAuthor} = ?H:one(
        C,
        <<
            "SELECT id,payload,from_id FROM enterprise_channel_message"
            " WHERE channel_id=$1 AND msg_id=$2"
        >>,
        [Channel, MessageId]
    ),
    ?assertMatch(
        #{
            <<"link_card">> := #{
                <<"title">> := <<"Maintenance notice">>,
                <<"description">> := <<"Scheduled service update">>,
                <<"url">> := Url
            },
            <<"origin">> := #{
                <<"system_display_name">> := DisplayName,
                <<"integration_system_id">> := System
            }
        },
        jsone:decode(Raw)
    ),
    #{
        <<"content">> := Feed,
        <<"author_name">> := FeedName,
        <<"update_seq">> := Seq,
        <<"journal_publish_sha256">> := null
    } =
        ?H:one(
            C,
            <<"SELECT content,author_name,update_seq,journal_publish_sha256 FROM channel_message WHERE channel_id=$1 AND id=$2">>,
            [Channel, Row]
        ),
    ?assert(Seq > 0),
    ?assertEqual(<<"Maintenance notice\n\nScheduled service update\n\n<", Url/binary, ">">>, Feed),
    Reader = ?H:fixture(h_a2, State),
    ok = ?H:sql_exec(
        C,
        <<"INSERT INTO channel_subscription(id,channel_id,user_id) VALUES ($1,$2,$3)">>,
        [elib_tsid:generate(channel_subscription), Channel, Reader]
    ),
    ReadPath = <<"/api/v1/channel/", (integer_to_binary(Channel))/binary, "/messages">>,
    #{status := 200, body := FeedBody} = ?H:http(
        Port, <<"GET">>, ReadPath, <<>>, ?G:session(Reader)
    ),
    ?assertMatch(
        #{
            <<"code">> := 0,
            <<"payload">> := #{
                <<"list">> := [
                    #{
                        <<"id">> := Row,
                        <<"content">> := Feed,
                        <<"system_sender_name">> := DisplayName
                    }
                ]
            }
        },
        jsone:decode(FeedBody)
    ),
    ok = enterprise_integration_ops:set_system_status_cas_tx(C, System, 2, <<"disabled">>),
    #{status := 403} = ?G:signed(State, Source, Path, Params, <<"disabled-system">>),
    ?assertMatch(
        #{<<"total">> := 1},
        ?H:one(
            C,
            <<
                "SELECT count(*) AS total"
                " FROM enterprise_channel_message WHERE channel_id=$1"
            >>,
            [Channel]
        )
    ),
    verify_sender_visibility(State, Channel, Reader, Row, DisplayName),
    same_tick_channel_writes(State, Org, Channel, SystemAuthor, Reader).

verify_sender_visibility(#{port := Port, conn := Conn} = State, Channel, Reader, Row, Name) ->
    Base = <<"/api/v1/channel/", (integer_to_binary(Channel))/binary>>,
    Message = <<Base/binary, "/message">>,
    Detail = <<Message/binary, "/", (integer_to_binary(Row))/binary>>,
    Headers = ?G:session(Reader),
    #{<<"id">> := Row, <<"system_sender_name">> := Name} = read_payload(Port, Detail, Headers),
    OtherChannel = ?H:fixture(chn_a2, State),
    Wrong =
        <<"/api/v1/channel/", (integer_to_binary(OtherChannel))/binary, "/message/",
            (integer_to_binary(Row))/binary>>,
    assert_hidden(Port, Wrong, Headers),
    assert_hidden(Port, Detail, ?G:session(?H:fixture(fr_b, State))),
    Fake = #{
        <<"origin">> => #{
            <<"kind">> => <<"integration_system">>,
            <<"sender_kind">> => <<"system">>,
            <<"system_display_name">> => Name
        }
    },
    #{<<"id">> := Ordinary} = publish_ordinary(?H:fixture(h_a1, State), Channel, Fake),
    %% Historical rows produced in another TSID namespace can share a feed ID.
    ok = ?H:sql_exec(
        Conn,
        <<
            "INSERT INTO enterprise_channel_message"
            " (id, channel_id, organization_id, from_id, msg_id, msg_type, payload, server_ts, created_at)"
            " SELECT $1,channel_id,organization_id,from_id,$2,msg_type,payload,NOW(),NOW()"
            " FROM enterprise_channel_message WHERE id=$3"
        >>,
        [Ordinary, elib_uuid:gen_v7(), Row]
    ),
    ?assertEqual(
        {error, enterprise_channel_projection_conflict},
        enterprise_channel_message_repo:project_tx(
            Conn,
            Ordinary,
            Channel,
            ?H:fixture(org_a, State),
            Reader,
            elib_uuid:gen_v7(),
            <<"text">>,
            Fake,
            elib_dt:now()
        )
    ),
    OrdinaryDetail = <<Message/binary, "/", (integer_to_binary(Ordinary))/binary>>,
    OrdinaryItem = read_payload(Port, OrdinaryDetail, Headers),
    ?assertNot(maps:is_key(<<"system_sender_name">>, OrdinaryItem)),
    #{<<"list">> := [First], <<"next_cursor">> := Cursor} =
        read_payload(Port, <<Base/binary, "/messages?limit=1">>, Headers),
    #{<<"list">> := [Second]} =
        read_payload(Port, <<Base/binary, "/messages?limit=1&cursor=", Cursor/binary>>, Headers),
    ById = maps:from_list([{maps:get(<<"id">>, Item), Item} || Item <- [First, Second]]),
    ?assertEqual(Name, maps:get(<<"system_sender_name">>, maps:get(Row, ById))),
    ?assertNot(maps:is_key(<<"system_sender_name">>, maps:get(Ordinary, ById))).

same_tick_channel_writes(#{conn := Conn}, Org, Channel, System, Reader) ->
    Wall = elib_tsid:wall_clock_ms() + 1000,
    Parent = self(),
    Writes = [
        fun(C) ->
            channel_message_repo:add(C, #{
                channel_id => Channel, author_id => Reader, content => <<"ordinary same tick">>
            })
        end,
        fun(C) ->
            Payload = #{<<"text">> => <<"system same tick">>},
            {ok, Id} = enterprise_channel_message_repo:insert_tx(
                C, Channel, Org, System, elib_uuid:gen_v7(), <<"text">>, Payload
            ),
            ok = enterprise_channel_message_repo:project_pg_feed_tx(
                C,
                Id,
                Channel,
                System,
                <<"Registered sender">>,
                maps:get(<<"text">>, Payload),
                #{type => <<"text">>, body => Payload}
            ),
            {ok, Id}
        end
    ],
    Refs = [start_same_tick_write(Parent, Wall, Write) || Write <- Writes],
    [Ordinary, Enterprise] = [receive_write(Ref) || Ref <- Refs],
    ?assertNotEqual(Ordinary, Enterprise),
    ?assertEqual([Wall, Wall], [elib_tsid:timestamp(Id) || Id <- [Ordinary, Enterprise]]),
    ?assertEqual(
        #{<<"total">> => 2},
        ?H:one(
            Conn,
            <<"SELECT count(*) AS total FROM channel_message WHERE id=ANY($1::bigint[])">>,
            [[Ordinary, Enterprise]]
        )
    ).

start_same_tick_write(Parent, Wall, Write) ->
    Ref = make_ref(),
    spawn(fun() ->
        put({elib_tsid, test_wall_ms}, Wall),
        Parent ! {Ref, elib_pg:with_tx(Write)}
    end),
    Ref.

receive_write(Ref) ->
    receive
        {Ref, {ok, Id}} -> Id;
        {Ref, Error} -> error({channel_write_failed, Error})
    after 15000 -> error(channel_write_timeout)
    end.

publish_ordinary(Reader, Channel, Fake) ->
    {ok, Published} = channel_logic:publish_message(
        Reader, integer_to_binary(Channel), <<"ordinary message">>, <<"text">>, Fake
    ),
    Published.

read_payload(Port, Path, Headers) ->
    #{status := 200, body := Body} = ?H:http(Port, <<"GET">>, Path, <<>>, Headers),
    #{<<"code">> := 0, <<"payload">> := Payload} = jsone:decode(Body),
    Payload.

assert_hidden(Port, Path, Headers) ->
    #{body := Body} = ?H:http(Port, <<"GET">>, Path, <<>>, Headers),
    ?assertNotEqual(0, maps:get(<<"code">>, jsone:decode(Body))),
    ?assertEqual(nomatch, binary:match(Body, <<"system_sender_name">>)).
