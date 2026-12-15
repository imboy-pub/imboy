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
    #{<<"payload">> := Raw, <<"id">> := Row} = ?H:one(
        C,
        <<
            "SELECT id,payload FROM enterprise_channel_message"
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
    Reader = ?H:fixture(h_a1, State),
    ReadPath = <<"/api/v1/channel/", (integer_to_binary(Channel))/binary, "/messages">>,
    #{status := 200, body := FeedBody} = ?H:http(
        Port, <<"GET">>, ReadPath, <<>>, ?G:session(Reader)
    ),
    ?assertMatch(
        #{
            <<"code">> := 0,
            <<"payload">> := #{<<"list">> := [#{<<"id">> := Row, <<"content">> := Feed}]}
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
    ).
