-module(organization_direct_conversation_attachment_tests).
-include_lib("eunit/include/eunit.hrl").

-define(REF, <<"org_dm:9001:424242">>).
-define(KEY, <<"u101/org_dm/20261231/blob.bin">>).
-define(SHA, <<"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa">>).

organization_scope_requires_both_members_and_exact_proof_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun scoped_admission/0) end}.

scoped_admission() ->
    pure_mock_fixture:with_mocks(
        [
            {attach_logic_scope_adapter, [
                {authorize, 3, fun
                    (
                        <<"org_dm">>,
                        Uid,
                        #{
                            <<"scope_ref">> := ?REF, <<"path">> := ?KEY
                        }
                    ) ->
                        (Uid =:= 101 orelse Uid =:= 202) andalso get(denied_uid) =/= Uid;
                    (_, _, _) ->
                        false
                end}
            ]},
            {organization_direct_attachment_repo, [
                {confirmed, 5, fun
                    (?KEY, 101, ?REF, 42, Proof) ->
                        (Proof =:= image orelse Proof =:= {file, ?SHA}) andalso
                            get(unconfirmed) =/= true;
                    (_, _, _, _, _) ->
                        false
                end}
            ]}
        ],
        fun() ->
            Image = data(<<"image">>),
            File = data(<<"file">>),
            ?assert(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, Image
                )
            ),
            ?assert(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, File
                )
            ),
            ?assertEqual(4, meck:num_calls(attach_logic_scope_adapter, authorize, 3)),
            ?assertEqual(2, meck:num_calls(organization_direct_attachment_repo, confirmed, 5)),
            %% Exact org/conversation and sender ownership are mandatory.
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9002, 424242, 101, 202, Image
                )
            ),
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424243, 101, 202, File
                )
            ),
            WrongKey = Image#{
                <<"payload">> => #{<<"uri">> => <<"u999/org_dm/other">>, <<"size">> => 42}
            },
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, WrongKey
                )
            ),
            WrongDid = File#{<<"sender_did">> => <<"wrong-device">>},
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, WrongDid
                )
            ),
            %% Rehire/visibility or revoked participant denial must not reach proof.
            put(denied_uid, 202),
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, Image
                )
            ),
            erase(denied_uid),
            put(denied_uid, 101),
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, File
                )
            ),
            erase(denied_uid),
            ?assertEqual(2, meck:num_calls(organization_direct_attachment_repo, confirmed, 5)),
            put(unconfirmed, true),
            ?assertNot(
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, File
                )
            ),
            ?assertEqual(3, meck:num_calls(organization_direct_attachment_repo, confirmed, 5))
        end
    ).

repository_requires_confirmed_direct_v1_identity_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun repository_identity/0) end}.

repository_identity() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_pg, [
                {with_tx, 1, fun(Fun) -> Fun(conn) end},
                {query, 3, fun(conn, Sql, Params) ->
                    ?assertMatch(
                        {_, _}, binary:match(Sql, <<"a.scope='org_dm' AND p.scope='org_dm'">>)
                    ),
                    ?assertMatch(
                        {_, _}, binary:match(Sql, <<"a.scope_ref=$3 AND p.scope_ref=$3">>)
                    ),
                    ?assertMatch(
                        {_, _},
                        binary:match(Sql, <<"a.creator_user_id=$2 AND p.creator_user_id=$2">>)
                    ),
                    ?assertMatch({_, _}, binary:match(Sql, <<"a.cipher IS NULL">>)),
                    case Params of
                        [?KEY, 101, ?REF, 42] ->
                            ?assertMatch({_, _}, binary:match(Sql, <<"'purpose'='message'">>));
                        [?KEY, 101, ?REF, 42, ?SHA] ->
                            ?assertMatch({_, _}, binary:match(Sql, <<"a.file_hash256=$5">>)),
                            ?assertMatch({_, _}, binary:match(Sql, <<"'purpose'='attachment'">>))
                    end,
                    case get(no_row) of
                        true -> {ok, []};
                        _ -> {ok, [#{<<"id">> => 1}]}
                    end
                end}
            ]},
            {attachment_repo, [
                {verify_direct_winner_tx, 2, fun(conn, ?KEY) ->
                    case get(bad_winner) of
                        true -> {error, not_confirmed};
                        _ -> ok
                    end
                end}
            ]}
        ],
        fun() ->
            ?assert(organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, image)),
            ?assert(
                organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, {file, ?SHA})
            ),
            put(bad_winner, true),
            ?assertNot(organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, image)),
            put(no_row, true),
            ?assertNot(organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, image)),
            ?assertEqual(3, meck:num_calls(attachment_repo, verify_direct_winner_tx, 2))
        end
    ).

data(Type) ->
    Payload0 = #{<<"uri">> => ?KEY, <<"size">> => 42},
    Payload =
        case Type of
            <<"image">> -> Payload0#{<<"width">> => 10, <<"height">> => 12};
            <<"file">> -> Payload0#{<<"name">> => <<"test.bin">>, <<"file_hash256">> => ?SHA}
        end,
    #{
        journal_auth_context => #{current_uid => 101, auth_did => <<"did-101">>},
        <<"sender_did">> => <<"did-101">>,
        <<"msg_type">> => Type,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"payload">> => Payload
    }.
