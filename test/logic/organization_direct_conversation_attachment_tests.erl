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
                {admission_precondition, 3, fun
                    (
                        <<"org_dm">>,
                        Uid,
                        #{
                            <<"scope_ref">> := ?REF, <<"path">> := ?KEY
                        }
                    ) ->
                        case (Uid =:= 101 orelse Uid =:= 202) andalso get(denied_uid) =/= Uid of
                            true -> {ok, member_guard(Uid)};
                            false -> false
                        end;
                    (_, _, _) ->
                        false
                end}
            ]},
            {msg_journal_organization_lifecycle_revision, [
                {precondition, 1, fun(9001) -> {ok, lifecycle_guard()} end}
            ]},
            {organization_direct_attachment_repo, [
                {confirmed, 5, fun
                    (?KEY, 101, ?REF, 42, Proof) ->
                        (Proof =:= {image, ?SHA} orelse Proof =:= {file, ?SHA}) andalso
                            get(unconfirmed) =/= true;
                    (_, _, _, _, _) ->
                        false
                end}
            ]}
        ],
        fun() ->
            Image = data(<<"image">>),
            File = data(<<"file">>),
            ?assertEqual(
                {ok, [member_guard(101), member_guard(202), lifecycle_guard()]},
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, Image
                )
            ),
            ?assertEqual(
                {ok, [member_guard(101), member_guard(202), lifecycle_guard()]},
                organization_direct_conversation_attachment_logic:admit(
                    9001, 424242, 101, 202, File
                )
            ),
            ?assertEqual(4, meck:num_calls(attach_logic_scope_adapter, admission_precondition, 3)),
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

adapter_visibility_revision_must_match_atomic_guard_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun adapter_revision/0) end}.

adapter_revision() ->
    pure_mock_fixture:with_mocks(
        [
            {organization_direct_conversation_access_ds, [
                {attachment_member, 2, fun(9001, 101) ->
                    {ok, #{visible_since => {since, 100}, revision => 7, role => <<"member">>}}
                end}
            ]},
            {organization_direct_conversation_repo, [
                {conversation_peer, 3, fun(9001, 424242, 101) -> {ok, 202} end}
            ]},
            {attachment_ds, [
                {find_created_at_ms, 1, fun(?KEY) -> {ok, get(created_ms)} end}
            ]},
            {msg_journal_organization_member_revision, [
                {precondition, 2, fun(9001, 101) -> get(member_precondition) end}
            ]}
        ],
        fun() ->
            Rec = #{<<"scope_ref">> => ?REF, <<"path">> => ?KEY},
            %% Invalid caller IDs must fail before any member/peer/attachment lookup.
            ?assertNot(attach_logic_scope_adapter:admission_precondition(<<"org_dm">>, 0, Rec)),
            ?assertNot(attach_logic_scope_adapter:admission_precondition(<<"org_dm">>, -1, Rec)),
            ?assertEqual(0, meck:num_calls(organization_direct_conversation_access_ds, attachment_member, 2)),
            ?assertEqual(0, meck:num_calls(organization_direct_conversation_repo, conversation_peer, 3)),
            ?assertEqual(0, meck:num_calls(msg_journal_organization_member_revision, precondition, 2)),
            put(created_ms, 101),
            put(member_precondition, {ok, member_guard(101)}),
            ?assertEqual(
                {ok, member_guard(101)},
                attach_logic_scope_adapter:admission_precondition(<<"org_dm">>, 101, Rec)
            ),
            %% Membership changed between visibility inspection and fence read.
            put(member_precondition, {ok, {<<"organization-member:9001:101">>, 8, <<"member">>}}),
            ?assertNot(attach_logic_scope_adapter:admission_precondition(<<"org_dm">>, 101, Rec)),
            put(created_ms, 99),
            put(member_precondition, {ok, member_guard(101)}),
            ?assertNot(attach_logic_scope_adapter:admission_precondition(<<"org_dm">>, 101, Rec))
        end
    ).

member_guard(Uid) ->
    {<<"organization-member:9001:", (integer_to_binary(Uid))/binary>>, 7, <<"member">>}.

lifecycle_guard() ->
    {<<"organization-lifecycle:9001">>, 9, <<"active">>}.

existing_app_org_image_registers_attachment_purpose_test_() ->
    {timeout, 30, fun() -> pure_mock_fixture:run(fun existing_app_registration/0) end}.

existing_app_registration() ->
    pure_mock_fixture:with_mocks(
        [
            {elib_oss, [
                {build_object_key, 4, fun(101, <<"org_dm">>, ?REF, <<"qa.png">>) -> ?KEY end}
            ]},
            {attachment_storage, [
                {registration_location, 3, fun(<<"org_dm">>, _, ?KEY) ->
                    {ok, #{
                        driver => <<"garage">>,
                        namespace => <<"qa">>,
                        container => <<"imboy">>,
                        locator_digest => ?SHA
                    }}
                end}
            ]},
            {elib_pg, [
                {with_physical_guard_retry_tx, 1, fun(F) -> F(conn) end},
                {query, 3, fun(
                    conn,
                    Sql,
                    [Key, _, Scope, Ref, Uid, _, Mime, Name, _, _, _, _, Cipher, Purpose, Anchor]
                ) ->
                    ?assertMatch({_, _}, binary:match(Sql, <<"fn_dv1_register">>)),
                    ?assertEqual(
                        {?KEY, <<"org_dm">>, ?REF, 101, <<"image/png">>, <<"qa.png">>, null,
                            <<"attachment">>, null},
                        {Key, Scope, Ref, Uid, Mime, Name, Cipher, Purpose, Anchor}
                    ),
                    {ok, [#{<<"key">> => Key}]}
                end}
            ]},
            {attach_pending_repo, [
                {read_direct_session, 1, fun(?KEY) ->
                    {ok, #{
                        <<"direct_state">> => <<"RESERVED">>,
                        <<"session_state">> => <<"registered">>,
                        <<"deadline">> => <<"2027-01-01T00:00:00Z">>
                    }}
                end}
            ]}
        ],
        fun() ->
            %% Matches App attachment_direct_pipeline.dart purpose selection.
            ?assertMatch(
                {ok, #{object_key := ?KEY, state := <<"RESERVED">>}},
                attach_direct_logic:register(
                    101,
                    <<"org_dm">>,
                    ?REF,
                    <<"11111111-1111-4111-8111-111111111111">>,
                    <<"qa.png">>,
                    #{<<"purpose">> => <<"attachment">>}
                )
            ),
            ?assertEqual(
                {error, invalid_attachment_contract},
                attach_direct_logic:register(
                    101,
                    <<"org_dm">>,
                    ?REF,
                    undefined,
                    <<"qa.png">>,
                    #{
                        <<"purpose">> => <<"attachment">>,
                        <<"anchor_msg_id">> => <<"wrong-group-anchor">>
                    }
                )
            ),
            ?assertEqual(1, meck:num_calls(elib_pg, query, 3))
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
                        {_, _}, binary:match(Sql, <<"a.scope_ref=$3">>)
                    ),
                    ?assertMatch(
                        {_, _},
                        binary:match(
                            Sql, <<"p.upload_registration->'declaration'->>'scope_ref'=$3">>
                        )
                    ),
                    ?assertMatch(
                        {_, _}, binary:match(Sql, <<"(p.scope_ref IS NULL OR p.scope_ref=$3)">>)
                    ),
                    ?assertMatch(
                        {_, _},
                        binary:match(Sql, <<"a.creator_user_id=$2 AND p.creator_user_id=$2">>)
                    ),
                    ?assertMatch({_, _}, binary:match(Sql, <<"a.cipher IS NULL">>)),
                    IsImage = binary:match(Sql, <<"a.mime_type IN ('image/png'">>) =/= nomatch,
                    case {IsImage, Params} of
                        {true, [?KEY, 101, ?REF, 42]} ->
                            ?assertMatch(
                                {_, _},
                                binary:match(Sql, <<"'purpose' IN ('message','attachment')">>)
                            );
                        {true, [?KEY, 101, ?REF, 42, ?SHA]} ->
                            ?assertMatch(
                                {_, _},
                                binary:match(Sql, <<"'purpose' IN ('message','attachment')">>)
                            ),
                            ?assertMatch({_, _}, binary:match(Sql, <<"a.file_hash256=$5">>));
                        {false, [?KEY, 101, ?REF, 42, ?SHA]} ->
                            ?assertMatch({_, _}, binary:match(Sql, <<"a.file_hash256=$5">>)),
                            ?assertMatch({_, _}, binary:match(Sql, <<"'purpose'='attachment'">>)),
                            ?assertEqual(nomatch, binary:match(Sql, <<"'message','attachment'">>))
                    end,
                    case
                        get(no_row) =:= true orelse
                            (IsImage andalso length(Params) =:= 5 andalso
                                get(wrong_digest) =:= true)
                    of
                        true -> {ok, []};
                        false -> {ok, [#{<<"id">> => 1}]}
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
            ?assert(
                organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, {image, ?SHA})
            ),
            put(wrong_digest, true),
            ?assertNot(
                organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, {image, ?SHA})
            ),
            erase(wrong_digest),
            put(bad_winner, true),
            ?assertNot(organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, image)),
            put(no_row, true),
            ?assertNot(organization_direct_attachment_repo:confirmed(?KEY, 101, ?REF, 42, image)),
            ?assertEqual(4, meck:num_calls(attachment_repo, verify_direct_winner_tx, 2))
        end
    ).

data(Type) ->
    Payload0 = #{<<"uri">> => ?KEY, <<"size">> => 42},
    Payload =
        case Type of
            <<"image">> ->
                Payload0#{<<"width">> => 10, <<"height">> => 12, <<"file_hash256">> => ?SHA};
            <<"file">> ->
                Payload0#{<<"name">> => <<"test.bin">>, <<"file_hash256">> => ?SHA}
        end,
    #{
        journal_auth_context => #{current_uid => 101, auth_did => <<"did-101">>},
        <<"sender_did">> => <<"did-101">>,
        <<"msg_type">> => Type,
        <<"action">> => <<>>,
        <<"e2ee">> => null,
        <<"payload">> => Payload
    }.
