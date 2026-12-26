-module(enterprise_signed_authority_tests).
-include_lib("eunit/include/eunit.hrl").

trusted_callback_runs_only_after_nonce_reservation_test() ->
    AppRepo = enterprise_application_credential_repo,
    IntegrationRepo = enterprise_integration_access_key_repo,
    AppStatus = enterprise_application_repo,
    IntegrationStatus = enterprise_integration_system_repo,
    Access = enterprise_internal_access_repo,
    Nonces = enterprise_internal_signature_repo,
    Routes = enterprise_internal_routes,
    Modules = [AppRepo, IntegrationRepo, AppStatus, IntegrationStatus, Access, Nonces, Routes],
    [ok = meck:new(Module, [non_strict, no_link]) || Module <- Modules],
    TenantBefore = application:get_env(imboy, journal_lease_tenant),
    KeyBefore = application:get_env(imboy, postgre_aes_key),
    Expiry = elib_dt:add(elib_dt:now(), {3600, second}),
    AppRow = #{
        <<"id">> => 41,
        <<"application_id">> => 51,
        <<"status">> => <<"active">>,
        <<"expires_at">> => Expiry
    },
    SystemRow = #{
        <<"id">> => 41,
        <<"integration_system_id">> => 61,
        <<"status">> => <<"active">>,
        <<"expires_at">> => Expiry
    },
    Secret = binary:copy(<<"synthetic signing material ">>, 2),
    try
        ok = application:set_env(imboy, journal_lease_tenant, {dedicated, <<"qa-enterprise">>}),
        ok = application:set_env(imboy, postgre_aes_key, binary:copy(<<"ephemeral-key">>, 3)),
        ok = meck:expect(AppRepo, find_by_prefix_tx, fun(conn, <<"r10legacy_101">>) ->
            {ok, AppRow}
        end),
        ok = meck:expect(
            IntegrationRepo,
            find_by_prefix_tx,
            fun(conn, <<"ibs_201">>) -> {ok, SystemRow} end
        ),
        [
            ok = meck:expect(Module, signing_secret, fun(_) -> {ok, Secret} end)
         || Module <- [AppRepo, IntegrationRepo]
        ],
        [
            ok = meck:expect(Module, touch_last_used_tx, fun(conn, 41) -> ok end)
         || Module <- [AppRepo, IntegrationRepo]
        ],
        ok = meck:expect(AppStatus, find_by_id_tx, fun(conn, 51) ->
            {ok, #{<<"status">> => <<"active">>, <<"organization_id">> => 91}}
        end),
        ok = meck:expect(IntegrationStatus, find_by_id_tx, fun(conn, 61) ->
            {ok, #{<<"status">> => <<"active">>}}
        end),
        ok = meck:expect(Access, resolve_integration_organization_tx, fun(conn, Ctx, <<"org">>) ->
            {ok, Ctx#{organization_id => 92}}
        end),
        ok = meck:expect(Routes, match, fun(_, _) -> {ok, #{org_policy => binding}} end),
        ok = meck:expect(Nonces, reserve_tx, fun(conn, Domain, 41, Nonce, _) ->
            case get({nonce, Domain, Nonce}) of
                undefined ->
                    put({nonce, Domain, Nonce}, accepted),
                    ok;
                accepted ->
                    {error, invalid_credential}
            end
        end),
        Path = <<"/api/internal/v1/messages/direct">>,
        App = signed(<<"r10legacy_101">>, Path, Secret),
        Integration = signed(<<"ibs_201">>, Path, Secret),
        %% R04（IMBOY_Internal_API_ROOT）：旧应用凭证腿在认证分发处
        %% fail-closed，可信回调不得运行；Journal wire 的跨域隔离性质仍在
        %% ibs_ 腿内以 App wire 为"他域"样本验证（机器级性质，非认证面）。
        Use = fun(#{source_kind := integration_system} = Ctx, Value, Exp) ->
            ?assertEqual(
                accepted, get({nonce, integration_system, <<"qa_signed_nonce_both_domains">>})
            ),
            ?assertEqual(Secret, Value),
            ?assertEqual(Expiry, Exp),
            Wire = Integration,
            Other = App,
            NowMs = erlang:system_time(millisecond),
            ExpiresMs = min(NowMs + 3600000, elib_dt:rfc3339_to(Exp, millisecond)),
            BoundCtx = Ctx#{organization_binding => {8, ExpiresMs}},
            OrgFence = {8, ExpiresMs},
            {ok, Cipher} = msg_journal_enterprise_credential:seal_wire(
                Wire, BoundCtx#{organization_revision => 17}, Value, ExpiresMs, NowMs, 99, 5, 7
            ),
            {ok, #{credential_id := 41, organization_id := 92}, #{signing_secret := Decrypted}, 99,
                5, 7, 17, OrgFence,
                0} =
                msg_journal_enterprise_credential:open_wire(Wire, ExpiresMs, Cipher, NowMs),
            ?assertEqual(
                {error, invalid_grant},
                msg_journal_enterprise_credential:open_wire(Other, ExpiresMs, Cipher, NowMs)
            ),
            ?assert(
                enterprise_internal_signature:verify(
                    Decrypted, <<"POST">>, Path, <<>>, <<"{}">>, Wire
                )
            ),
            ?assertNot(
                enterprise_internal_signature:verify(
                    Decrypted, <<"POST">>, Path, <<>>, <<"changed">>, Wire
                )
            ),
            {ok, Ctx}
        end,
        MustNotRun = fun(_, _, _) -> error(callback_after_rejection) end,
        %% R04：旧前缀凭证（即使真实存在且 active）→ invalid_credential
        ?assertEqual(
            {error, invalid_credential},
            enterprise_internal_auth:with_signed_authority_tx(
                conn, <<"POST">>, Path, <<>>, <<"{}">>, App, MustNotRun
            )
        ),
        ?assertMatch(
            {ok, #{source_kind := integration_system, integration_system_id := 61}},
            enterprise_internal_auth:with_signed_authority_tx(
                conn, <<"POST">>, Path, <<>>, <<"{}">>, Integration, Use
            )
        ),
        ?assertEqual(
            {error, invalid_credential},
            enterprise_internal_auth:with_signed_authority_tx(
                conn, <<"POST">>, Path, <<>>, <<"{}">>, App, MustNotRun
            )
        ),
        ?assertEqual(
            {error, invalid_credential},
            enterprise_internal_auth:with_signed_authority_tx(
                conn, <<"POST">>, Path, <<>>, <<"{}">>, Integration, MustNotRun
            )
        ),
        Fresh = Integration#{nonce := <<"qa_distinct_signed_nc">>},
        FreshSigned = Fresh#{
            signature := enterprise_internal_signature:sign(
                Secret, <<"POST">>, Path, <<>>, <<"{}">>, Fresh
            )
        },
        {ok, Context} = enterprise_internal_auth:authenticate_signed_tx(
            conn, <<"POST">>, Path, <<>>, <<"{}">>, FreshSigned
        ),
        ?assertEqual(false, lists:member(Secret, maps:values(Context))),
        ?assertEqual(false, lists:member(Expiry, maps:values(Context)))
    after
        restore(journal_lease_tenant, TenantBefore),
        restore(postgre_aes_key, KeyBefore),
        [meck:unload(Module) || Module <- Modules]
    end.

restore(Key, {ok, Value}) -> application:set_env(imboy, Key, Value);
restore(Key, undefined) -> application:unset_env(imboy, Key).

signed(Prefix, Path, Secret) ->
    Now = integer_to_binary(erlang:system_time(second)),
    Headers = #{
        <<"x-imboy-credential">> => Prefix,
        <<"x-imboy-timestamp">> => Now,
        <<"x-imboy-organization">> => <<"org">>,
        <<"x-imboy-nonce">> => <<"qa_signed_nonce_both_domains">>,
        <<"x-imboy-signature">> => <<"sha256=", (binary:copy(<<"0">>, 64))/binary>>
    },
    Parsed =
        case enterprise_internal_signature:parse(Headers, binary_to_integer(Now)) of
            {ok, Ok} ->
                Ok;
            {error, _} ->
                %% Retired legacy prefix no longer parses; build the historical
                %% Signed shape directly so the rejection/non-interference
                %% assertions can still feed it into the authority helper.
                #{
                    prefix => Prefix,
                    credential_domain => application,
                    timestamp => Now,
                    seconds => binary_to_integer(Now),
                    nonce => <<"qa_signed_nonce_both_domains">>,
                    algorithm => sha256,
                    signature => <<>>
                }
        end,
    Signed = Parsed#{headers => Headers},
    Signed#{
        signature := enterprise_internal_signature:sign(
            Secret, <<"POST">>, Path, <<>>, <<"{}">>, Signed
        )
    }.
