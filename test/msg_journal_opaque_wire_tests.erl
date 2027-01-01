-module(msg_journal_opaque_wire_tests).
-include_lib("eunit/include/eunit.hrl").

request_decode(Op, Args) ->
    Line = msg_journal_transport_codec:request(<<"fixture">>, Op, Args),
    #{<<"op">> := Name, <<"args">> := Wire} = json:decode(Line),
    {Wire, imboy_journal_transport:decode_op(Name, Wire, 5000)}.

opaque_grant_key_test() ->
    T= <<"tn-fixture">>, Raw= <<"enterprise-credential-wire:v1:",159,0:248>>,
    Plain= <<"legacy-bot:99">>, V= <<0,255,131>>,
    {W0,{ok,{expiring_grant,T,{read,Plain},100}}}=request_decode(expiring_grant,[T,{read,Plain},100]),
    ?assertEqual(Plain,maps:get(<<"key">>,maps:get(<<"operation">>,W0))),
    {W,{ok,{expiring_grant,T,{read,Raw},100}}}=request_decode(expiring_grant,[T,{read,Raw},100]),
    ?assertEqual(#{<<"$et_b64">>=>base64:encode(Raw)},maps:get(<<"key">>,maps:get(<<"operation">>,W))),
    Put={put,Raw,{grant,1000,V},2000,V},
    ?assertMatch({_,{ok,{expiring_grant,T,Put,100}}},request_decode(expiring_grant,[T,Put,100])).

opaque_args_invalid_test() ->
    Tag=#{<<"$et_b64">>=>base64:encode(<<159>>)},
    Invalid=[Tag#{<<"extra">>=>true},#{<<"$et_b64">>=><<"nw==\n">>},
        #{<<"$et_b64">>=><<"nw">>},#{<<"$et_b64">>=><<"***">>},#{<<"$et_b64">>=><<>>},
        #{<<"$et_b64">>=>base64:encode(binary:copy(<<159>>,257))},
        #{<<"$et_b64">>=>base64:encode(<<"valid text">>)},#{<<"$et_b64">>=>42},
        <<>>,binary:copy(<<"a">>,257)],
    lists:foreach(fun(K) ->
        Args=#{<<"tenant">>=><<"tn">>,<<"timeout_ms">>=>100,
            <<"operation">>=>#{<<"op">>=><<"read">>,<<"key">>=>K}},
        ?assertEqual({error,<<"bad_request">>},imboy_journal_transport:decode_op(<<"expiring_grant">>,Args,5000))
    end,Invalid).

opaque_lease_identity_and_proof_test() ->
    T= <<"tn">>, S= <<159,0:248>>, D= <<255,1>>,
    I=#{tenant=>T,actor=>1,device=>D,session=>S},
    {Wire,{ok,{ensure_lease_versions,session,I,100}}}=request_decode(ensure_lease_versions,[session,I,100]),
    IW=maps:get(<<"identity">>,Wire),
    ?assertEqual(#{<<"$et_b64">>=>base64:encode(S)},maps:get(<<"session">>,IW)),
    ?assertEqual(#{<<"$et_b64">>=>base64:encode(D)},maps:get(<<"device">>,IW)),
    P=I#{aud=>session,issued_at_ms=>100,expires_at_ms=>1000,versions=>#{actor=>1,device=>1,session=>1}},
    ?assertMatch({_,{ok,{check_session_lease,P,100}}},request_decode(check_session_lease,[P,100])),
    Key={session,T,1,S},
    ?assertMatch({_,{ok,{set_lease_fence,Key,1,active,100}}},request_decode(set_lease_fence,[Key,1,active,100])),
    Bad=Wire#{<<"identity">>:=IW#{<<"session">>:=#{<<"$et_b64">>=>base64:encode(S),<<"other">>=>1}}},
    ?assertEqual({error,<<"bad_request">>},imboy_journal_transport:decode_op(<<"ensure_lease_versions">>,Bad,5000)),
    Text=I#{device:=<<"device">>,session:=<<"session">>},
    {TextWire,{ok,{ensure_lease_versions,session,Text,100}}}=request_decode(ensure_lease_versions,[session,Text,100]),
    ?assertEqual(<<"session">>,maps:get(<<"session">>,maps:get(<<"identity">>,TextWire))).
