-module(msg_journal_enterprise_system_group_tests).
-include_lib("eunit/include/eunit.hrl").

target_scope_rejects_aliases_test() ->
    P = <<"/api/internal/v1/groups/19/messages">>,
    Input = #{sender_mode => <<"system">>, msg_type => <<"text">>, content => <<"OA">>},
    ?assertEqual({ok,{<<"system">>,undefined,{group,19},inline}},
        msg_journal_enterprise_direct_intent:target_scope(P,Input)),
    lists:foreach(fun(Alias) ->
        ?assertEqual({error,invalid_request},msg_journal_enterprise_direct_intent:target_scope(P,
            Input#{Alias => <<"fake">>}))
    end,[sender_user_id,as_user_id,actor_user_id,sender_display_name,sender_name,system_name,display_name,system_display_name]),
    ?assertEqual({error,invalid_request},msg_journal_enterprise_direct_intent:target_scope(
        <<"/api/internal/v1/channels/19/messages">>,Input)),
    ?assertEqual({error,invalid_request},msg_journal_enterprise_direct_intent:target_scope(
        <<"/api/internal/v1/groups/019/messages">>,Input)),
    ?assertEqual({error,invalid_request},msg_journal_enterprise_direct_intent:target_scope(P,
        Input#{msg_type := <<"file">>})).

system_wire_origin_requires_typed_admission_test() ->
    A = #{<<"organization_id">>=>3,<<"source_kind">>=><<"integration_system">>,
        <<"source_id">>=>1,<<"sender_kind">>=><<"system">>,<<"row_id">>=>77,
        <<"display_name">>=><<"OA system">>,<<"correlation_id">>=><<"request-1">>},
    Body = #{<<"group_id">>=>19,<<"from_id">>=>999,<<"sender_did">>=><<"enterprise-http:v1">>,
        <<"msg_id">>=><<"system-msg">>,<<"created_at">>=>1000,<<"text">>=><<"announcement">>,
        <<"enterprise_attribution">>=>A},
    Event = #{schema_version=>5,enterprise_admitted=>true,payload=>jsone:encode(Body)},
    {ok,Decoded}=msg_journal_c2g_event:decode_event(Event),
    ?assertEqual(999,maps:get(from_id,Decoded)),
    Origin=maps:get(<<"origin">>,maps:get(payload,Decoded)),
    ?assertEqual(#{<<"kind">>=><<"integration_system">>,<<"integration_system_id">>=>1,
        <<"sender_kind">>=><<"system">>,<<"system_display_name">>=><<"OA system">>},Origin),
    ?assertEqual(A,maps:get(enterprise_attribution,Decoded)),
    ?assertEqual({error,invalid_c2g_journal_event},msg_journal_c2g_event:decode_event(maps:remove(enterprise_admitted,Event))),
    ?assertEqual({error,invalid_c2g_journal_event},msg_journal_c2g_event:decode_event(Event#{schema_version:=1})),
    lists:foreach(fun(Bad) ->
        ?assertEqual({error,invalid_c2g_journal_event},msg_journal_c2g_event:decode_event(
            Event#{payload:=jsone:encode(Body#{<<"enterprise_attribution">>:=Bad})}))
    end,[A#{<<"sender_kind">>:=<<"human">>},A#{<<"source_kind">>:=<<"application">>},
         A#{<<"display_name">>:=<<>>},A#{<<"correlation_id">>:=<<0>>},A#{<<"sender_user_id">>=>999}]).
