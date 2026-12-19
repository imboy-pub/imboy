-module(enterprise_webhook_v324_pg_tests).

%% 原 V3-24 五类事件完整旅程（App 凭证域 configure_tx/3 订阅 + App principal
%% 投递链路）随应用凭证域退役删除；保留 G-1 事件白名单真源断言（封闭 8 值）。
%% ibs_ 系统域 webhook 订阅/投递旅程覆盖见：
%%   enterprise_webhook_source_pg_tests
%%   enterprise_webhook_system_param_http_tests
%%   enterprise_webhook_system_isolation_http_tests
-include_lib("eunit/include/eunit.hrl").

g1_events_whitelist_eight_values_test() ->
    Expected = [
        <<"message.enterprise.accepted">>,
        <<"message.enterprise.failed">>,
        <<"message.enterprise.delivered">>,
        <<"message.enterprise.read">>,
        <<"group.member.changed">>,
        <<"user.mapping.changed">>,
        <<"cs.session.changed">>,
        <<"file.confirmed">>
    ],
    ?assertEqual(Expected, enterprise_webhook_logic:events_whitelist()),
    %% webhook.ping 仍不可订阅
    ?assertEqual(false, lists:member(<<"webhook.ping">>, Expected)).
