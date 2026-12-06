-module(msg_journal_projector_c2c_domain_tests).
%% F-M09-02（2026-12-06 M09 演练发现）守卫：C2C projector 消费域=唯一 c2c: 前缀
%% 分区；探针/工具分区按域跳过+WARN 留痕，绝不静默吞掉；异形条目放行给
%% partition_watermarks 的 {invalid_partition_entry,_} fail-closed 校验。

-include_lib("eunit/include/eunit.hrl").

c2c_domain_partitions_filter_test() ->
    Partitions = [
        {<<"c2c:100:200">>, 7},
        {<<"m09-smoke-partition">>, 1},
        {<<"probe-only">>, unknown},
        <<"c2c:300:400">>
    ],
    Kept = msg_journal_projector:c2c_domain_partitions(Partitions),
    ?assertEqual([{<<"c2c:100:200">>, 7}, <<"c2c:300:400">>], Kept).

c2c_domain_partitions_malformed_passthrough_test() ->
    Kept = msg_journal_projector:c2c_domain_partitions([{tag, 1}]),
    ?assertEqual([{tag, 1}], Kept).
