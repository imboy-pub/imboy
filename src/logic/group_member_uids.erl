-module(group_member_uids).
-moduledoc "Normalize initial group member uids coming from JSON payloads.".
-export([normalize/1]).

%% 初始成员 uid 归一化：TSID 在 JSON 中有两种合法形态——十进制字符串
%% （历史客户端）与 64 位整数（工作区 TSID JSON-integer 约定）。
%% 两种都接受，其余类型丢弃；非列表入参（缺失/null/对象）视为空列表。
%% 去重与剔除创建者由调用方继续负责。
-spec normalize(term()) -> [integer()].
normalize(MemberUids) when is_list(MemberUids) ->
    [
        ec_cnv:to_integer(Id)
     || Id <- MemberUids, is_binary(Id) orelse is_integer(Id)
    ];
normalize(_) ->
    [].
