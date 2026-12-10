%%% @doc 企业通知 Logic 面（SEC-10b）：登录投递与 pending-link 关联通知。
%%% 存量 admin 判定/通知在 Repo 侧编排，避免 Repo→Logic 跨层调用。
-module(enterprise_user_notice_logic).

-export([notify_linked_tx/3, attach/2, list_unseen/1, confirm_seen/2]).

-include("log.hrl").

%% @doc pending-link 消费成功后：给本人写一条“已通过 X 企业关联”。
-spec notify_linked_tx(any(), integer(), integer()) -> ok | {error, term()}.
notify_linked_tx(Conn, UserId, OrgId) ->
    enterprise_user_notice_repo:notify_linked_tx(Conn, UserId, OrgId).

%% @doc 登录成功后投递未读通知；任何失败都原样返回 Data（不阻塞登录）。
-spec attach(integer(), map()) -> map().
attach(UserId, Data) ->
    try
        case list_unseen(UserId) of
            {ok, []} -> Data;
            {ok, Notices} -> Data#{<<"enterprise_notices">> => Notices};
            _ -> Data
        end
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_notice_attach_failed, UserId, Reason}),
            Data
    end.

-spec list_unseen(integer()) -> {ok, [map()]} | {error, term()}.
list_unseen(UserId) ->
    notice_transaction(fun(Conn) ->
        enterprise_user_notice_repo:list_unseen_tx(Conn, UserId, 20)
    end).

-spec confirm_seen(integer(), term()) -> ok | {error, term()}.
confirm_seen(UserId, Ids) when is_list(Ids), Ids =/= [], length(Ids) =< 20 ->
    Parsed = lists:map(fun notice_id/1, Ids),
    case lists:member(invalid, Parsed) of
        true -> {error, invalid_request};
        false -> confirm_ids(UserId, Parsed)
    end;
confirm_seen(_UserId, _Ids) ->
    {error, invalid_request}.

confirm_ids(UserId, Ids) ->
    notice_transaction(fun(Conn) ->
        enterprise_user_notice_repo:confirm_seen_tx(Conn, UserId, Ids)
    end).

notice_transaction(Fun) ->
    case elib_pg:with_tx(Fun) of
        {rollback, Reason} -> {error, Reason};
        Result -> Result
    end.

notice_id(Text) when is_binary(Text), byte_size(Text) > 0, byte_size(Text) =< 19 ->
    try binary_to_integer(Text) of
        Id when Id > 0, Id =< 9223372036854775807 ->
            case integer_to_binary(Id) of
                Text -> Id;
                _ -> invalid
            end;
        _ ->
            invalid
    catch
        error:badarg -> invalid
    end;
notice_id(_) ->
    invalid.
