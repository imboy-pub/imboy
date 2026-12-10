%%% @doc 企业通知 Logic 面（SEC-10b）：登录投递与 pending-link 关联通知。
%%% 存量 admin 判定/通知在 Repo 侧编排，避免 Repo→Logic 跨层调用。
-module(enterprise_user_notice_logic).

-export([notify_linked_tx/3, attach/2]).

-include("log.hrl").

%% @doc pending-link 消费成功后：给本人写一条“已通过 X 企业关联”。
-spec notify_linked_tx(any(), integer(), integer()) -> ok | {error, term()}.
notify_linked_tx(Conn, UserId, OrgId) ->
    enterprise_user_notice_repo:notify_linked_tx(Conn, UserId, OrgId).

%% @doc 登录成功后投递未读通知；任何失败都原样返回 Data（不阻塞登录）。
-spec attach(integer(), map()) -> map().
attach(UserId, Data) ->
    try
        case
            elib_pg:with_tx(fun(Conn) ->
                enterprise_user_notice_repo:take_unseen_tx(Conn, UserId, 20)
            end)
        of
            {ok, []} -> Data;
            {ok, Notices} -> Data#{<<"enterprise_notices">> => Notices};
            _ -> Data
        end
    catch
        _Class:Reason ->
            ?WARN_LOG({enterprise_notice_attach_failed, UserId, Reason}),
            Data
    end.
