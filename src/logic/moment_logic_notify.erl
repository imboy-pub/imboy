-module(moment_logic_notify).
-moduledoc "moment 通知辅助函数 / notification helpers。".
-dialyzer({nowarn_function, [safe_send/4]}).
-compile([nowarn_deprecated_catch]).
%%%
% moment notification helpers
%%%
%% Internal cross-cutting helper. Keep notification glue behind moment_logic.

-export([notify_post_liked/3]).

-include("log.hrl").

-spec notify_post_liked(integer(), integer(), integer()) -> ok.
notify_post_liked(FromUid, PostId, AuthorUid) ->
    case FromUid =:= AuthorUid of
        true ->
            ok;
        false ->
            Payload = #{
                <<"moment_id">> => PostId,
                <<"from_uid">> => FromUid
            },
            safe_send([AuthorUid], <<"moment_like">>, Payload, no_save)
    end.

-spec safe_send([integer()], binary(), map(), atom()) -> ok.
safe_send([], _Action, _Payload, _Mode) ->
    ok;
safe_send(ToUids, Action, Payload, Mode) ->
    try
        _ = msg_s2c_ds:send(0, ToUids, Action, <<>>, null, Payload, Mode),
        ok
    catch
        Class:Reason:Stacktrace ->
            ?DEBUG_LOG("moment s2c notify failed: ~p", [{Class, Reason, Stacktrace}]),
            ok
    end.
