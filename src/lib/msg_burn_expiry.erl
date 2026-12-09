-module(msg_burn_expiry).
-moduledoc "Pure accepted-time expiry calculation shared by Logic and Repo layers.".

-include("log.hrl").

-export([calc_expire_at/2]).

%% R05-A: anchor expiry to the trusted server acceptance time. Invalid input
%% drops burn metadata rather than inventing a deadline from the local clock.
-spec calc_expire_at(binary(), integer() | undefined) -> binary() | null.
calc_expire_at(_AcceptedAt, undefined) ->
    null;
calc_expire_at(_AcceptedAt, 0) ->
    null;
calc_expire_at(AcceptedAt, ExpireSecs) when is_integer(ExpireSecs), ExpireSecs > 0 ->
    case elib_dt:rfc3339_to(AcceptedAt, millisecond) of
        AcceptedMs when is_integer(AcceptedMs) ->
            elib_dt:to_rfc3339(AcceptedMs + ExpireSecs * 1000, millisecond, "Z");
        Err ->
            ?WARN_LOG(
                "burn accepted_at parse failed ~p: ~p; drop burn metadata (no fake deadline)",
                [AcceptedAt, Err]
            ),
            null
    end;
calc_expire_at(_AcceptedAt, _) ->
    null.
