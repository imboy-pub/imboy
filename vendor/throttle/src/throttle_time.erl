%% Based on lambdaclass/throttle 0.3.0 (MIT); see ../README.md.
-module(throttle_time).
-export([now/0, interval/1, schedule_reset/1, left_til/1]).

now() -> erlang:monotonic_time(millisecond).

interval(per_day) -> 86400000;
interval(per_hour) -> 3600000;
interval(per_minute) -> 60000;
interval(per_second) -> 1000;
interval(Ms) when is_integer(Ms), Ms > 0 -> Ms.

schedule_reset(Period) -> ?MODULE:now() + interval(Period).
left_til(Deadline) -> max(0, Deadline - ?MODULE:now()).
