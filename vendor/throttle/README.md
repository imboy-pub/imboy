# IMBoy throttle lifecycle patch / 生命周期补丁

Upstream: `lambdaclass/throttle` 0.3.0, commit
`4f5fb17c9d4a86ba016e7011648ae5dfe539ac01`, MIT (see `LICENSE`).
These source overrides are applied by the root Makefile; do not edit `deps/throttle`.
这些覆盖源码由根 Makefile 装配，禁止直接修改下载后的依赖目录。

- A unique supervisor child owns each scope's configuration/timer. Repeated
  `setup/3` with the same policy is idempotent; changed policies require
  `configure/3`, which retains usage and the existing window end.
- ETS registry and counters belong to `throttle_sup`, so restarting a scope
  worker does not reset usage. A supervisor/application restart loses node-local
  state; IMBoy disables automatic setup and fails closed until explicit boot
  configuration. No durability or cluster-wide quota is claimed.
- Windows use monotonic time and atomic generations. Checks keep the ETS hot
  path; delayed timer messages cannot clear the current window.
- IMBoy only supports the ETS driver. Mnesia is rejected rather than promising
  equivalent monotonic-clock or distributed quota semantics.
- `check/2`, `peek/2` keep the upstream result shapes. `rate_not_set` must be mapped
  to service unavailable by callers, never to a successful admission.

Each source override retains its upstream attribution. `test/lib/throttle_lifecycle_tests.erl`
contains the runtime regression tests; run them through the normal EUnit entry.

A stopped scope worker is unavailable until supervision restarts it. The hot
path checks the worker PID stored in ETS and does not call its mailbox.
