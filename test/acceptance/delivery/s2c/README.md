# S2C acceptance / S2C 专项验收

Owned by messaging reliability, tracking [#223](https://github.com/imboy-pub/imboy/issues/223).
These runners operate on synthetic fixtures in a dedicated test environment.

- `s2c_pg30.py` is the 1800-second deployed-protocol entrypoint. It stops the
  explicitly confirmed PostgreSQL container, restores that same ID in `finally`,
  and checks action receipts, projection checkpoints and independent device ACKs.
- `s2c_observed_apply_test.dart` is a fixture copied temporarily into a prepared
  Flutter candidate. It applies observed notification frames to host SQLite
  before the protocol probe sends the real ACK. This does not prove phone UI.
- `run-pg.sh` creates a private PostgreSQL cluster on port 18143 and exercises
  production projection SQL with staging failures and process termination.
- `device/run.sh` uses a separate private cluster on port 18144 for per-DID
  inbox/ACK checks. `cross/run.sh` uses port 18145 and a private Ra directory for
  Backend handler → guarded Ra → PostgreSQL projection. Set `PG_BIN` for the
  cross suite; omitting it only exercises the Ra portion.

详见 [停库命令与判据](../../../../docs/guides/operations/s2c-pg30.md)。
短时 PostgreSQL、单节点 Ra、协议探针、宿主 SQLite 和真机 UI 是独立证据。
Run these suites serially. Each short runner owns and removes only its temporary
cluster/directory, stops it on exit, and requires prepared candidate beams.
The long probe leaves its synthetic business rows in the dedicated deployment
for inspection. It does not clean unrelated user data.

The dependency-free oracle regression is discovered by Backend CI on OTP 29:

```bash
python3 -m unittest discover -s test/scripts -p test_s2c_pg30.py -v
```

The live 30-minute run is manual and remains **NOT_RUN** until its JSONL and
deployment/device evidence have been reviewed. A `protocol_probe_pass` receipt
keeps overall Issue #223 acceptance **BLOCKED** while the remaining classes or
devices lack proof.
