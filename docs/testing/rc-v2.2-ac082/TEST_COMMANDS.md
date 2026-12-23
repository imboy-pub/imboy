# AC-082 实际命令与证据 / Commands and evidence

Backend `d875dcc32`; Journal `9854dbab`; acceptance harness `31ca68c22`. The native build used OTP 29.2.1 / ERTS 17.1.4 on macOS ARM64. PostgreSQL 18.7 ran on the task-owned Docker project; SQL fingerprints from the host and container matched. Do not reuse production, another run's EPMD, DB, ports, private files or credentials.

## C2G

Recorded build/compile commands, with paths replaced by placeholders:

```sh
IMBOYENV=pro ERL_AFLAGS='+S 1:1 +SDcpu 1 +SDio 1' gmake -j1 rel RELX_TAR=0
CARGO_TARGET_DIR="$OWNED_BUILD" cargo build --offline --locked --jobs 1 \
  --manifest-path test/acceptance/textguard/ac082_cipher/Cargo.toml
erlc -Werror -o "$OWNED_PROBE_EBIN" test/acceptance/textguard/ac082_wal_e2ee_probe.erl
erlc +nowarn_deprecated_catch -Werror -o "$OWNED_PROBE_EBIN" \
  test/common/ewh_http_fixture.erl test/support/textguard_grpcbox_transport.erl
```

使用独占 release 的 `bin/imboy eval`，显式选择独占 EPMD 并加载专用测试模块。HTTP、gRPC 各提供独立新密文、msg_id 及真实认证的本地合成发件／收件设备。入口为 `ac082_wal_e2ee_probe:run(Transport, PrivateCipherFile, FreshMessageId)`；两个 transport 依次为 `http` 和 `grpc`。全局 E2EE 为 optional，测试群模式为 1。未改生产释放策略。 / The probes exercised the stock authenticated WebSocket and Journal paths, with group-scoped E2EE required.

原始、脱敏运行记录 / Raw sanitized receipts: RC task package `run/ac082-20261223/raw/{http-final,grpc-final}.{receipt,json}`. The [matrix](TEST_MATRIX.tsv) records exit status, elapsed time and SHA-256. `http-attempt4` is the separate global-required rejection; do not count it as the same configuration or a positive pass.

`bin/imboy eval` 退出 0 仅表示 RPC 调用结束。必须同时检查探针返回的 `status`；例如全局强制轮退出 0、`status=FAIL`，不计 PASS。仅当退出 0 且主动检查 `status=PASS` 时才算通过。 / A zero eval exit does not override a failed acceptance result.

本轮外层执行器以显式 PASS 为准：两组正式 C2G wrapper exit 0；全局强制诊断 wrapper exit 1（eval exit 0）。构建及配置绑定参照 `build.result`、`dependency-pin.log`、两份 `backend-ready*.json` 和 `probe-source.sha256`，不要从简短消息回执单独推断运行环境。

## C2C

诊断源码及工具在任务包 `run/ac082-20261223/c2c-diagnostic/`，不含私有运行配置或生成向量。使用专有运行目录，按 `olm/Cargo.lock` 生成两份全新本地向量；两种检测传输分别走正常登录设备。使用确实通过的同等明文对照作为先决条件。

```sh
ERL_AFLAGS='+S 1:1 +SDcpu 1 +SDio 1' erlc -Werror -o "$OWN/probe-ebin" "$OWN/ac082_personal_diag.erl"
python3 "$OWN/run-c2c-diagnostic.py" "$OWN" http personal2
python3 "$OWN/run-c2c-diagnostic.py" "$OWN" grpc personal2
```

Both diagnostic wrappers exited 1 with an observed failure. `raw/{http-personal2,grpc-personal2}.{receipt,json,log}` records the separate synthetic messages, exact reply, and positive plaintext controls.

## T04

定向入口为当前仓库 CI 使用的 `make eunit-local`，仅替换隔离参数。官方的 TextGuard 测试夹具初始化入口参考 `scripts/ci/native-eunit-run.sh`；合成秘密文件和配置均不归档。

```sh
nice -n 18 gmake -j1 eunit-local EUNIT_CONFIG="$OWNED_CONFIG_BASENAME" \
  EUNIT_USE_RELAY=0 EUNIT_RELAY_TARGET="$OWNED_PG_PORT" \
  EUNIT_HTTP_PORT="$OWNED_HTTP" EUNIT_HTTP_ADM_PORT="$OWNED_ADM" \
  TEST_COMPILE_JOBS=1 EUNIT_OPTS=verbose \
  EUNIT_MODS='textguard_business_tests textguard_shadow_tests textguard_integration_tests msg_journal_c2g_encryption_tests msg_journal_c2g_device_ack_tests msg_journal_device_ack_tests e2ee_safety_contract_tests'
```

`raw/targeted-command.json`、`raw/targeted-result.json` 和脱敏 `raw/targeted.log` 对应同一次命令；`raw/case-results.jsonl` 保留逐例结果。 / The exact command, final exit, sanitized output and per-case records are kept together.
