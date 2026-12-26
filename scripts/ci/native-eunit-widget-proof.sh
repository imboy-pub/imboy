#!/usr/bin/env bash
# Relay test asset IDs to the real proof worker under its separate login.
set -euo pipefail
umask 077
queue=${W601_PROOF_QUEUE:?}
[[ -d "$queue" && "$EB_PROOF_PG_HOST" == 127.0.0.1 &&
   "$EB_PROOF_STORAGE_ENDPOINT" =~ ^http://127[.]0[.]0[.]1:[0-9]+$ ]]
shopt -s nullglob
# 目录被清扫删除也视为停机信号：sweep 会先 touch stop 再立刻删目录，仅凭
# -e stop 会在目录消失后重新变回"继续"而空转。
while [[ -d "$queue" && ! -e "$queue/stop" ]]; do
  for request in "$queue"/*.request; do
    job=${request%.request}
    asset=${job##*/}
    [[ "$asset" =~ ^[1-9][0-9]{0,18}$ ]] || continue
    mv "$request" "$job.accepted"
    rc=0
    timeout 10s escript priv/workers/enterprise_direct_proof.escript "$asset" > "$job.log" 2>&1 || rc=$?
    printf '%s\n' "$rc" > "$job.exit.tmp"
    mv "$job.exit.tmp" "$job.exit"
  done
  sleep 0.2
done
