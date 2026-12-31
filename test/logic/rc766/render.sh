#!/usr/bin/env bash
# Emit a rollback-only fixture for an isolated test database with migration 412.
set -euo pipefail
cd "$(dirname "$0")"
cat before.sql ../../../priv/migrations/00000414_c2c_attachment_ref.up.sql
awk '
/Sql = <</ { active=1; next }
active && />>/ { active=0; next }
active && /"/ { sub(/^[[:space:]]*"/,""); sub(/"$/,""); sql=sql $0 }
END { if (sql !~ /^SELECT /) exit 1; print "PREPARE check_ref(bigint,bigint) AS " sql ";" }
' ../../../src/repo/c2c_attachment_ref_repo.erl
cat after.sql ../../../priv/migrations/00000414_c2c_attachment_ref.down.sql
echo 'ROLLBACK;'
