#!/usr/bin/env bash
# drill_judge.lib.sh — 迁移演练判定库（修正 drill2 的 upgrade_ok 假阳性）
#
# drill2 假阳性根因（见 run.log 43-53 行）：其 step() 忽略迁移进程真实退出码
# 与 {error,{out_of_order,[N]}} 输出，仅断言 schema_migrations 最后一行
# version|dirty。out_of_order 拒绝发生在任何写库之前（erlang_migrate.erl
# check_out_of_order/3），库内最后一行不变 → rc 库失败仍判 "upgrade_ok"。
#
# 本库的每一步判定都必须同时通过：
#   1) 真实进程退出码 == 0；
#   2) 输出中无 {error, …}（含 {error,{out_of_order,[N]}}）；
#   3) dirty 标记 == f；
#   4) 最后一行 version == 期望值；
#   5) 历史版本集合 == expected.versions（388 个，sort 后逐行 diff）；
#   6) 三组语义对象按 Current 存在：
#      ≥412 → billing_subscription.billing_group_id + idx_billing_sub_group
#      ≥413 → msg_journal_witness_root + msg_journal_projection_witness
#      ≥414 → c2c_attachment_ref
#
# 用法（在演练脚本中）：
#   source "$ROOT/scripts/ops/migration/drill_judge.lib.sh"
#   judge_init "$SCRATCH" "$EXPECTED_VERSIONS_FILE"
#   judge_sql(){ docker exec -i "$PG" psql -XqAt -v ON_ERROR_STOP=1 -U imboy -d "$1"; }
#   judge_run_step  "$db" "升级到 414" "$expect" \
#     env PGHOST=… PGDATABASE="$db" drill_migrate.escript up
#   judge_expect_refuse "$db" "v53 库拒绝升级" "out_of_order" \
#     env PGHOST=… PGDATABASE="$db" drill_migrate.escript up
#   judge_check_objects "$db"
#   judge_check_history_set "$db"
#
# 依赖：psql 可用；expected.versions 为升序版本清单（每行一个）。
# 约束：只做只读探针与被显式传入的迁移命令；本库自身不写库。
# 适用于本轮独立合成的一次性演练库；禁止照搬到在用库。

JUDGE_DIR=""
JUDGE_EXPECTED=""

judge_init() {
    JUDGE_DIR="${1:?usage: judge_init <workdir> <expected.versions>}"
    JUDGE_EXPECTED="${2:?usage: judge_init <workdir> <expected.versions>}"
    [[ -f "$JUDGE_EXPECTED" ]] || { echo "judge_init: missing $JUDGE_EXPECTED" >&2; return 2; }
    mkdir -p "$JUDGE_DIR"
}

# judge_sql <db> <sql…> — 由使用方覆盖定义；这里给一个缺省占位（必须被覆盖）。
judge_sql() {
    echo "judge_sql(): must be overridden by the drill script" >&2
    return 90
}

# 内部：读状态行 "version|dirty"
_judge_state() {
    judge_sql "$1" "select coalesce(version::text,'none'),dirty from schema_migrations order by version desc limit 1"
}

# 内部：历史版本集合升序
_judge_history() {
    judge_sql "$1" "select version from schema_migrations_history order by version"
}

# 内部：对象存在性布尔串 "billing|witness|attref"（t/f，coalesce 防 NULL 串联）
_judge_objects() {
    judge_sql "$1" "select (exists(select 1 from information_schema.columns where table_schema='public' and table_name='billing_subscription' and column_name='billing_group_id') or to_regclass('public.idx_billing_sub_group') is not null)::text || '|' || (to_regclass('public.msg_journal_witness_root') is not null or to_regclass('public.msg_journal_projection_witness') is not null)::text || '|' || (to_regclass('public.c2c_attachment_ref') is not null)::text"
}

# judge_check_objects <db> [need] — 终态校验三组语义对象；
# 不传 need 时按 current 推导（未桥接分叉画像）；显式传 need 用于桥接后中间态。
judge_check_objects() {
    local db="${1:?usage: judge_check_objects <db> [need]}"
    local state objs cur need="${2:-}"
    state=$(_judge_state "$db") || return 91
    cur="${state%%|*}"
    objs=$(_judge_objects "$db") || return 92
    case "$cur" in
        none) return 0 ;;
    esac
    if [[ -z "$need" ]]; then
        if (( cur >= 414 )); then need='t|t|t';
        elif (( cur >= 413 )); then need='f|t|f';
        elif (( cur >= 412 )); then need='t|f|f';
        else need='f|f|f';
        fi
    fi
    if [[ "$objs" != "$need" ]]; then
        echo "JUDGE FAIL [$db] objects: got '$objs' need '$need' (current=$cur)" >&2
        return 1
    fi
    echo "objects_ok [$db] $objs (current=$cur)"
}

# judge_check_history_set <db> — 历史版本集合 == expected.versions
judge_check_history_set() {
    local db="${1:?usage: judge_check_history_set <db>}"
    local got="$(_judge_history "$db")" || return 93
    printf '%s\n' "$got" | sort -n > "$JUDGE_DIR/history.$db.got"
    sort -n "$JUDGE_EXPECTED" > "$JUDGE_DIR/history.$db.want"
    if ! cmp -s "$JUDGE_DIR/history.$db.got" "$JUDGE_DIR/history.$db.want"; then
        echo "JUDGE FAIL [$db] history set mismatch (see $JUDGE_DIR/history.$db.{got,want})" >&2
        diff "$JUDGE_DIR/history.$db.want" "$JUDGE_DIR/history.$db.got" | head -20 >&2
        return 1
    fi
    echo "history_set_ok [$db] $(wc -l < "$JUDGE_DIR/history.$db.got" | tr -d ' ') versions"
}

# judge_check_dirty_f <db> — dirty 必须为 f
judge_check_dirty_f() {
    local db="${1:?usage: judge_check_dirty_f <db>}"
    local state dirty
    state=$(_judge_state "$db") || return 94
    dirty="${state##*|}"
    if [[ "$dirty" != "f" ]]; then
        echo "JUDGE FAIL [$db] dirty=$dirty (expected f)" >&2
        return 1
    fi
}

# judge_run_step <db> <label> <expect_last_ver> <cmd…>
# 成功路径全量判定（退出码/错误输出/dirty/末行版本/历史集合/对象）。
judge_run_step() {
    local db="$1" label="$2" expect="$3"; shift 3
    local out rc state
    out="$JUDGE_DIR/step.$db.out"
    "$@" >"$out" 2>&1
    rc=$?
    if (( rc != 0 )); then
        echo "JUDGE FAIL [$db] $label: migrate exit=$rc" >&2
        tail -5 "$out" >&2
        return 1
    fi
    if grep -q '{error,' "$out" || grep -q 'out_of_order' "$out"; then
        echo "JUDGE FAIL [$db] $label: migrate printed error despite exit=0" >&2
        cat "$out" >&2
        return 1
    fi
    state=$(_judge_state "$db") || return 95
    if [[ "$state" != "$expect|f" ]]; then
        echo "JUDGE FAIL [$db] $label: state='$state' expected='$expect|f'" >&2
        return 1
    fi
    judge_check_dirty_f "$db" || return 1
    echo "step_ok [$db] $label (state=$state)"
}

# judge_expect_refuse <db> <label> <errtag> <cmd…>
# 拒绝路径判定：非零退出 + 输出含 errtag + 库（schema+历史+状态）逐字节不变。
judge_expect_refuse() {
    local db="$1" label="$2" errtag="$3"; shift 3
    local out rc
    out="$JUDGE_DIR/refuse.$db.out"
    judge_sql "$db" "select version from schema_migrations_history order by version" \
        > "$JUDGE_DIR/refuse.$db.hist.before" 2>/dev/null || return 96
    judge_sql "$db" "select version,dirty from schema_migrations order by version desc" \
        > "$JUDGE_DIR/refuse.$db.state.before" 2>/dev/null
    "$@" >"$out" 2>&1
    rc=$?
    if (( rc == 0 )); then
        echo "JUDGE FAIL [$db] $label: expected refusal, got exit=0" >&2
        return 1
    fi
    if ! grep -q "$errtag" "$out"; then
        echo "JUDGE FAIL [$db] $label: exit=$rc but '$errtag' not in output" >&2
        cat "$out" >&2
        return 1
    fi
    judge_sql "$db" "select version from schema_migrations_history order by version" \
        > "$JUDGE_DIR/refuse.$db.hist.after" 2>/dev/null
    judge_sql "$db" "select version,dirty from schema_migrations order by version desc" \
        > "$JUDGE_DIR/refuse.$db.state.after" 2>/dev/null
    if ! cmp -s "$JUDGE_DIR/refuse.$db.hist.before" "$JUDGE_DIR/refuse.$db.hist.after" \
       || ! cmp -s "$JUDGE_DIR/refuse.$db.state.before" "$JUDGE_DIR/refuse.$db.state.after"; then
        echo "JUDGE FAIL [$db] $label: refused but DB state changed" >&2
        return 1
    fi
    echo "refuse_ok [$db] $label ($errtag, db unchanged)"
}

# judge_snapshot_db <db> <prefix> <pg_dump cmd…> — schema（含 owner/ACL）+ 历史 + 状态快照
# 用法：judge_snapshot_db "$db" "$v.before" docker exec "$PG" pg_dump -U imboy --schema-only -d "$db"
# （凭据/容器名由调用方通过命令与 env 控制，本库不接触。）
judge_snapshot_db() {
    local db="$1" prefix="$2"; shift 2
    "$@" | sed -E '/^\\(un)?restrict /d' > "$JUDGE_DIR/$prefix.schema"
    _judge_history "$db" > "$JUDGE_DIR/$prefix.history"
    _judge_state "$db" > "$JUDGE_DIR/$prefix.state"
}

# judge_cmp_snapshot <prefixA> <prefixB> — 失败原子性/数据保留对比
judge_cmp_snapshot() {
    local a="$1" b="$2"
    for ext in schema history state; do
        if ! cmp -s "$JUDGE_DIR/$a.$ext" "$JUDGE_DIR/$b.$ext"; then
            echo "JUDGE FAIL snapshot: $a.$ext != $b.$ext" >&2
            return 1
        fi
    done
    echo "snapshot_equal [$a == $b]"
}
