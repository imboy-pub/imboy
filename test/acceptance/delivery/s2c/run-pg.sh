#!/usr/bin/env bash
set -eu
cd "${BACKEND_DIR:?supply backend checkout}"
erlc +debug_info -I include -o "${S223_EBIN:?supply beam dir}" \
   src/msg_s2c_delete_projection.erl src/msg_journal_projector.erl src/repo/msg_journal_c2c_projector_callback.erl "$JOURNAL_DIR/src/imboy_journal_s2c_delete.erl" src/ds/{msg_s2c_ds,group_member_ds}.erl src/lib/{elib_retry_config,elib_cnv,elib_tsid,elib_tsid_inventory,elib_type,elib_dt,elib_pg,elib_pg_sql,elib_pg_deadline,epgsql_codec_rfc3339_bin}.erl \
   src/repo/{group_member_repo,micro_community_access_repo,organization_resource_access_repo,group_history_access_repo,personal_message_order_repo,msg_journal_c2g_cutover_repo,msg_archive_repo,msg_archive_c2g_repo,msg_c2g_recipient_sql,msg_c2c_repo,msg_c2g_repo,msg_c2g_timeline_repo,msg_s2c_delete_repo,msg_store_repo}.erl test/ds/msg_s2c_delete_pg_checks.erl
d=$(mktemp -d)
"$PG_BIN/initdb" -D "$d/data" -A trust -U test --no-locale -E UTF8 >"$d/init.log"
"$PG_BIN/pg_ctl" -D "$d/data" -o "-p 18143 -k '' -h 127.0.0.1" -l "$d/pg.log" -w start
trap '"$PG_BIN/pg_ctl" -D "$d/data" -m fast -w stop; rm -rf "$d"' EXIT
"$PG_BIN/postgres" --version
erl +S 2 -noshell -pa "$S223_EBIN" -eval 'try ok=msg_s2c_delete_pg_checks:run(18143),halt(0) catch C:R:S->io:format("~p:~p~n~p~n",[C,R,S]),halt(1) end.'
