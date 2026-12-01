-- postgres_exporter 专用只读账号（P0-04 最小权限）/ Dedicated read-only account
-- for prometheuscommunity/postgres-exporter (least privilege contract).
--
-- 合同（与 docker-compose.yml prod_imboy_postgres_exporter 注释、deploy/preflight.sh
-- P0-04 fail-fast 检查一致）：
--   * 账号只属于监控采集：权限 = pg_monitor 预定义角色（PG 10+，只读统计视图）。
--   * 无 SUPERUSER / CREATEDB / CREATEROLE / REPLICATION；无任何业务表写权限
--     （新角色默认无表权限，本脚本亦不授予）。
--   * 不得复用 POSTGRES_USER / POSTGRES_PASSWORD（preflight 会拒绝相同值）。
--
-- 幂等性：角色已存在时不重建；密码/属性/授权每次对齐本文件（均为幂等语句）。
-- 动态角色名经 psql 变量 + \gexec 生成（标识符位置不能直接用 :'var' 字面量）。
--
-- 用法（在生产 .env 所在目录、以应用管理账号连接业务库执行）：
--   set -a; . ./.env; set +a
--   docker compose exec -T prod_imboy_pg18 psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" \
--     -v exporter_user="$PG_EXPORTER_USER" \
--     -v exporter_password="$PG_EXPORTER_PASSWORD" \
--     -f - < deploy/prometheus/postgres-exporter-account.sql
-- 密码经 psql 变量传入（不出现在命令行参数列表/进程列表中）；本文件不含任何 secret。
-- 角色名默认示例 imboy_exporter，与 deploy/.env.example 注释一致。

-- 1) 角色不存在则创建（幂等）。
SELECT 'CREATE ROLE ' || quote_ident(:'exporter_user') || ' LOGIN'
WHERE NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = :'exporter_user') \gexec

-- 2) 密码与属性对齐（幂等；收紧到最小权限属性）。
SELECT 'ALTER ROLE ' || quote_ident(:'exporter_user')
       || ' WITH LOGIN PASSWORD ' || quote_literal(:'exporter_password')
       || ' NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION' \gexec

-- 3) 采集所需的最小授权：pg_monitor 只读角色（统计视图/函数的 SELECT/EXECUTE）。
SELECT 'GRANT pg_monitor TO ' || quote_ident(:'exporter_user') \gexec

-- 4) 仅授予当前连接库（业务库）的 CONNECT；不授予任何 Schema 内 CREATE。
SELECT 'GRANT CONNECT ON DATABASE ' || quote_ident(current_database())
       || ' TO ' || quote_ident(:'exporter_user') \gexec
SELECT 'REVOKE CREATE ON SCHEMA public FROM ' || quote_ident(:'exporter_user') \gexec
