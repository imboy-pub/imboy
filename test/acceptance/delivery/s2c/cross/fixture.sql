CREATE ROLE v5_fn_owner;
CREATE ROLE v5_app_runtime;
CREATE TABLE msg_c2c(msg_id text PRIMARY KEY,from_id bigint,to_id bigint,conv_seq bigint);
CREATE TABLE msg_c2g(msg_id text PRIMARY KEY,from_id bigint,to_id bigint);
CREATE TABLE msg_c2g_timeline(to_uid bigint,to_gid bigint,msg_id text,conv_seq bigint);
CREATE TABLE msg_store_staging(id bigint PRIMARY KEY,type text,msg_id text,msg_type text,
  action text,e2ee jsonb,payload jsonb,from_id bigint,to_id bigint,created_at timestamptz,
  server_ts timestamptz,accepted_at timestamptz,retry_count int,processed_at timestamptz,
  conv_seq bigint,UNIQUE(type,msg_id), CONSTRAINT withhold CHECK (to_id <> 71));
CREATE TABLE msg_journal_projector_checkpoint(consumer_id text,partition_key text,
  last_partition_seq bigint,updated_at timestamptz,PRIMARY KEY(consumer_id,partition_key));
CREATE TABLE msg_journal_c2c_cutover(partition_key text,cutover_epoch bigint,conv_start_seq bigint,journal_start_seq bigint,state text);
CREATE TABLE msg_journal_c2g_cutover(group_id bigint,cutover_epoch bigint,pg_high_water_seq bigint);
INSERT INTO msg_c2c VALUES('orig-c',70,71,1);
INSERT INTO msg_c2g VALUES('orig-g',70,60),('orig-guarded',70,60);
INSERT INTO msg_c2g_timeline VALUES(70,60,'orig-g',1),(70,60,'orig-guarded',2);
INSERT INTO msg_journal_c2c_cutover VALUES('c2c:70:71',9,1,1,'active');
INSERT INTO msg_journal_c2g_cutover VALUES(60,9,0);
INSERT INTO msg_journal_projector_checkpoint VALUES('fixture-pg','c2c:70:71',1,now()),('fixture-pg','c2g:60',2,now());
