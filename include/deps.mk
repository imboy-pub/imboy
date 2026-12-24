# Gitee entries below are historical China mirrors and optional development
# dependencies. Every dependency in Makefile's release graph uses its verified
# upstream public source so an external Docker builder never depends on mirror
# login redirects. Mirror and upstream tags were checked to resolve to the same
# commit before this switch.

# Release builders run outside the China mirror network.  Use the upstream
# public repository here so a clean Docker build never follows Gitee's login
# redirect; the tag below is verified to match the mirror.
# https://github.com/hexpm/hex_core.git
# dep_hex_core = hex 0.11.0
dep_hex_core = git https://github.com/hexpm/hex_core.git v0.22.0

# Erlang.mk bootstraps its own Rebar3, independent of the native CI binary.
# Keep this pin aligned with scripts/ci/native-eunit-pins.json. Rebar3 3.28.1
# uses the system trust store and includes the Hex Core 0.22.0 security fixes.
REBAR3_COMMIT ?= bb0f19329970e3d37cdd3b7e799a45a7c36973be
export REBAR3_COMMIT

# https://erlang.mk/guide/deps.html
# https://github.com/ninenines/ranch/tags
# Ranch is a socket acceptor pool for TCP protocols.
dep_ranch = git https://github.com/ninenines/ranch.git 2.5.0
dep_cowlib = git https://github.com/ninenines/cowlib.git 2.23.0
dep_cowboy = git https://github.com/ninenines/cowboy.git 2.22.0
dep_gun = git https://github.com/ninenines/gun.git 2.9.0

# gen_smtp Email服务端、客户端
# https://github.com/gen-smtp/gen_smtp.git
dep_gen_smtp = git https://github.com/gen-smtp/gen_smtp.git 1.3.0

# jsone An Erlang library for encoding, decoding JSON data.
# 4months  https://github.com/sile/jsone
dep_jsone = git https://github.com/sile/jsone.git 1.9.0

# depcache is an in-memory caching server for Erlang with dependency checks, cache expiration and local in process memoization of lookups.
# https://github.com/zotonic/depcache.git
dep_depcache = git https://github.com/zotonic/depcache.git 2.1.1

# JSON 统一走 jsone（2026-09 收敛，原 jsx 直用已全部迁移；兼容契约见
# test/lib/json_codec_equivalence_tests.erl——decode 默认 binary-key map、
# encode 用 [native_utf8] 与旧 jsx 字节级一致）。

# https://github.com/rabbitmq/ra
# A Multi-Raft implementation for Erlang and Elixir that
# Ra 是 IMBoy Journal 的生产共识引擎；与 imboy-journal 统一到 v3.3.0。
# Ra is the production consensus engine for IMBoy Journal; keep both repositories on v3.3.0.
# Official upstream tag: https://github.com/rabbitmq/ra/tree/v3.3.0
# Do not mix multiple Ra versions in one BEAM release.
dep_ra = git https://github.com/rabbitmq/ra.git v3.3.0

# Pin the WAL-only revision with group/RTC leases, guarded S2C deletes and the
# PG30 machine versions: v59 ordinary lease ceiling 2040 s (v58 keeps 1800 s);
# v60 idempotency capacity reclamation (retention policy off by default).
# Machine versions only move forward: a v58/v59 release cannot open a store
# that has taken effect at v60. Use an immutable commit in releases.
dep_imboy_journal = git https://github.com/imboy-pub/imboy-journal.git 7f51ba85677f809f28855d403572d5b15fd63815

# Khepri 是一个用于 Erlang 和 Elixir 的树状复制磁盘数据库库。
dep_khepri = git https://gitee.com/imboy-tripartite-deps/khepri.git main

# jose JWT/JWS/JWE library (potatosalad/erlang-jose)
# 纯 jose 方案：业务 JWT 签发/验签统一走 src/lib/imboy_jwt.erl（仅 HS256），
# 原 jwerl 兼容 shim（src/jwerl.erl）已于 2026-09-28 移除。
# OTP29 实证：IS_DEP=1 时 erlang.mk 剥离 -Werror，22 处 catch 弃用警告不阻断构建
# 上游 tag 1.11.12 指向 c8b669c86d73300d2af377c7c0f08b4df06fedbe。
dep_jose = git https://github.com/potatosalad/erlang-jose.git 1.11.13

# goldrush 提供了快速的事件流处理
# 6years
dep_goldrush = git https://github.com/DeadZen/goldrush.git 0.2.0

# https://github.com/hnc-agency/shq.git
# 进程间共享队列
dep_shq = git https://gitee.com/imboy-tripartite-deps/shq.git main

# https://github.com/hnc-agency/hnc-csv
# hnc-csv - CSV Decoder/Encoder
dep_hnc_csv = git https://github.com/hnc-agency/hnc-csv main

# syn 全局进程注册表和进程组管理器，能够自动管理动态集群（添加/删除节点）并从网络分裂中恢复。
# Syn 是 Erlang/OTP global的 registry 和 pg模块的替代品。Syn 实现了 强最终一致性。
# https://github.com/ostinelli/syn
dep_syn = git https://github.com/ostinelli/syn.git 3.7.0

# erlware_commons 为与 Erlang 一起分发的 stdlib 应用程序的扩展，被 qdate 依赖
# https://github.com/erlware/erlware_commons.git
dep_erlware_commons = git https://github.com/erlware/erlware_commons.git v1.9.1
# qdate_localtime 这是 erlang_localtime 的一个分支 ，专门针对与 qdate的兼容性进行了修改。两者大多兼容，但多年来出现了一些分歧。
# 被 qdate 依赖
# https://github.com/choptastic/qdate_localtime.git
dep_qdate_localtime = git https://gitee.com/imboy-tripartite-deps/qdate_localtime 1.2.2
# qdate - Erlang Date and Timezone Library
# https://github.com/choptastic/qdate
#dep_qdate = git https://gitee.com/imboy-tripartite-deps/qdate master
dep_qdate = hex 0.7.3

# Erlang/OTP 应用程序限制资源访问速率
# 4years https://github.com/lambdaclass/throttle.git
dep_throttle = git https://github.com/lambdaclass/throttle.git 0.3.0


# ecron 用于 Erlang 的轻量级/高效的类似 cron 的作业调度库。
# https://github.com/zhongwencool/ecron
dep_ecron = git https://github.com/zhongwencool/ecron.git v1.1.1
# Erlang 的纯函数式和泛型编程
# 6months
dep_datum = git https://gitee.com/imboy-tripartite-deps/datum.git 4.6.1
# Erlang 的断路器
# 4years https://github.com/jlouis/fuse.git
dep_fuse = git https://gitee.com/imboy-tripartite-deps/fuse.git 2.5.0
# Erlang 的简单持久队列
# 3years https://github.com/fogfish/esq.git
# dep_esq = git https://gitee.com/imboy-tripartite-deps/esq.git master
dep_esq = hex 2.0.7

# bbmustache 一个无逻辑的模板。 deps by relx
# https://github.com/soranoba/bbmustache
#dep_bbmustache = git https://gitee.com/imboy-tripartite-deps/bbmustache.git 1.10.0
dep_bbmustache = hex 1.12.2

# Relx 是一个组装 Erlang/OTP 版本的库。给定发布规范和要在其中搜索 OTP 应用程序的目录列表，它将生成发布输出。
# https://github.com/erlware/relx
# dep_relx = git https://gitee.com/imboy-tripartite-deps/relx.git v4.10.0
dep_relx = hex 4.10.0

# lager 日志库
# https://github.com/erlang-lager/lager
dep_lager = git https://github.com/erlang-lager/lager.git 3.9.2

# hut 小型的日志处理库
# 2years
dep_hut = git https://gitee.com/imboy-tripartite-deps/hut.git 1.4.0
# Observer CLI 是一个可以被放入任何 Beam 节点的库，用于帮助 DevOps 人员诊断生产节点中的问题
# 8months
dep_observer_cli = git https://github.com/zhongwencool/observer_cli.git v2.0.0
# Recon 希望成为一套可用于生产环境的工具，用于诊断 Erlang 问题或安全地检查生产环境。
# 4months
dep_recon = git https://github.com/ferd/recon.git 2.5.6
# fs Native Listener (Mac Windows Linux) 被 sync 依赖
# 8months
dep_fs = git https://github.com/synrc/fs.git 6.1
# Sync 是一个开发者工具。它会即时重新编译和重新加载您的 Erlang 代码。
# https://github.com/rustyio/sync.git
dep_sync = git https://github.com/rustyio/sync.git v0.4.1
# telemetry 用于指标和仪器的动态调度库。
# 3months
dep_telemetry = git https://github.com/beam-telemetry/telemetry.git v1.4.3
# 8months
dep_system_monitor = git https://gitee.com/imboy-tripartite-deps/system_monitor.git 2.2.6
# erlang tracing debugger
# 4months
# https://github.com/massemanet/redbug.git
dep_redbug = git https://github.com/massemanet/redbug.git 2.0.10
# PropEr：一个受 QuickCheck 启发的 Erlang 基于属性的测试工具
# 6months https://github.com/proper-testing/proper.git
dep_proper = git https://github.com/proper-testing/proper.git 5640d0715d4b346676267504d8e84398e2a29f75
dep_meck = git https://github.com/eproxus/meck.git v1.2.1
# 第一个完整实现的 Aho-Corasick 算法的 erlang 版本。
# 6years
dep_aho_corasick = git https://gitee.com/imboy-tripartite-deps/aho-corasick.git master

# erlang fault tolerant service to generate unique identities
# 6months https://github.com/fogfish/uid.git
dep_uid = git https://github.com/fogfish/uid.git master
# Django templates for Erlang
# 8years
dep_erlydtl = git https://github.com/erlydtl/erlydtl.git 0.15.0

# Erlang Postgres 客户端和连接池
# https://github.com/erleans/pgo.git
# https://gitee.com/imboy-tripartite-deps/pgo
dep_pgo = git https://gitee.com/imboy-tripartite-deps/pgo main
# dep_pgo = git https://github.com/chiroptical/pgo.git main
dep_pg_types = ln ../../pg_types
# dep_pgo = ln ../../pgo

# erlang_pay：纯 Erlang 第三方支付库
# https://gitee.com/imboy-pub/erlang_pay
dep_erlang_pay = git https://github.com/imboy-pub/erlang_pay.git v0.3.2

dep_pooler = git https://github.com/epgsql/pooler.git 1.7.0
dep_epgsql = git https://github.com/epgsql/epgsql.git 4.8.0
# https://github.com/epgsql/epgsql.git
#dep_epgsql = git https://gitee.com/imboy-tripartite-deps/epgsql.git devel
# dep_epgsql = ln ../../epgsql

# v0.3.3 = fix(core): down(N)/goto no longer wipes version history after a
# partial rollback (PrevVersion derived inside the rolled-back sublist).
# NOTE: v0.3.3 tag HAS been pushed to github.com/imboy-pub/erlang_migrate
# (verified via git ls-remote on 2026-08-28); external/Docker builds can resolve it.
dep_erlang_migrate = git https://github.com/imboy-pub/erlang_migrate.git v0.3.4
dep_idna = hex 6.1.1 idna
dep_hackney = git https://gitee.com/imboy-tripartite-deps/hackney.git 1.20.1
dep_guanco = git https://gitee.com/imboy-tripartite-deps/guanco.git main

# dep_simple_captcha = git https://github.com/ziyouchutuwenwu/simple_captcha.git master
# 1years 8commits
dep_simple_captcha = git https://github.com/ziyouchutuwenwu/simple_captcha.git master
dep_eimp = git https://github.com/processone/eimp.git master
# SEMVER library for Erlang
# /erlware_commons/src/ec_semver.erl

# dep_nksip = git https://gitee.com/imboy-tripartite-deps/nksip v0.6.1
# dep_nkpacket = git https://gitee.com/imboy-tripartite-deps/nkpacket.git master


dep_vix = git https://gitee.com/imboy-tripartite-deps/vix.git v0.23.1
dep_ersip = git https://gitee.com/imboy-tripartite-deps/ersip.git master
dep_ersip_proxy = git https://gitee.com/imboy-tripartite-deps/ersip_proxy.git master

# 用一句简单的话总结：RTSP发起/终结流媒体、RTP传输流媒体数据 、RTCP对RTP进行控制、同步。
# RTSP体系结位于RTP和RTCP之上（RTCP用于控制传输，RTP用于数据传输），使用TCP或UDP完成数据传输！
# RTSP全称实时流协议（Real Time Streaming Protocol），它是一个网络控制协议，设计用于娱乐、会议系统中控制流媒体服务器。RTSP用于在希望通讯的两端建立并控制媒体会话（session），客户端通过发出VCR-style命令如play、record和pause等来实时控制媒体流。可以参考RTSP 2326 中文版


# RTPS协议设计初衷为多播、无连接的最大努力交付，像是UDP/IP
# https://udds-portal-public.oss-cn-hangzhou.aliyuncs.com/pdf/RTPS规范-v2.2-中文版-pfu.pdf
dep_rtps = git https://gitee.com/imboy-tripartite-deps/rtps.git master
# dep_vice = git https://gitee.com/imboy-tripartite-deps/vice.git 0.1.0

#dep_membrane_rtc_engine = hex 0.17.0
#dep_membrane_rtc_engine_webrtc = hex 0.2.1


# sumo_db旨在简化 erlang 应用程序的数据库访问。
# 它提供了一个非常简单的持久层，能够与不同的数据库交互，同时为您的代码提供一致的 api。
# dep_sumo_db = git https://gitee.com/imboy-tripartite-deps/sumo_db.git main
# dep_erlfmt = git https://github.com/WhatsApp/erlfmt.git main

# gpb - Google Protocol Buffers compiler for Erlang
# https://github.com/tomas-abrahamsson/gpb
dep_gpb = git https://github.com/tomas-abrahamsson/gpb.git 5.0.1

# --- OpenTelemetry（OTLP/HTTP 上报 Uptrace，见 src/lib/imboy_telemetry.erl）---
# opentelemetry-erlang 是 rebar3 umbrella 仓库（apps/ 布局），无法走 git dep，
# 只能取 hex 包（hex 包带预生成的 OTLP pb 模块）。erlang.mk 不解析 rebar3
# 依赖树，exporter 的传递依赖（grpcbox 及其子依赖、tls_certificate_check）
# 必须在此全部显式声明，否则编译期 undefined function。
# 运行时走 OTLP/HTTP（httpc），grpcbox 仅编译期在位、不启动。
# https://github.com/open-telemetry/opentelemetry-erlang
dep_opentelemetry_api = hex 1.5.1
dep_opentelemetry = hex 1.7.0
dep_opentelemetry_exporter = hex 1.11.0
dep_grpcbox = hex 0.18.0
dep_tls_certificate_check = hex 1.35.0
# grpcbox 传递依赖
dep_chatterbox = hex 0.16.0 ts_chatterbox
dep_ctx = hex 0.6.0
dep_acceptor_pool = hex 1.0.1
dep_gproc = hex 1.3.0
# tls_certificate_check 传递依赖
dep_ssl_verify_fun = hex 1.1.9

dep_hird_runtime = git https://github.com/no-materials/hird.git 2bb12f35a8209915849b5e103b44349c5c2a5595
