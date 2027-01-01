# 不覆盖 vendored erlang.mk 的 eunit 目标、配方或 EUNIT/EUNIT_MODS 变量（EUNIT 保持 system）。
# 三个固定语义的公共入口：
#   make eunit [t=模块]      —— erlang.mk 原生单 VM（仅通过官方 EUNIT_OPTS / EUNIT_ERL_OPTS / EUNIT_TEST_SPEC 配置）
#   make eunit-local [t=..]  —— 本地隔离单 VM 包装器（私有 HTTP 端口 + 可选 PG 中继），内层直接调用原生 make eunit
#   make eunit-full          —— 并行全量 quality-full 的别名（fail-closed，门控未供给时明确失败、不静默降级）
# 兼容别名均为无配方的纯前置依赖，并行 make -j 下由 GNU make 去重。

# 本地包装器默认配置；CI 可覆盖为 EUNIT_CONFIG=config/sys。
EUNIT_CONFIG ?= config/sys.local
EUNIT_RELAY_CONF := config/sys.eunit-relay.$$$$
EUNIT_PROCESS_LIMIT ?= 32768
EUNIT_ERL ?= erl -noinput -boot no_dot_erlang +P $(EUNIT_PROCESS_LIMIT) +Q 1024

.PHONY: eunit-local eunit-local-legacy eunit-legacy
eunit-local:
	@rm -f .erlang.mk/$(PROJECT).test
	@rm -rf .erlang.mk/beam-cache/$(PROJECT)
	@rm -f ebin/imboy.app
	@alias_root=$$(mktemp -d "$${TMPDIR:-/tmp}/imboy-eunit.XXXXXXXX") || exit 1; \
	ln -s "$$(pwd -P)" "$$alias_root/imboy" || { rmdir "$$alias_root"; exit 1; }; \
	relay_pid=; \
	cleanup() { \
	  if [ -n "$$relay_pid" ]; then \
	    exec 3>&-; \
	    n=0; \
	    while kill -0 "$$relay_pid" 2>/dev/null; do \
	      if [ "$$n" -ge 100 ]; then \
	        echo "ERROR: relay supervisor did not exit; diagnostics retained at $$alias_root" >&2; return 1; \
	      fi; \
	      n=$$((n + 1)); sleep 0.1; \
	    done; \
	    wait "$$relay_pid" || { echo "ERROR: relay supervisor failed; diagnostics retained at $$alias_root" >&2; return 1; }; \
	  fi; \
	  rm -f $(EUNIT_RELAY_CONF).config "$$alias_root/relay.fifo" "$$alias_root/imboy"; rmdir "$$alias_root"; \
	}; \
	trap 'cleanup || exit 1' EXIT; \
	if command -v python3 >/dev/null 2>&1 && [ "$(EUNIT_USE_RELAY)" != "0" ] && [ -f "$(EUNIT_CONFIG).config" ] \
	     && grep -q "$(EUNIT_RELAY_TARGET)" "$(EUNIT_CONFIG).config"; then \
	  sed -e "s/$(EUNIT_RELAY_TARGET)/$(EUNIT_RELAY_PORT)/g" \
	      -e "s/{http_port, 9800}/{http_port, $(EUNIT_HTTP_PORT)}/" \
	      -e "s/{http_port_adm, 9706}/{http_port_adm, $(EUNIT_HTTP_ADM_PORT)}/" \
	      "$(EUNIT_CONFIG).config" \
	    > $(EUNIT_RELAY_CONF).config || exit 1; \
	  echo "== EUNIT PG RELAY: 127.0.0.1:$(EUNIT_RELAY_PORT) -> 127.0.0.1:$(EUNIT_RELAY_TARGET) (http $(EUNIT_HTTP_PORT)/adm $(EUNIT_HTTP_ADM_PORT)) =="; \
	  mkfifo "$$alias_root/relay.fifo" || exit 1; \
	  exec 3<>"$$alias_root/relay.fifo" || exit 1; \
	  python3 test/common/pg_relay_supervisor.py "$$alias_root/relay.fifo" $(EUNIT_RELAY_PORT) $(EUNIT_RELAY_TARGET) 3>&- & \
	  relay_pid=$$!; \
	  sleep 1 3>&-; \
	  IMBOY_TEST_CONFIG="$(abspath $(EUNIT_RELAY_CONF)).config" IMBOYENV=local $(MAKE) eunit $(if $(t),t=$(t)) ERL="$(EUNIT_ERL)" \
	    EUNIT_ERL_OPTS="-config $(abspath $(EUNIT_RELAY_CONF)) -pa $$alias_root/imboy/ebin -pa ebin -pa test" 3>&-; \
	  rc=$$?; \
	  exit $$rc; \
	else \
	  sed -e "s/{http_port, 9800}/{http_port, $(EUNIT_HTTP_PORT)}/" \
	      -e "s/{http_port_adm, 9706}/{http_port_adm, $(EUNIT_HTTP_ADM_PORT)}/" \
	      "$(EUNIT_CONFIG).config" \
	    > $(EUNIT_RELAY_CONF).config || exit 1; \
	  echo "== EUNIT PG DIRECT: $(EUNIT_RELAY_TARGET) (http $(EUNIT_HTTP_PORT)/adm $(EUNIT_HTTP_ADM_PORT), EUNIT_USE_RELAY=0) =="; \
	  IMBOY_TEST_CONFIG="$(abspath $(EUNIT_RELAY_CONF)).config" IMBOYENV=local $(MAKE) eunit $(if $(t),t=$(t)) ERL="$(EUNIT_ERL)" \
	    EUNIT_ERL_OPTS="-config $(abspath $(EUNIT_RELAY_CONF)) -pa $$alias_root/imboy/ebin -pa ebin -pa test"; \
	  rc=$$?; \
	  exit $$rc; \
	fi

# 中继和 HTTP 端口避开开发实例；调用方可覆盖。
EUNIT_RELAY_PORT ?= 15432
EUNIT_RELAY_TARGET ?= 4323
EUNIT_HTTP_PORT ?= 19980
EUNIT_HTTP_ADM_PORT ?= 19970

# RESIDUAL-P1 fail-closed（BE11-c1 receipt §4b）：显式指定 EUNIT_RELAY_TARGET
# 时，供给的 EUNIT_CONFIG 必须携带该字面量（env→config 供给链闭合）——缺失
# 即解析期硬失败，禁止静默回落直连分支（直连指向开发实例端口，曾静默触
# dev 4323）。缺省 4323（origin=file）不受影响。
ifneq ($(filter-out file default undefined,$(origin EUNIT_RELAY_TARGET)),)
  ifeq ($(shell grep -c -- "$(EUNIT_RELAY_TARGET)" "$(EUNIT_CONFIG).config" 2>/dev/null || echo 0),0)
    $(error EUNIT_RELAY_TARGET=$(EUNIT_RELAY_TARGET) explicitly set but $(EUNIT_CONFIG).config lacks the literal - refusing silent dev direct-connect (RESIDUAL-P1))
  endif
endif

# 历史兼容别名：指向 eunit-local 单一实现，不再有独立规则或递归标记。
eunit-legacy eunit-local-legacy: eunit-local

# 构建选项经环境直传；内容指纹与逐 BEAM 收据验证命中，失败则重建。
export IMBOY_QUALITY_PROJECT = $(PROJECT)
export IMBOY_QUALITY_ERLC_OPTS = $(ERLC_OPTS)
export IMBOY_QUALITY_TEST_ERLC_OPTS = $(TEST_ERLC_OPTS)
export IMBOY_QUALITY_FEATURES = $(ERLC_EXCLUDE)
IMBOY_QUALITY_BUILD_RECEIPT = $(ERLANG_MK_TMP)/$(PROJECT).quality-test-build.receipt
export IMBOY_QUALITY_BUILD_RECEIPT

.PHONY: quality-selftest quality-test-build quality-test-rebuild quality-full eunit-full eunit-all quality-group
quality-selftest:
	escript scripts/quality.escript selftest

quality-test-build:
	@if escript scripts/quality.escript build-check; then \
		: ; \
	else \
		echo "== quality-test-build: MISS -> A1c 硬复位 + 全量 TEST 重编 + seal =="; \
		$(MAKE) quality-test-rebuild || exit 1; \
		escript scripts/quality.escript build-seal || exit 1; \
	fi

quality-test-rebuild:
	@rm -f .erlang.mk/$(PROJECT).test ebin/imboy.app
	@rm -rf .erlang.mk/beam-cache/$(PROJECT)
	IMBOYENV=local $(MAKE) test-build

# 全量 worker 默认 4，可用 IMBOY_QUALITY_WORKERS 覆盖。
IMBOY_QUALITY_WORKERS ?= 4

# One foreground controller owns reservation, build, resources and final cleanup.
# No implicit fallback is allowed when a selector or manifest is invalid.
.PHONY: backend-acceptance backend-prepare-build
## 仅当调用方显式给出 IMBOY_BACKEND_ACCEPTANCE 时才导出：GNU make 对
## `export VAR`（VAR 未定义）会以空串注入全部子进程环境，而
## imboy_quality_pg_register 的选择器只接受 "1"/false——空串触发
## invalid_backend_selector 使 full_reserve exit 2（2026-11-19 实证）。
## 显式空值/非法值仍原样导出、仍被选择器拒绝（fail-closed 不变）。
ifneq ($(origin IMBOY_BACKEND_ACCEPTANCE),undefined)
export IMBOY_BACKEND_ACCEPTANCE
endif
backend-prepare-build:
	@test "$(IMBOYENV)" = local || { echo "backend preparation requires IMBOYENV=local" >&2; exit 2; }
	IMBOY_BACKEND_MAKE="$(MAKE)" escript scripts/quality.escript backend-prepare-build

backend-acceptance:
	@test "$(IMBOYENV)" = local || { echo "backend acceptance requires IMBOYENV=local" >&2; exit 2; }
	@test -z "$(t)$(EUNIT_MODS)" || { echo "backend acceptance requires the complete root universe" >&2; exit 2; }
	IMBOY_BACKEND_MAKE="$(MAKE)" IMBOY_QUALITY_WORKERS=$(IMBOY_QUALITY_WORKERS) EUNIT_CONFIG="$(EUNIT_CONFIG)" escript scripts/quality.escript backend-acceptance

# 并行质量全量（需供给质量门控控制上下文 IMBOY_QUALITY_CTRL / STATE.json）。
# 显式入口为 eunit-full / quality-full；eunit 与 eunit-local 不再隐式跳入本目标。
quality-full:
	@sh scripts/ci/quality_timed.sh full_reserve escript scripts/quality.escript full-reserve
	@sh scripts/ci/quality_timed.sh test_build $(MAKE) quality-test-build
	@sh scripts/ci/quality_timed.sh full_build_complete escript scripts/quality.escript full-build-complete
	@sh scripts/ci/quality_timed.sh eunit_full env IMBOY_QUALITY_WORKERS=$(IMBOY_QUALITY_WORKERS) escript scripts/quality.escript eunit --full

eunit-full eunit-all: quality-full

# P2 性能回归门禁：计时监听器 profile（IMBOY_EUNIT_PROFILE=<root-times.json>）按
# IMBOY_QUALITY_WORKERS 建 LPT 车道模型，对照入仓棘轮 test/quality/eunit_perf_budget.json
# （target_ms=600000）。它不是验收门：未计时的根只计数报告。
# 退出码：0 通过；1 超出棘轮；2 输入错误（含窗口/worker 数与棘轮封存的不一致）。
IMBOY_EUNIT_PROFILE ?=
.PHONY: perf-gate
perf-gate: quality-test-support
	@test -n "$(IMBOY_EUNIT_PROFILE)" || { echo "perf-gate requires IMBOY_EUNIT_PROFILE=<root-times.json>" >&2; exit 2; }
	@escript scripts/ci/eunit_perf_gate.escript --workers $(IMBOY_QUALITY_WORKERS) "$(IMBOY_EUNIT_PROFILE)"

# 分组结果仅供诊断，不产生 full PASS。
quality-group: quality-test-build
	escript scripts/quality.escript eunit --group=$(g)

# Gradualizer：变更快检和预算审计；分层阻塞门由 eqWAlizer 承担。
GRADUALIZER_DIR  := tools/gradualizer
GRADUALIZER      ?= $(GRADUALIZER_DIR)/bin/gradualizer
GRADUALIZER_REF  ?= 23533d7eb7541d8a146a507e837fdfff6499a202
GRADUALIZE_BUDGET ?= 0
# 排除生成代码、上游崩溃模块和 vendored barrel_mcp_*。
GRADUALIZE_EXCLUDE := src/imboy_pb.erl src/lib/elib_str.erl \
                      src/mcp/barrel_mcp_protocol.erl src/mcp/barrel_mcp_registry.erl \
                      src/mcp/barrel_mcp_session.erl src/mcp/barrel_mcp_tasks.erl \
                      src/mcp/barrel_mcp_schema.erl src/mcp/barrel_mcp_uri_template.erl
# Pinned upstream compatibility specs include OTP28 timer nominal time/0;
# the upstream Gradualizer self-check explicitly imports this directory.
# This is a type environment input, not a diagnostic filter or exclusion.
GRADUALIZER_OPTS ?= -pa ebin $(addprefix -pa ,$(wildcard deps/*/ebin)) \
                    -I $(CURDIR)/include --specs_override_dir $(GRADUALIZER_DIR)/priv/extra_specs \
                    --no_color --fmt_location brief
# OTP 29 的 match_alias_pats 尚未被上游适配。
GRADUALIZER_ERLC_OPTS = -I include -I src -pa ebin +debug_info +nowarn_match_alias_pats

.PHONY: gradualizer-setup
gradualizer-setup: ## 拉取并构建 Gradualizer escript（pin 版本）
	@test -x $(GRADUALIZER) || { \
		git clone https://github.com/josefs/Gradualizer.git $(GRADUALIZER_DIR) && \
		git -C $(GRADUALIZER_DIR) checkout $(GRADUALIZER_REF) && \
		git -C $(GRADUALIZER_DIR) rev-parse HEAD > $(GRADUALIZER_DIR)/PINNED && \
		$(MAKE) -C $(GRADUALIZER_DIR) escript ERLC_OPTS="$(GRADUALIZER_ERLC_OPTS)"; }
	@echo "✅ Gradualizer ready ($(GRADUALIZER_REF))"

.PHONY: gradualize
gradualize: ## 单文件检查: make gradualize FILE=src/lib/elib_cnv.erl
	@test -n "$(FILE)" || { echo "用法: make gradualize FILE=<path.erl>"; exit 1; }
	@$(GRADUALIZER) $(GRADUALIZER_OPTS) $(FILE)

.PHONY: gradualize-layer
gradualize-layer: ## 分层门禁（单发模式，用于转绿层）: make gradualize-layer LAYER=lib
	@test -n "$(LAYER)" || { echo "用法: make gradualize-layer LAYER=lib|repo|ds|logic|api"; exit 1; }
	$(GRADUALIZER) $(GRADUALIZER_OPTS) \
		$(filter-out $(GRADUALIZE_EXCLUDE),$(wildcard src/$(LAYER)/*.erl))

.PHONY: gradualize-audit
gradualize-audit: ## 全仓逐模块审计（预算制，基线期）: make gradualize-audit
	@mkdir -p .gradualizer/logs; rm -f .gradualizer/logs/*.log; fail=0; total=0; \
	for f in $(filter-out $(GRADUALIZE_EXCLUDE),$(shell find src -name '*.erl' -type f | LC_ALL=C sort)); do \
		case "$$f" in *_tests.erl) continue;; esac; \
		total=$$((total+1)); \
		log=.gradualizer/logs/$$(basename $$f .erl).log; \
		if ! $(GRADUALIZER) $(GRADUALIZER_OPTS) $$f > $$log 2>&1; then \
			fail=$$((fail+1)); echo "❌ $$f"; \
		fi; \
	done; \
	echo "== gradualize-audit: modules=$$total failing=$$fail budget=$(GRADUALIZE_BUDGET)"; \
	echo "gradualizer_failing $$fail" > .gradualizer/metrics.txt; \
	test $$fail -le $(GRADUALIZE_BUDGET)

.PHONY: gradualize-baseline
gradualize-baseline: ## 从最近一次 gradualize-audit 日志重建 pre-push ratchet 基线（入仓，只准减不准增）
	@test -d .gradualizer/logs || { echo "先跑 make gradualize-audit GRADUALIZE_BUDGET=9999"; exit 1; }
	@grep -lE '^src/.*\.erl:[0-9]' .gradualizer/logs/*.log 2>/dev/null \
		| xargs -n1 basename | sed 's/\.log$$//' | sort > .gradualizer-baseline.txt
	@echo "✅ .gradualizer-baseline.txt: $$(wc -l < .gradualizer-baseline.txt | tr -d ' ') 个存量失败模块"

ELP ?= elp
ELP_REPO_DIR := .elp/elp-repo
ELP_REPO_REF ?= c3708e6a7cc627c5323ef066a2bdfd8d1ba987e5
EQWALIZER_SUPPORT := $(ELP_REPO_DIR)/eqwalizer/eqwalizer_support
EQWALIZE_BUDGET ?= 0

.PHONY: elp-setup
elp-setup: ## 校验 elp + JVM，拉取 eqwalizer_support；校验 .elp.toml 与实际目录一致
	@command -v $(ELP) >/dev/null || { echo "❌ 未找到 elp: brew install erlang-language-platform"; exit 1; }
	@command -v java >/dev/null   || { echo "❌ eqWAlizer 需要 JVM 17+"; exit 1; }
	@if [ ! -d "$(EQWALIZER_SUPPORT)" ]; then \
		mkdir -p .elp && \
		git clone --filter=blob:none --sparse \
		  https://github.com/WhatsApp/erlang-language-platform.git $(ELP_REPO_DIR) && \
		git -C $(ELP_REPO_DIR) sparse-checkout set eqwalizer/eqwalizer_support && \
		git -C $(ELP_REPO_DIR) checkout $(ELP_REPO_REF) && \
		git -C $(ELP_REPO_DIR) rev-parse HEAD > .elp/PINNED; \
	fi
	@actual=$$(ls -d src/*/ | xargs -n1 basename | sort); \
	configured=$$(grep -o 'src/[a-z][a-z]*' .elp.toml | cut -d/ -f2 | sort -u); \
	[ "$$actual" = "$$configured" ] || \
		echo "⚠️ .elp.toml 的 src_dirs 与实际 src/ 子目录不一致，请同步"
	@echo "✅ ELP ready"

.PHONY: eqwalize
eqwalize: ## 单模块检查: make eqwalize MOD=msg_c2c_logic
	@test -n "$(MOD)" || { echo "用法: make eqwalize MOD=<module>"; exit 1; }
	@out=$$($(ELP) eqwalize $(MOD) 2>&1); rc=$$?; echo "$$out"; \
	if [ $$rc -ne 0 ]; then exit $$rc; fi; \
	echo "$$out" | grep -q "^error:" && exit 1 || true

.PHONY: eqwalize-layer
eqwalize-layer: ## 分层检查（预算制）: make eqwalize-layer LAYER=lib
	@test -n "$(LAYER)" || { echo "用法: make eqwalize-layer LAYER=lib|repo|ds|logic|api"; exit 1; }
	@mkdir -p .elp/logs; fail=0; total=0; \
	for f in src/$(LAYER)/*.erl; do \
		m=$$(basename $$f .erl); \
		case "$$m" in *_tests) continue;; esac; \
		total=$$((total+1)); \
		if $(ELP) eqwalize $$m > .elp/logs/$$m.log 2>&1; then \
			grep -q "^error:" .elp/logs/$$m.log && { fail=$$((fail+1)); echo "❌ $$m"; } || true; \
		else \
			fail=$$((fail+1)); echo "❌ $$m (crash, 详见 .elp/logs/$$m.log)"; \
		fi; \
	done; \
	echo "== eqwalize-layer: layer=$(LAYER) modules=$$total failing=$$fail budget=$(EQWALIZE_BUDGET)"; \
	test $$fail -le $(EQWALIZE_BUDGET)

.PHONY: eqwalize-all
eqwalize-all: ## 全量检查（CI 用；同时检查退出码和错误输出）
	@mkdir -p .elp
	@$(ELP) eqwalize-all > .elp/eqwalize-all.log 2>&1; rc=$$?; \
	cat .elp/eqwalize-all.log; \
	test $$rc -eq 0 && ! grep -q "^error:" .elp/eqwalize-all.log

# Dialyzer 棘轮：原始日志保留退出码，新增告警由基线脚本裁决。
.PHONY: dialyze-check
dialyze-check:
	@rc=0; $(MAKE) dialyze DIALYZER_OPTS="$(DIALYZER_OPTS)" > dialyze-last.log 2>&1 || rc=$$?; \
		printf 'DIALYZER_ANALYSIS_EXIT=%s\n' "$$rc"
	@bash scripts/checks/general/check_dialyzer_baseline.sh dialyze-last.log

dialyze-local: dialyze-check
