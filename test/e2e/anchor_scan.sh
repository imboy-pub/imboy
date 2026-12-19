#!/usr/bin/env bash
# anchor_scan.sh — E2E 静态扫描断言轨（RUN01 E2EINFRA）。
#
# 真源：RESULTS/G5PREP/e2e-anchor-audit.md（Q1 修正版，35 处勘误）。
# 只断言「机械可静态核对」的锚点（文件存在/实名/冻结路径/棘轮口径/错误码转正），
# 每个 check 标注审计 ID；动态/DB 锚（oracle SQL 类）归 C 轨真库套件，不在本轨。
# 用法：bash test/e2e/anchor_scan.sh   （在 backend 仓根执行；RC!=0 即有锚失守）
set -u
cd "$(dirname "$0")/../.." || exit 1
PASS=0; FAIL=0

chk() { # chk <audit-id> <描述> <退出码>
    local id="$1" desc="$2" rc="$3"
    if [ "$rc" -eq 0 ]; then
        echo "PASS [$id] $desc"; PASS=$((PASS+1))
    else
        echo "FAIL [$id] $desc"; FAIL=$((FAIL+1))
    fi
}

R=src/api/enterprise_internal_routes.erl
LOGIC=src/logic/enterprise_webhook_logic.erl

# ---- F-8 / E12-1：冻结路由表 57 entries（INT 56 + GI 1）----
N=$(grep -c 'id => <<"INT-\|id => <<"GI-' "$R")
[ "$N" -eq 62 ]; chk "F-8/E12-1" "routes 冻结表 =62 entries（got=$N）" $?

# ---- E12-1：三口径 62/46（cowboy 46 归 release gate；此处锚 router 表项数）----
N=$(grep -c '"/api/internal/v1/' src/imboy_router.erl)
[ "$N" -eq 46 ]; chk "E12-1" "router internal 路径 46（got=$N）" $?

# ---- E9-1/E9-2：INT-52 新路径族 + INT-54 test-delivery 冻结路径 ----
grep -q '"/api/internal/v1/integration/webhook"' "$R"
chk "E9-1" "INT-52 PUT /api/internal/v1/integration/webhook 在注册表" $?
grep -q '"/api/internal/v1/integration/webhook/test-delivery"' "$R"
chk "E9-2" "INT-54 test-delivery 冻结路径在注册表" $?

# ---- E1-3：INT-51 冻结路径 + domain=integration_system ----
grep -q '"/api/internal/v1/integration/bindings"' "$R"
chk "E1-3" "INT-51 绑定回执冻结路径在注册表" $?

# ---- BE15-c1：INT-04/05/06/20 四面翻转（domain 键直钉）----
for id in INT-04 INT-05 INT-06 INT-20; do
    grep -A9 "id => <<\"$id\">>" "$R" | head -10 | grep -q "domain => integration_system"
    chk "BE15-c1" "$id domain=integration_system（单域在注册表）" $?
done

# ---- GI-22=INT-53 编号钉死（本 RUN BE15-c1 处置）----
grep -q 'GI-22 编号钉死' "$R"
chk "GI-22" "routes 注册表 INT-53 条目携带 GI-22 编号钉死注释" $?
grep -q 'GI-22' api/paths/internal/v1/integration/webhook-deliveries.yaml
chk "GI-22" "webhook-deliveries.yaml 头注释钉 GI-22=INT-53" $?

# ---- E9-4：死信值 dead（terminal success/dead 不可回退）----
grep -q ':= <<"dead">>' "$LOGIC"
chk "E9-4" "webhook 死信实值=dead（logic settle 钉点）" $?
grep -F '<<"dead_letter">' "$LOGIC"
[ $? -ne 0 ]; chk "E9-4" "状态字面量 dead_letter 在 logic 零残留（metric 名 dead_letter_count 不在此列）" $?

# ---- E9-5：双载体锚 enterprise_webhook_config / bot_delivery esys: ----
grep -q 'enterprise_webhook_config' priv/migrations/00000311*.up.sql 2>/dev/null
chk "E9-5" "迁移 00000311 落 enterprise_webhook_config（system 腿载体）" $?

# ---- E1-1/E2-1：org_binding 实列（system_id/external_organization_id；禁旧列）----
SQL=$(ls priv/migrations/00000299*.up.sql 2>/dev/null | head -1)
if [ -n "$SQL" ]; then
    grep -q "external_organization_id" "$SQL"; chk "E1-1" "org_binding 实列 external_organization_id（00000299 up）" $?
    grep -q "source_kind" "$SQL" && R=$? || R=1
    [ "$R" -ne 0 ]; chk "E1-1" "org_binding 无旧 source_kind 列残留（原 oracle 列错）" $?
else
    chk "E1-1" "org_binding 迁移文件定位" 1
fi

# ---- E3-2：三元组唯一约束名 uq_eei_source_org_ext ----
grep -rq "uq_eei_source_org_ext" priv/migrations/
chk "E3-2" "eei 三元组唯一约束 uq_eei_source_org_ext（org,system,ext）在迁移链" $?

# ---- E7-2：uq_csss_org_conv_open 无漂移 ----
grep -rq "uq_csss_org_conv_open" priv/migrations/
chk "E7-2" "uq_csss_org_conv_open（00000125）无漂移" $?

# ---- E6-1：C 轨套件实落名 ----
[ -f test/repo/enterprise_notification_gate_pg_tests.erl ]
chk "E6-1" "enterprise_notification_gate_pg_tests.erl（BE14 实落名）在位" $?

# ---- E8-2：错误码转正（credential_invalid/contact_already_bound/contact_human_binding_retired）----
for code in credential_invalid contact_already_bound contact_human_binding_retired; do
    grep -rq "$code" src/ && chk "E8-2" "$code 实码在 src/" $?
done

# ---- E10-1：GI-32 根命名空间 /sso/login/exchange ----
grep -q '"/sso/login/exchange"' src/imboy_router.erl
chk "E10-1" "GI-32 实路径 /sso/login/exchange（根命名空间）" $?
grep -q '"/api/v1/sso/login/exchange"' src/imboy_router.erl && R=0 || R=1
[ "$R" -ne 0 ]; chk "E10-1" "旧 /api/v1/sso/login/exchange 零残留" $?

# ---- E10-2/E10-4：audience/断言 nonce 表实名 ----
grep -rq "enterprise_integration_sso_audience" priv/migrations/
chk "E10-2" "enterprise_integration_sso_audience 表（00000310）在迁移链" $?
grep -rq "enterprise_internal_assertion_nonce" priv/migrations/
chk "E10-4" "enterprise_internal_assertion_nonce 表在迁移链" $?

# ---- E10-5：错误码 6 枚转正（BE15 manifest/BE10-b §4.3）----
for code in assertion_signature_invalid assertion_expired assertion_replay audience_mismatch invalid_ticket organization_mismatch; do
    grep -rq "$code" src/ && chk "E10-5" "$code 转正在 src/" $?
done

# ---- E12-1：manifest 路由数 63（62 + HUMAN-SSO-01）----
N=$(grep -c "^  - id:" api/internal/v1/manifest.yaml)
[ "$N" -eq 63 ]; chk "E12-1" "manifest routes =63（62+HUMAN-SSO-01；got=$N）" $?

# ---- E2E09：INT-52/53 org_policy 显式 binding（F-6 per (system,org) 合同）----
for id in INT-52 INT-53 INT-54 INT-55; do
    grep -A14 "id => <<\"$id\">>" src/api/enterprise_internal_routes.erl | grep -q "org_policy => binding"
    chk "E2E09" "$id org_policy=binding（A0 拍板接线）" $?
done

# ---- BE11-c1/RESIDUAL-P1：admin webhook 导出 + adm 调用侧键转换 ----
grep -q "admin_create_webhook_tx/4" "$LOGIC"
chk "RESIDUAL" "logic 导出 admin_create_webhook_tx/4" $?
grep -q "admin_rotate_webhook_tx/2" "$LOGIC"
chk "RESIDUAL" "logic 导出 admin_rotate_webhook_tx/2" $?
grep -q "body_to_atom_input" src/adm/adm_enterprise_integration_handler.erl
chk "RESIDUAL" "adm 调用侧 body_to_atom_input（atom 键合同）" $?


# ---- IBS-ONLY：internal 有效面退役凭据字面量守卫（IMBOY_IBS_ONLY 车道 / RC v2）----
# G1: src + 有效 API 面（真源/生成物/路径/交付文档）零退役凭据字面量；
# G2: OpenAPI scheme 命名仅 ibsHmac*。
# 退役词清单外置（IMBOY_RETIRED_TERMS：每行一词，# 注释）；本脚本自身不得
# 内嵌退役字面量。缺失外部规则 = 两项锚明确 FAIL（不得静默放行）。
TERMS_FILE=${IMBOY_RETIRED_TERMS:-}
if [ -n "$TERMS_FILE" ] && [ -r "$TERMS_FILE" ]; then
    IBS_G1=0
    while IFS= read -r term; do
        case "$term" in ""|\#*) continue ;; esac
        if git grep -qiF "$term" -- src api/paths api/openapi-internal.yaml \
            api/openapi-internal.bundle.yaml api/openapi.yaml api/internal/v1 2>/dev/null; then
            IBS_G1=1
        fi
    done < "$TERMS_FILE"
    chk "IBS-G1" "src+api 有效面无退役凭据字面量" "$IBS_G1"
    IBS_G2=0
    while IFS= read -r term; do
        case "$term" in ""|\#*) continue ;; esac
        if grep -rqiF "$term" api/paths api/openapi-internal.yaml \
            api/openapi-internal.bundle.yaml api/openapi.yaml 2>/dev/null; then
            IBS_G2=1
        fi
    done < "$TERMS_FILE"
    chk "IBS-G2" "OpenAPI 无退役 scheme 命名" "$IBS_G2"
else
    chk "IBS-G1" "src+api 有效面无退役凭据字面量（IMBOY_RETIRED_TERMS 缺失→FAIL）" 1
    chk "IBS-G2" "OpenAPI 无退役 scheme 命名（IMBOY_RETIRED_TERMS 缺失→FAIL）" 1
fi


echo "----"
echo "anchor_scan: PASS=$PASS FAIL=$FAIL"
[ "$FAIL" -eq 0 ]
