#!/usr/bin/env python3
"""Validate the canonical product manifest and emit three deterministic contracts."""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import subprocess
import sys
from pathlib import Path

SCHEMA_VERSION = 1
BASE_REF = "imboy-feature-inventory-v1"
BASE_FEATURES = ("core",)
FIELDS = {"schema_version", "product_id", "profile", "base_ref", "selected_features", "disabled_base_features"}

# Resolve the repository root from this nested script path; do not assume a
# fixed parent depth as tooling is grouped under scripts/checks/<domain>/.
ROOT = next(
    (parent for parent in Path(__file__).resolve().parents
     if (parent / "Makefile").is_file()
     and (parent / "src").is_dir()
     and (parent / "scripts").is_dir()),
    None,
)
if ROOT is None:
    raise RuntimeError(f"cannot locate repository root from {__file__}")

# BUILD-00R 后端物理裁剪映射：未被选中的 feature，其专属模块经 erlang.mk 原生
# ERLC_EXCLUDE 不参与编译，并自动退出 .app modules 与 release 包。
# 运行时门（imboy_feature:compiled / compiled_routes / plugin_compiled）与
# 编译期宏 -ifdef(IMBOY_FEATURE_*) 是双保险，不是替代。
# 映射只需逐步覆盖有物理裁剪意义的模块；其余 feature 由 BUILD-01 补齐。
FEATURE_BACKEND_MODULES = {
    "enterprise_business": (
        # EB-10：src/features/enterprise_business/** 的 72 个模块（含 facade）。
        # （RUN01 BE13 访客转人工补登 eb_pg_contact_human；B1-W18 CI 同步，2026-12-05）
        # 未选中 enterprise_business 时按 ERLC_EXCLUDE 不参与编译，并自动退出
        # .app modules 与 release 包；路由段的编译期剔除另见 src/imboy_router.erl
        # 的 -ifdef(IMBOY_FEATURE_ENTERPRISE_BUSINESS) helper。清单与目录的
        # 逐项一致性由 test/scripts/test_generate_product_features.py 的
        # test_enterprise_backend_modules_cover_feature_directory 机械核对。
        "eb_asset_app",
        "eb_asset_content",
        "eb_asset_direct",
        "eb_asset_download_ticket",
        "eb_asset_object_garage",
        "eb_asset_object_stub",
        "eb_asset_port",
        "eb_asset_scope",
        "eb_asset_store",
        "eb_asset_upload_ref",
        "eb_asset_visitor_access",
        "eb_audit_port",
        "eb_auth_app",
        "eb_auth_permission",
        "eb_auth_port",
        "eb_auth_principal",
        "eb_clock_port",
        "eb_consent",
        "eb_consent_app",
        "eb_contact_app",
        "eb_conversation",
        "eb_conversation_app",
        "eb_crypto_port",
        "eb_edge_asset_port",
        "eb_enterprise_actions",
        "eb_enterprise_facade_call",
        "eb_enterprise_http",
        "eb_id_port",
        "eb_identity",
        "eb_identity_app",
        "eb_env_keyring",
        "eb_keyring_file",
        "eb_infra_ports",
        "eb_managed_crypto",
        "eb_member_fact_pg",
        "eb_member_fact_port",
        "eb_message",
        "eb_message_app",
        "eb_offboarding",
        "eb_offboarding_app",
        "eb_offboarding_flow",
        "eb_preflight_facts_pg",
        "eb_pg_asset_meta",
        "eb_pg_audit",
        "eb_pg_auth_facts",
        "eb_pg_canonical_tx",
        "eb_pg_consent_evidence",
        "eb_pg_contact_ext",
        "eb_pg_contact_human",
        "eb_pg_exec",
        "eb_pg_identity_ext",
        "eb_pg_message_ext",
        "eb_pg_offboarding_ext",
        "eb_pg_asset_delete_queue",
        "eb_pg_purge",
        "eb_pg_purge_port",
        "eb_pg_store",
        "eb_pg_store_sql",
        "eb_pg_tx",
        "eb_platform_auth_facts",
        "eb_platform_handler",
        "eb_ports",
        "eb_purge_port",
        "eb_retention",
        "eb_retention_app",
        "eb_retention_purge_worker",
        "eb_store_port",
        "eb_system_clock",
        "eb_tenant_handler",
        "eb_tsid",
        "eb_tx_port",
        "enterprise_business_facade",
    ),
    "customer_service": (
        # CS-02/CSB-03：src/features/customer_service/** 的全部模块（含 facade
        # 与 interfaces 七模块——cs_widget_handler 为 CSB-03 widget 接入面）。
        # 未选中 customer_service 时按 ERLC_EXCLUDE 不参与
        # 编译，并自动退出 .app modules 与 release 包；路由段的编译期剔除另见
        # src/imboy_router.erl 的 -ifdef(IMBOY_FEATURE_CUSTOMER_SERVICE) helper、
        # auth_middleware_api_v1 的 is_cs_credential_path/1 ifdef 保护。依赖边
        # customer_service -> enterprise_business 由 imboy_policy_catalog 声明
        # （customer_service 无 enterprise 生成即失败）。
        "cs_access_app",
        # BE13：访客升级 Human 安全关联（ADR-06/PREP-08）——编排（application）
        # 与 SQL 面（infrastructure）双模块。
        "cs_human_link_app",
        "cs_pg_human_link",
        "cs_actions",
        # v4 AI 管理面/运行时（P0-9 冻结名单 8 模块 + P0-7 purge worker；
        # 2026-10-15 技术债拆分：cs_ai_app 编排按域分出 consume/budget/gate/
        # delivery 四个 *_app，cs_pg_ai 为 impl/1 注入面聚合体不拆）。
        "cs_ai_admin_app",
        "cs_ai_app",
        "cs_ai_budget_app",
        "cs_ai_consume_app",
        "cs_ai_delivery_app",
        "cs_ai_gate_app",
        "cs_ai_port",
        "cs_ai_prompt",
        "cs_ai_purge_worker",
        "cs_ai_decision",
        "cs_ai_intent",
        "cs_ai_retrieval",
        "cs_app_support",
        "cs_auth",
        "cs_dispatch",
        "cs_facade_call",
        "cs_http",
        # PG30 尺寸棘轮拆分（错误分类 / 平台路由表 / Journal 写入委派 / 已读游标）。
        "cs_http_error",
        "cs_id_port",
        "cs_infra_ports",
        "cs_message_preview",
        "cs_org_lifecycle_facts",
        "cs_org_lifecycle_gate",
        "cs_org_lifecycle_port",
        "cs_pg_visitor_read",
        "cs_visitor_read",
        "cs_visitor_read_app",
        "cs_pg_widget",
        "cs_widget",
        "cs_widget_app",
        "cs_widget_session_app",
        "cs_widget_support",
        "cs_pg_ai",
        "cs_pg_common",
        "cs_pg_inbox",
        "cs_pg_seat",
        "cs_pg_seat_governance",
        "cs_pg_seat_console",
        "cs_pg_session",
        "cs_pg_session_read",
        "cs_pg_store",
        "cs_pg_token",
        "cs_platform_handler",
        "cs_platform_actions",
        "cs_presence",
        # V3-27 子能力：坐席快捷回复（app 编排 + cs_pg_quick_reply Port）
        "cs_quick_reply_app",
        "cs_pg_quick_reply",
        "cs_ports",
        "cs_preflight_facts_pg",
        "cs_seat_app",
        "cs_seat_governance_app",
        "cs_seat_console",
        "cs_seat_console_app",
        "cs_seat_console_handler",
        "cs_seat_event_app",
        "cs_seat_message_body",
        "cs_session",
        "cs_session_app",
        "cs_session_journal_app",
        "cs_store_port",
        "cs_tenant_handler",
        "cs_tsid",
        "cs_widget_handler",
        "cs_widget_frame_handler",
        "cs_widget_env",
        "cs_identity_assertion",
        "customer_service_facade",
    ),
    # moment_post_repo remains available to account erasure and WAL replay.
    "moment": (
        "adm_moment_handler",
        "moment_comment_repo",
        "moment_ds",
        "moment_handler",
        "moment_like_repo",
        "moment_logic",
        "moment_logic_notify",
        "moment_post_acl_repo",
        "moment_report_repo",
        "moment_timeline_repo",
    ),
    # GZAPP-02/G6：Workspace 项目协作面（project feature）的 API handler
    # 家族。未选中 project 时按 ERLC_EXCLUDE 不参与编译；路由由
    # imboy_feature:route_feature/3 + compiled_routes/2 运行时过滤
    # （双保险）。注意：logic/ds/repo 层（project_logic/project_ds/...）
    # **不在此清单**——admin workspace 概览/资源计数（adm_workspace_handler、
    # workspace_ds:admin_resource_list）仍引用它们，物理裁剪须待那些引用
    # 面解耦后再扩清单。
    "project": (
        "project_channel_handler",
        "project_handler",
        "project_member_handler",
        "project_milestone_handler",
        "project_task_handler",
    ),
}


class ManifestError(ValueError):
    pass


def _unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ManifestError(f"duplicate field: {key}")
        result[key] = value
    return result


def read_manifest(path: Path) -> dict:
    try:
        return json.loads(path.read_text(), object_pairs_hook=_unique_object)
    except (OSError, json.JSONDecodeError) as exc:
        raise ManifestError(str(exc)) from exc


def runtime_catalog(repo: Path) -> dict:
    ebin = repo / "ebin"
    if not (ebin / "imboy_feature.beam").exists():
        return source_catalog(repo)
    paths = [ebin, *(path / "ebin" for path in (repo / "deps").glob("*") if (path / "ebin").is_dir())]
    args = ["erl", "-noshell"]
    for path in paths:
        args.extend(("-pa", str(path)))
    expression = (
        "F=imboy_feature:feature_names(),"
        "D=maps:from_list([{X,imboy_policy_catalog:dependencies(X)} || X <- F]),"
        "io:format(\"CATALOG_JSON=~s~n\",[jsone:encode(#{features=>F,dependencies=>D},[native_utf8])]),halt()."
    )
    completed = subprocess.run(args + ["-eval", expression], text=True, capture_output=True, check=False)
    marker = "CATALOG_JSON="
    line = next((line for line in completed.stdout.splitlines() if line.startswith(marker)), None)
    if completed.returncode or line is None:
        raise ManifestError(f"cannot load backend feature catalog: {completed.stderr.strip() or completed.stdout.strip()}")
    return json.loads(line[len(marker) :])


def source_catalog(repo: Path) -> dict:
    feature_source = (repo / "src/lib/imboy_feature.erl").read_text()
    registry_source = (repo / "src/lib/imboy_plugin_registry.erl").read_text()
    dependency_source = (repo / "src/lib/imboy_policy_catalog.erl").read_text()
    plugin_features = re.findall(r"feature_keys\s*=>\s*\[([^]]*)\]", registry_source)
    # EB-10：feature_names/0 的 Builtin（平台内建、非插件）键在 imboy_feature.erl
    # 里以字面量 `Builtin = [...]` 声明。**必须解析它**：全新 checkout（含
    # disposable worktree）里没有 ebin/imboy_feature.beam，source_catalog 是
    # 唯一真源；遗漏会让内建特性（bot_webhook/appeal/enterprise_business/
    # customer_service）被 validate 判成 unknown feature —— 三档矩阵正是在
    # 这种无 beam 的新树上生成 manifest。
    builtin_match = re.search(r"Builtin\s*=\s*\[([^\]]*)\]", feature_source)
    if builtin_match is None:
        raise ManifestError("cannot bootstrap builtin feature keys from imboy_feature.erl")
    features = {"core", "e2ee"}
    features.update(re.findall(r"\b[a-z][a-z0-9_]*\b", builtin_match.group(1)))
    # RTC 等非插件域同样来自 feature_names/0。全新 checkout 无 beam 时
    # 不能漏掉 Phase2Domains，否则合法的 rtc manifest 会被判成 unknown。
    phase2_match = re.search(r"Phase2Domains\s*=\s*\[([^\]]*)\]", feature_source)
    if phase2_match is None:
        raise ManifestError("cannot bootstrap phase2 feature keys from imboy_feature.erl")
    features.update(re.findall(r"\b[a-z][a-z0-9_]*\b", phase2_match.group(1)))
    for values in plugin_features:
        features.update(re.findall(r"\b[a-z][a-z0-9_]*\b", values))
    order_match = re.search(r"Ordered\s*=\s*\[(.*?)\],\s*Extra", feature_source, re.S)
    if not order_match or not plugin_features:
        raise ManifestError("cannot bootstrap feature catalog from Erlang sources")
    ordered = [name for name in re.findall(r"\b[a-z][a-z0-9_]*\b", order_match.group(1)) if name in features]
    feature_list = ["core", "e2ee", *dict.fromkeys(ordered), *sorted(features - set(ordered) - {"core", "e2ee"})]
    dependencies = {name: [] for name in feature_list}
    for name, values in re.findall(r"dependencies\((\w+)\)\s*->\s*\[([^]]*)\]", dependency_source):
        if name != "_":
            dependencies[name] = re.findall(r"\b[a-z][a-z0-9_]*\b", values)
    return {"features": feature_list, "dependencies": dependencies}


def validate(manifest: dict, catalog: dict) -> dict:
    unknown_fields = sorted(set(manifest) - FIELDS)
    if unknown_fields:
        raise ManifestError(f"unknown manifest fields: {', '.join(unknown_fields)}")
    if manifest.get("schema_version") != SCHEMA_VERSION:
        raise ManifestError(f"schema_version must be {SCHEMA_VERSION}")
    if manifest.get("product_id") != "imboy" or not isinstance(manifest.get("profile"), str):
        raise ManifestError("product_id must be imboy and profile must be a string")
    if manifest.get("base_ref") != BASE_REF:
        raise ManifestError(f"base_ref must be {BASE_REF}")
    if manifest.get("disabled_base_features", []):
        raise ManifestError("Base features cannot be disabled")
    selected = manifest.get("selected_features")
    if not isinstance(selected, list) or any(not isinstance(item, str) for item in selected):
        raise ManifestError("selected_features must be a string array")
    if len(selected) != len(set(selected)):
        raise ManifestError("duplicate selected feature")
    known = set(catalog["features"])
    unknown = sorted(set(selected) - known)
    if unknown:
        raise ManifestError(f"unknown feature: {', '.join(unknown)}")
    if set(selected) & set(BASE_FEATURES):
        raise ManifestError("Base features must not appear in selected_features")
    dependencies = catalog["dependencies"]
    _validate_catalog_graph(known, dependencies)
    compiled = set(BASE_FEATURES) | set(selected)
    for feature in selected:
        missing = set(dependencies.get(feature, [])) - compiled
        if missing:
            raise ManifestError(f"missing dependency for {feature}: {', '.join(sorted(missing))}")
    canonical = {
        "base_ref": BASE_REF,
        "product_id": "imboy",
        "profile": manifest["profile"],
        "schema_version": SCHEMA_VERSION,
        "selected_features": sorted(selected),
    }
    digest = hashlib.sha256(json.dumps(canonical, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
    return {**canonical, "manifest_hash": f"sha256:{digest}", "compiled_features": sorted(compiled)}


def _validate_catalog_graph(known: set[str], dependencies: dict) -> None:
    for feature, deps in dependencies.items():
        missing = set(deps) - known
        if feature not in known or missing:
            raise ManifestError(f"catalog has unknown dependency: {feature} -> {sorted(missing)}")
    visiting, visited = set(), set()
    def visit(feature):
        if feature in visiting:
            raise ManifestError(f"cyclic dependency at {feature}")
        if feature in visited:
            return
        visiting.add(feature)
        for dependency in dependencies.get(feature, []):
            visit(dependency)
        visiting.remove(feature)
        visited.add(feature)
    for feature in known:
        visit(feature)


def _uses_standalone_cupertino(app_dir: Path) -> bool:
    """Read pub's generated lockfile fields, never the emitted route source."""
    lockfile = app_dir / "pubspec.lock"
    if not lockfile.is_file():
        return False
    in_packages = in_cupertino = False
    for line in lockfile.read_text(encoding="utf-8").splitlines():
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        if not line.startswith(" "):
            in_packages = re.fullmatch(r"packages:(?:[ \t]+#.*)?[ \t]*", line) is not None
            in_cupertino = False
        elif in_packages and re.match(r"^  \S", line):
            in_cupertino = re.fullmatch(r"  cupertino_ui:(?:[ \t]+#.*)?[ \t]*", line) is not None
        elif in_packages and in_cupertino:
            dependency = re.fullmatch(r"    dependency:[ \t]*(.*)", line)
            if dependency is not None:
                return re.fullmatch(
                    r'''(?:"direct main"|'direct main'|direct main)(?:[ \t]+#.*)?[ \t]*''',
                    dependency.group(1),
                ) is not None
    return False


def render(
    contract: dict, *, app_dir: Path | None = None, admin_dir: Path | None = None
) -> dict[Path, str]:
    root = ROOT
    app_dir = (app_dir or root.parent / "imboyapp").resolve()
    admin_dir = (admin_dir or root.parent / "imboyadmin").resolve()
    features = contract["compiled_features"]
    excluded_modules = sorted(
        module
        for feature, modules in FEATURE_BACKEND_MODULES.items()
        if feature not in features
        for module in modules
    )
    header = "Generated by imboy/scripts/generate_product_features.py; do not edit."
    backend = (
        "%% " + header + "\n"
        + "-define(IMBOY_PRODUCT_FEATURE_SCHEMA_VERSION, " + str(SCHEMA_VERSION) + ").\n"
        + "".join(
            "-define(IMBOY_FEATURE_" + feature.upper() + ", true).\n"
            for feature in features
        )
        + "-define(IMBOY_PRODUCT_FEATURE_MANIFEST_HASH, " + _erl_term(contract["manifest_hash"]) + ").\n"
        + "-define(IMBOY_COMPILED_FEATURES, " + _erl_atom_list(features) + ").\n"
        + "-define(IMBOY_PRODUCT_FEATURE_CONTRACT, " + _erl_term(contract) + ").\n"
    )
    erlc_mk = (
        "# " + header + "\n"
        + "# Unselected-feature backend modules consumed by erlang.mk ERLC_EXCLUDE\n"
        + "# (see imboy/Makefile). Empty value = no physical trim for this preset.\n"
        + "IMBOY_FEATURE_ERLC_EXCLUDE :="
        + (" " + " ".join(excluded_modules) if excluded_modules else "")
        + "\n"
    )
    dart_items = ",\n  ".join(json.dumps(item) for item in features)
    # manifest hash 行按 dart format 的 80 列规则换行（与 TS 发射器同一处理），
    # 否则 lefthook dart-fmt 门会改写生成物、与 generate_product_features --check 冲突
    dart = f"// {header}\nconst productFeatureSchemaVersion = {SCHEMA_VERSION};\nconst productFeatureManifestHash =\n    {json.dumps(contract['manifest_hash'])};\nconst compiledProductFeatures = <String>[\n  {dart_items},\n];\n"
    cupertino_uri = (
        "package:cupertino_ui/cupertino_ui.dart"
        if _uses_standalone_cupertino(app_dir)
        else "package:flutter/cupertino.dart"
    )
    route_imports = [
        f"import '{cupertino_uri}';",
        "import 'package:flutter_riverpod/flutter_riverpod.dart';",
        "import 'package:go_router/go_router.dart';",
    ]
    if "moment" in features:
        route_imports.extend([
            "import 'package:imboy/config/routes.dart';",
            "import 'package:imboy/modules/moment_social/public.dart';",
        ])
    if "location" in features:
        route_imports.extend([
            "import 'package:imboy/component/location/widget.dart';",
            "import 'package:imboy/page/contact/people_nearby/people_nearby_page.dart';",
        ])
    if "channel" in features:
        route_imports.extend([
            "import 'package:imboy/page/channel/channel_detail_page.dart';",
            "import 'package:imboy/page/channel/channel_list_page.dart';",
            "import 'package:imboy/page/conversation/subscribed_channel_strip_provider.dart';",
            "import 'package:imboy/page/conversation/widget/subscribed_channel_strip.dart';",
            "import 'routes/channel_routes.dart';",
        ])
        for feature, route_file in (
            ("channel_discover", "channel_discover_routes.dart"),
            ("channel_invitation", "channel_invitation_routes.dart"),
            ("channel_order", "channel_order_routes.dart"),
        ):
            if feature in features:
                route_imports.append(f"import 'routes/{route_file}';")
    for feature, route_file in (
        ("group_vote", "group_vote_routes.dart"),
        ("group_schedule", "group_schedule_routes.dart"),
        ("group_task", "group_task_routes.dart"),
    ):
        if feature in features:
            route_imports.append(f"import 'routes/{route_file}';")
    moment_routes = "" if "moment" not in features else """  GoRoute(
    path: AppRoutes.momentFeed,
    name: 'moment_feed',
    pageBuilder: (context, state) =>
        CupertinoPage(key: state.pageKey, child: const MomentFeedPage()),
  ),
  GoRoute(
    path: AppRoutes.momentCreate,
    name: 'moment_create',
    pageBuilder: (context, state) =>
        CupertinoPage(key: state.pageKey, child: const MomentCreatePage()),
  ),
  GoRoute(
    path: '/moment_notify',
    name: 'moment_notify',
    pageBuilder: (context, state) =>
        CupertinoPage(key: state.pageKey, child: const MomentNotifyPage()),
  ),
  GoRoute(
    path: '${AppRoutes.momentRoot}/:momentId',
    name: 'moment_detail',
    pageBuilder: (context, state) => CupertinoPage(
      key: state.pageKey,
      child: MomentDetailPage(momentId: state.pathParameters['momentId'] ?? ''),
    ),
  ),
"""
    location_routes = "" if "location" not in features else """  GoRoute(
    path: '/contact/people_nearby',
    name: 'people_nearby',
    pageBuilder: (context, state) =>
        CupertinoPage(key: state.pageKey, child: const PeopleNearbyPage()),
  ),
  GoRoute(
    path: '/map_location_picker',
    name: 'map_location_picker',
    pageBuilder: (context, state) {
      final extra = state.extra as Map<String, dynamic>? ?? {};
      return CupertinoPage(
        key: state.pageKey,
        child: MapLocationPicker(
          arguments: {
            'lat': extra['lat'] as double? ?? 39.909187,
            'lng': extra['lng'] as double? ?? 116.397451,
            'citycode': extra['citycode']?.toString() ?? '',
            'isMapImage': extra['isMapImage'] as bool? ?? false,
          },
        ),
      );
    },
  ),
"""
    route_feature_list = (
        f"<String>[{', '.join(json.dumps(item) for item in features)}]"
        if len(features) <= 2 else f"<String>[\n  {dart_items},\n]"
    )
    group_routes = "".join(
        f"  ...{function_name}(),\n"
        for feature, function_name in (
            ("group_vote", "groupVoteRoutes"),
            ("group_schedule", "groupScheduleRoutes"),
            ("group_task", "groupTaskRoutes"),
        )
        if feature in features
    )
    channel_feature_routes = "".join(
        f"      ...{function_name}(),\n"
        for feature, function_name in (
            ("channel_discover", "channelDiscoverRoutes"),
            ("channel_invitation", "channelInvitationRoutes"),
            ("channel_order", "channelOrderRoutes"),
        )
        if feature in features
    )
    channel_routes = ""
    if "channel" in features:
        channel_routes = (
            "  ...channelRoutes(featureRoutes: <RouteBase>[]),\n"
            if not channel_feature_routes else
            "  ...channelRoutes(\n    featureRoutes: <RouteBase>[\n"
            + channel_feature_routes
            + "    ],\n  ),\n"
        )
    feature_routes = moment_routes + location_routes + group_routes + channel_routes
    route_list = "<RouteBase>[]" if not feature_routes else f"<RouteBase>[\n{feature_routes}]"
    channel_widgets = """Widget? compiledChannelListPage() => const ChannelListPage();
Widget? compiledChannelDetailPage(String channelId) =>
    ChannelDetailPage(channelId: channelId, autoLoadStats: false);
Widget? compiledSubscribedChannelStrip() => const SubscribedChannelStrip();
int compiledChannelUnreadCount(WidgetRef ref) =>
    ref
        .watch(subscribedChannelStripProvider)
        .value
        ?.fold<int>(
          0,
          (sum, item) => item.isMuted ? sum : sum + item.unreadCount,
        ) ??
    0;
""" if "channel" in features else """Widget? compiledChannelListPage() => null;
Widget? compiledChannelDetailPage(String channelId) => null;
Widget? compiledSubscribedChannelStrip() => null;
int compiledChannelUnreadCount(WidgetRef ref) => 0;
"""
    channel_widgets = channel_widgets.rstrip()
    dart_routes = f"""// {header}
{chr(10).join(normalize_dart_imports(route_imports))}

const productFeatureRouteManifestHash =
    {json.dumps(contract['manifest_hash'])};
const productFeatureRouteSchemaVersion = {SCHEMA_VERSION};
const productFeatureRouteFeatures = {route_feature_list};

List<RouteBase> compiledProductFeatureRoutes() => {route_list};

{channel_widgets}
"""
    channel_order_import = (
        "import 'package:imboy/page/channel/paid/channel_paywall_view.dart';\n"
        if "channel_order" in features else ""
    )
    channel_order_builder = (
        """Widget? compiledChannelPaywall({
  required ChannelModel channel,
  required VoidCallback onPurchased,
}) => ChannelPaywallView(channel: channel, onPurchased: onPurchased);"""
        if "channel_order" in features else
        """Widget? compiledChannelPaywall({
  required ChannelModel channel,
  required VoidCallback onPurchased,
}) => null;"""
    )
    dart_channel_order = f"""// {header}
import 'package:flutter/widgets.dart';
{channel_order_import}import 'package:imboy/store/model/channel_model.dart';

const channelOrderWidgetManifestHash =
    {json.dumps(contract['manifest_hash'])};
const channelOrderWidgetSchemaVersion = {SCHEMA_VERSION};
const channelOrderWidgetFeatures = {route_feature_list};

{channel_order_builder}
"""
    ts_items = ",\n  ".join(json.dumps(item) for item in features)
    ts = f"// {header}\nexport const productFeatureSchemaVersion = {SCHEMA_VERSION} as const;\nexport const productFeatureManifestHash =\n  {json.dumps(contract['manifest_hash'])} as const;\nexport const compiledProductFeatures = [\n  {ts_items},\n] as const;\n"
    admin_lazy_pages = []
    admin_routes = []

    def add_admin_page(name, module):
        admin_lazy_pages.append(
            f"const {name} = lazy(() => import('{module}').then((m) => ({{ default: m.{name} }})))"
        )

    if "moment" in features:
        for name in ("MomentListPage", "MomentDetailPage", "MomentReportPage"):
            add_admin_page(name, "@/modules/moments")
        admin_routes.append("""    <Route path="/moments" element={(
      <PermissionRoute permission={['moments:read', 'messages:read']} roles={['1', '2']}>
        <FeatureRoute feature="moment"><MomentListPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/moments/reports" element={(
      <PermissionRoute permission={['reports:read', 'moments:report:read', 'messages:read']} roles={['1', '2']}>
        <Navigate to="/reports?target_type=moment" replace />
      </PermissionRoute>
    )} />
    <Route path="/moments/:id" element={(
      <PermissionRoute permission={['moments:read', 'messages:read']} roles={['1', '2']}>
        <FeatureRoute feature="moment"><MomentDetailPage /></FeatureRoute>
      </PermissionRoute>
    )} />""")

    if "channel" in features:
        for name in (
            "ChannelListPage", "ChannelDetailPage", "ChannelMessagePage",
            "ChannelSubscriberPage", "ChannelAdminPage",
        ):
            add_admin_page(name, f"@/pages/channels/{name}")
        admin_routes.append("""    <Route path="/channels" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel"><ChannelListPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/channels/:id" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel"><ChannelDetailPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/channels/:id/messages" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel"><ChannelMessagePage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/channels/:id/subscribers" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel"><ChannelSubscriberPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/channels/:id/admins" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel"><ChannelAdminPage /></FeatureRoute>
      </PermissionRoute>
    )} />""")

    if "channel_invitation" in features:
        add_admin_page("ChannelInvitationPage", "@/pages/channels/ChannelInvitationPage")
        admin_routes.append("""    <Route path="/channels/:id/invitations" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel_invitation"><ChannelInvitationPage /></FeatureRoute>
      </PermissionRoute>
    )} />""")

    if "channel_order" in features:
        add_admin_page("ChannelOrderPage", "@/pages/channels/ChannelOrderPage")
        add_admin_page("PaidChannelOpsPage", "@/pages/channels/PaidChannelOpsPage")
        admin_routes.append("""    <Route path="/channels/paid" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel_order"><PaidChannelOpsPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/channels/:id/orders" element={(
      <PermissionRoute permission="channels:read" roles={['1', '2']}>
        <FeatureRoute feature="channel_order"><ChannelOrderPage /></FeatureRoute>
      </PermissionRoute>
    )} />""")

    for feature, pages, route_text in (
        ("group_vote", ("GroupVoteManagePage",), """    <Route path="/groups/:id/votes" element={(
      <PermissionRoute permission="groups:vote:read" roles={['1', '2']}>
        <FeatureRoute feature="group_vote"><GroupVoteManagePage /></FeatureRoute>
      </PermissionRoute>
    )} />"""),
        ("group_schedule", ("GroupScheduleManagePage",), """    <Route path="/groups/:id/schedules" element={(
      <PermissionRoute permission="groups:schedule:read" roles={['1', '2']}>
        <FeatureRoute feature="group_schedule"><GroupScheduleManagePage /></FeatureRoute>
      </PermissionRoute>
    )} />"""),
        ("group_task", ("GroupTaskListPage", "GroupTaskManagePage"), """    <Route path="/groups/tasks" element={(
      <PermissionRoute permission="groups:task:read" roles={['1', '2']}>
        <FeatureRoute feature="group_task"><GroupTaskListPage /></FeatureRoute>
      </PermissionRoute>
    )} />
    <Route path="/groups/:id/tasks" element={(
      <PermissionRoute permission="groups:task:read" roles={['1', '2']}>
        <FeatureRoute feature="group_task"><GroupTaskManagePage /></FeatureRoute>
      </PermissionRoute>
    )} />"""),
    ):
        if feature in features:
            for page in pages:
                add_admin_page(page, f"@/pages/groups/{page}")
            admin_routes.append(route_text)

    if "e2ee" in features:
        add_admin_page("ComplianceKeyPage", "@/pages/settings/ComplianceKeyPage")
        admin_routes.append("""    <Route path="/settings/compliance-keys" element={(
      <PermissionRoute permission="settings:view" roles={['1']}>
        <FeatureRoute feature="e2ee"><ComplianceKeyPage /></FeatureRoute>
      </PermissionRoute>
    )} />""")

    admin_imports = "import type { ReactNode } from 'react'"
    if admin_lazy_pages:
        router_imports = "Navigate, Route" if "moment" in features else "Route"
        admin_imports = (
            "import { lazy, type ReactNode } from 'react'\n"
            f"import {{ {router_imports} }} from 'react-router-dom'\n"
            "import { FeatureRoute } from '@/components/auth/FeatureRoute'\n"
            "import { PermissionRoute } from '@/components/auth/PermissionRoute'"
        )
    admin_page_declarations = "\n".join(admin_lazy_pages)
    admin_route_tree = (
        "<>\n" + "\n".join(admin_routes) + "\n  </>"
        if admin_routes else "null"
    )
    admin_moment_panel = (
        "<MomentReportPage showPageHeader={false} />"
        if "moment" in features else "null"
    )
    admin_composition = f"""// {header}
{admin_imports}

{admin_page_declarations}

// Composition provenance; runtime feature metadata lives in productFeatures.ts.
// manifest_hash: {json.dumps(contract['manifest_hash'])}
// schema_version: {SCHEMA_VERSION}
// compiled_features: {json.dumps(features)}

export function compiledAdminFeatureRoutes() {{
  return {admin_route_tree}
}}

export function compiledMomentReportPanel(): ReactNode {{
  return {admin_moment_panel}
}}

type CompiledChannelSearchResult = {{
  id: string
  name?: string | null
  subscriber_count?: number
}}

export async function compiledSearchChannels(
  keyword: string,
): Promise<{{ items: CompiledChannelSearchResult[] }}> {{
  {"const { searchChannelsPayload } = await import('@/modules/channels/api/public')" if "channel" in features else "void keyword"}
  return {"searchChannelsPayload({ keyword, limit: 5 })" if "channel" in features else "{ items: [] }"}
}}
"""
    android_properties = (
        f"# {header}\n"
        f"schema_version={SCHEMA_VERSION}\n"
        f"manifest_hash={contract['manifest_hash']}\n"
        f"compiled_features={json.dumps(features, separators=(',', ':'))}\n"
        f"location={'true' if 'location' in features else 'false'}\n"
    )
    android_permissions = ""
    android_application_nodes = ""
    if "location" not in features:
        android_permissions = """    <uses-permission android:name="android.permission.ACCESS_COARSE_LOCATION" tools:node="remove" />
    <uses-permission android:name="android.permission.ACCESS_FINE_LOCATION" tools:node="remove" />
    <uses-permission android:name="android.permission.ACCESS_MEDIA_LOCATION" tools:node="remove" />
"""
        android_application_nodes += """        <service android:name="com.amap.api.location.APSService" tools:node="remove" />
        <service android:name="com.amap.api.maps.MapService" tools:node="remove" />
        <meta-data android:name="com.amap.api.v2.apikey" tools:node="remove" />
"""
    if "e2ee" in features:
        android_application_nodes += """        <activity android:name=".MainActivity">
            <intent-filter>
                <action android:name="android.intent.action.VIEW" />
                <category android:name="android.intent.category.DEFAULT" />
                <data android:scheme="content" android:mimeType="application/octet-stream" android:pathPattern=".*\\.enc" />
                <data android:scheme="file" android:mimeType="application/octet-stream" android:pathPattern=".*\\.enc" />
            </intent-filter>
            <intent-filter>
                <action android:name="android.intent.action.SEND" />
                <category android:name="android.intent.category.DEFAULT" />
                <data android:mimeType="application/octet-stream" />
            </intent-filter>
        </activity>
"""
    android_application = (
        f"    <application>\n{android_application_nodes}    </application>\n"
        if android_application_nodes else ""
    )
    # debug 变体：允许连接本地 http 隔离后端（吸收 01841e25 手改需求）。
    # 仅 debug 开 usesCleartextTraffic；profile/release 保持禁明文流量。
    # 与特性节点解耦：无 application 节点时输出自闭合标签（manifest merge
    # 到主清单仍生效），否则 phase1_delivery 等关闭 e2ee 的 profile 下
    # debug 构建会失去 cleartext。
    android_application_debug = (
        f'    <application\n        android:usesCleartextTraffic="true">\n{android_application_nodes}    </application>\n'
        if android_application_nodes
        else '    <application android:usesCleartextTraffic="true" />\n'
    )

    def _overlay(application_text: str) -> str:
        return """<!-- Generated by imboy/scripts/generate_product_features.py; do not edit.
schema_version={schema_version}
manifest_hash={manifest_hash}
compiled_features={compiled_features}
-->
<manifest xmlns:android="http://schemas.android.com/apk/res/android"
    xmlns:tools="http://schemas.android.com/tools">
{permissions}{application}</manifest>
""".format(
            schema_version=SCHEMA_VERSION,
            manifest_hash=contract["manifest_hash"],
            compiled_features=json.dumps(features, separators=(",", ":")),
            permissions=android_permissions,
            application=application_text,
        )

    android_overlay = _overlay(android_application)
    android_overlay_debug = _overlay(android_application_debug)
    return {
        root / "include/generated/imboy_product_features.hrl": backend,
        root / "include/generated/imboy_product_features_erlc.mk": erlc_mk,
        app_dir / "lib/app_core/feature_flags/generated_product_features.dart": dart,
        app_dir / "lib/config/router/generated_product_feature_routes.dart": dart_routes,
        app_dir / "lib/app_core/feature_flags/generated_channel_order_widget.dart": dart_channel_order,
        admin_dir / "src/generated/productFeatures.ts": ts,
        admin_dir / "src/generated/generatedFeatureComposition.tsx": admin_composition,
        app_dir / "android/app/product-features.properties": android_properties,
        app_dir / "android/app/src/debug/AndroidManifest.xml": android_overlay_debug,
        app_dir / "android/app/src/profile/AndroidManifest.xml": android_overlay,
        app_dir / "android/app/src/release/AndroidManifest.xml": android_overlay,
    }


def _erl_term(value):
    if isinstance(value, dict):
        return "#{" + ", ".join(f"{_erl_term(k)} => {_erl_term(v)}" for k, v in sorted(value.items())) + "}"
    if isinstance(value, list):
        return "[" + ", ".join(_erl_term(item) for item in value) + "]"
    if isinstance(value, int):
        return str(value)
    return "<<" + json.dumps(value) + ">>"


def _erl_atom_list(values):
    return "[" + ", ".join(values) + "]"


def normalize_dart_imports(imports: list[str]) -> list[str]:
    """在首个相对 import（'routes/...'）前插入空行，使输出与 dart format 一致，
    避免 pre-commit 钩子改写生成物导致 --check 永远 stale。"""
    out: list[str] = []
    inserted = False
    for item in imports:
        if not inserted and item.startswith("import 'routes/"):
            out.append("")
            inserted = True
        out.append(item)
    return out


def write_or_check(outputs: dict[Path, str], check: bool) -> None:
    stale = [str(path) for path, content in outputs.items() if not path.exists() or path.read_text() != content]
    if check and stale:
        raise ManifestError("stale generated output: " + ", ".join(stale))
    for path, content in outputs.items():
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content)


def require_profile(manifest: dict, required: str | None) -> None:
    if required is not None and manifest.get("profile") != required:
        raise ManifestError(
            f"profile must be {required}, got {manifest.get('profile')}"
        )


def main(argv=None) -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--manifest", type=Path, default=ROOT / "config/product-feature-manifest.json")
    parser.add_argument("--check", action="store_true")
    parser.add_argument("--require-profile")
    parser.add_argument("--app-dir", type=Path)
    parser.add_argument("--admin-dir", type=Path)
    args = parser.parse_args(argv)
    try:
        manifest = read_manifest(args.manifest)
        require_profile(manifest, args.require_profile)
        contract = validate(manifest, runtime_catalog(ROOT))
        write_or_check(
            render(contract, app_dir=args.app_dir, admin_dir=args.admin_dir), args.check
        )
    except ManifestError as exc:
        print(f"product feature manifest: {exc}", file=sys.stderr)
        return 1
    print(f"product feature manifest OK {contract['manifest_hash']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
