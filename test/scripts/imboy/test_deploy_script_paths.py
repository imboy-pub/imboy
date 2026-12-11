"""Regression guard for executable deployment-script paths."""

from pathlib import Path
import subprocess
import unittest


ROOT = Path(__file__).resolve().parents[3]


class DeploymentScriptPathTest(unittest.TestCase):
    def test_sales_release_validator_path_matches_repository_layout(self):
        deploy_script = ROOT / "scripts/lib/blue_green_deploy.sh"
        validator = ROOT / "scripts/release/validate_sales_release_config.escript"
        source = deploy_script.read_text(encoding="utf-8")

        self.assertTrue(validator.is_file(), f"missing validator: {validator}")
        # 路径经单引号内本地展开下发：远端文本零双引号、零活 $（内嵌双引号会把
        # ssh_exec 的串提前闭合，payload 被拆参截断——43587cfcc 前后的两次事故）。
        self.assertIn(
            "escript '$PROJECT_DIR/scripts/release/validate_sales_release_config.escript'"
            " config/sys.pro.config",
            source,
        )
        self.assertNotIn("SALES_VALIDATOR=", source)
        self.assertNotIn("escript scripts/validate_sales_release_config.escript", source)

    def test_deploy_lib_parses_cleanly(self):
        # 双引号串内的引号配对错位（连注释里的一个 " 都算）只能在 bash 解析层抓住。
        deploy_script = ROOT / "scripts/lib/blue_green_deploy.sh"
        result = subprocess.run(
            ["bash", "-n", str(deploy_script)], capture_output=True, text=True
        )
        self.assertEqual(
            result.returncode, 0, f"bash -n failed:\n{result.stderr}"
        )

    def test_relxpro_release_apps_match_relx_config(self):
        # prod 构建（IMBOYENV=pro）走 relxpro.config：两个 release 描述的 app
        # 集合漂移 = 生产静默缺 app（imboy_journal:health() undef 事故）。
        # 该文件被 .gitignore 的 *pro*.config 覆盖（未被跟踪），缺失时跳过。
        import re

        relxpro = ROOT / "relxpro.config"
        if not relxpro.is_file():
            self.skipTest("relxpro.config not present (untracked deploy-local file)")

        def release_apps(name: str) -> set:
            text = (ROOT / name).read_text(encoding="utf-8")
            match = re.search(
                r"\{release,\s*\{imboy,[^}]*\},\s*\[(.*?)\]\s*\}\.",
                text,
                re.S,
            )
            assert match, f"no release clause in {name}"
            body = re.sub(r"%%.*", "", match.group(1))
            return {
                token.strip().strip("{}").strip().split(",")[0].strip()
                for token in body.replace("\n", " ").split(",")
                if token.strip()
            }

        self.assertEqual(
            release_apps("relx.config"),
            release_apps("relxpro.config"),
            "relx.config and relxpro.config release app sets drifted",
        )


if __name__ == "__main__":
    unittest.main()
