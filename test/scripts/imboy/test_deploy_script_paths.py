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


if __name__ == "__main__":
    unittest.main()
