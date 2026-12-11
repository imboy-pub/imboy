"""Regression guard for executable deployment-script paths."""

from pathlib import Path
import unittest


ROOT = Path(__file__).resolve().parents[3]


class DeploymentScriptPathTest(unittest.TestCase):
    def test_sales_release_validator_path_matches_repository_layout(self):
        deploy_script = ROOT / "scripts/lib/blue_green_deploy.sh"
        validator = ROOT / "scripts/release/validate_sales_release_config.escript"
        source = deploy_script.read_text(encoding="utf-8")

        self.assertTrue(validator.is_file(), f"missing validator: {validator}")
        self.assertIn(
            'SALES_VALIDATOR="$PROJECT_DIR/scripts/release/validate_sales_release_config.escript"',
            source,
        )
        # 引用带 \$ 转义：ssh_exec 串由本地 shell 先展开（set -u 下远端侧变量必须转义）
        self.assertIn('escript "\\$SALES_VALIDATOR" config/sys.pro.config', source)
        self.assertNotIn("escript scripts/validate_sales_release_config.escript", source)


if __name__ == "__main__":
    unittest.main()
