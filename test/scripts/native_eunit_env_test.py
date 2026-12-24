"""Guard the native EUnit runner's private throttle config handoff."""
from pathlib import Path
import re
import unittest

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "scripts/ci/native-eunit-run.sh"


class NativeEunitEnvironmentTests(unittest.TestCase):
    def test_private_config_is_exported_for_each_database_setup(self):
        source = RUNNER.read_text()
        prepare = re.search(
            r"^prepare_database\(\) \{\n.*?^\}",
            source,
            re.MULTILINE | re.DOTALL,
        )
        self.assertIsNotNone(prepare)
        body = prepare.group(0)
        self.assertIn('export EUNIT_CONFIG="${W403_CONFIG_PATH%.config}"', body)
        self.assertIn('export IMBOY_TEST_CONFIG="$W403_CONFIG_PATH"', body)

    def test_sudo_env_allowlist_preserves_config_but_not_test_selectors(self):
        source = RUNNER.read_text()
        root = re.search(
            r"^root_command\(\) \{\n.*?^\}",
            source,
            re.MULTILINE | re.DOTALL,
        )
        self.assertIsNotNone(root)
        body = root.group(0)
        allowlist = re.search(r"allowed=\(([^\n]+)\)", body)
        self.assertIsNotNone(allowlist)
        names = set(allowlist.group(1).split())
        self.assertIn("IMBOY_TEST_CONFIG", names)
        self.assertNotIn("EUNIT_MODS", names)
        self.assertNotIn("t", names)
        self.assertNotIn("GITHUB_TOKEN", names)

    def test_marker_template_binding_crosses_allowlist_without_selectors(self):
        source = RUNNER.read_text()
        root = re.search(
            r"^root_command\(\) \{\n.*?^\}",
            source,
            re.MULTILINE | re.DOTALL,
        )
        self.assertIsNotNone(root)
        body = root.group(0)
        allowlist = re.search(r"allowed=\(([^\n]+)\)", body)
        self.assertIsNotNone(allowlist)
        names = set(allowlist.group(1).split())
        self.assertIn("IMBOY_EUNIT_MARKER_TEMPLATE", names)
        self.assertNotIn("EUNIT_MODS", names)
        self.assertNotIn("t", names)
        self.assertIn('unset IMBOY_EUNIT_MARKER_TEMPLATE', source)


if __name__ == "__main__":
    unittest.main()
