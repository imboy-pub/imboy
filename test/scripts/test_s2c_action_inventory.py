import csv
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parents[2] / "scripts/checks/reliability"


class InventoryTests(unittest.TestCase):
    def test_new_wal_notice_action_requires_inventory_row(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            src.mkdir()
            (src / "msg_journal_s2c_notice.erl").write_text(
                '-module(msg_journal_s2c_notice).\n'
                'owns_action(<<"known">>) -> true;\n'
                'owns_action(<<"new_notice">>) -> true;\n'
                'owns_action(_) -> false.\n'
            )
            matrix = root / "matrix.tsv"
            base = "action\tclass\tsource\nknown\tdurable\tsrc/demo.erl\n"
            for category, expected in [(None, 1), ("ephemeral", 1), ("durable", 0)]:
                with self.subTest(category=category):
                    row = f"new_notice\t{category}\tsrc/demo.erl\n" if category else ""
                    matrix.write_text(base + row)
                    result = subprocess.run(
                        [sys.executable, str(HERE / "check_inventory.py"), str(root), str(matrix)],
                        text=True, capture_output=True,
                    )
                    self.assertEqual(result.returncode, expected, result.stdout + result.stderr)
                    if expected:
                        self.assertIn("DURABLE:new_notice", result.stdout)

    def test_literal_forwarder_dynamic_and_raw_map(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "src").mkdir()
            module = root / "src/demo.erl"
            matrix = root / "matrix.tsv"
            with matrix.open("w") as f:
                writer = csv.writer(f, delimiter="\t")
                writer.writerows([["action","class","source"],["known","ephemeral","src/demo.erl"]])
            base = """-module(demo).
                send(A) -> msg_s2c_ds:send(0, [1], A, <<>>, null, #{}, no_save).
                known() -> send(<<"known">>).
            """
            for extra, status, term in [
                ("", 0, "unresolved_or_invalid=0"),
                ("bad(A) -> send(A).", 1, "external action parameter"),
                ('bounded(A) when A =:= <<"known">> -> send(A).', 0, "unresolved_or_invalid=0"),
                ('bad() -> send(<<"novel">>).', 1, "novel"),
                ('bad(C) -> msg_s2c_ds:send_tx(C,0,[1],<<"novel">>,#{},<<"id">>,[0]).', 1, "novel"),
                ('bad(Req) -> send(maps:get(action,Req)).', 1, "UNRESOLVED"),
                ('bad() -> #{<<"type">> => <<"S2C">>, <<"action">> => <<"novel">>}.', 1, "novel"),
            ]:
                with self.subTest(extra=extra):
                    module.write_text(base + extra)
                    r = subprocess.run([sys.executable,str(HERE / "check_inventory.py"),str(root),str(matrix)],
                                       text=True, capture_output=True)
                    self.assertEqual(r.returncode, status, r.stdout + r.stderr)
                    self.assertIn(term, r.stdout)


if __name__ == "__main__":
    unittest.main()
