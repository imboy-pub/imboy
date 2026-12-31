"""Fixed-vector drift guard between the Erlang and SQL witness vectors.

The Erlang EUnit module proves the v66 imboy-terminal-v1 statement layout and
the Ed25519 signatures; scripts/ops/migration/witness/vector_check.sql proves
that fn_witness_quorum rebuilds the same message through the C verifier. Both
carry the same hex constants; this hermetic check fails if either copy drifts.
"""
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
SQL = ROOT / "scripts/ops/migration/witness/vector_check.sql"
ERL = ROOT / "test/msg_journal_witness_vector_tests.erl"

EXPECTED = {
    "authority": "ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf",
    "member_a": "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a",
    "member_b": "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c",
    "member_c": "fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025",
    "hash": "69b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2",
    "msg": ("696d626f792d7465726d696e616c2d7631"
            "ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf"
            "706733302d766563746f7200706172742d3100696e73742d31000000000000000007"
            "68616e646f66662d31006465636973696f6e2d31000000018bcfe56800"
            "69b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2"
            "000000000000000100000000000000010000000000000000"),
    "sig_a": ("2463ef8f01d59015900b801d980b923d678f6f7b3d868d0f7f2b6a5eb70aa915"
              "93085c97eb27cebdd3b1d339a772a2ab18e323c82a304b7744b0d4bbbdb7e00c"),
    "sig_b": ("09f07a2f6101bd14441d926792cce7964b81bd996efeec122c50e01a1bb30d67"
              "eb9834312cb96612d1f5a59c4521e0a77ff9d7f8b514c138af3cbebbf1246b00"),
}


def sql_constants(text):
    found = dict(re.findall(r"(\w+) bytea := decode\('([0-9a-f]{64,})','hex'\)", text))
    return found


def erl_constants(text):
    def macro(name):
        match = re.search(r"-define\(" + name + r",\s*\"([0-9a-f]+)\"\s*\)\.", text)
        if not match:
            raise AssertionError(f"missing Erlang vector macro {name}")
        return match.group(1)
    return {
        "authority": macro("AUTHORITY"),
        "member_a": macro("PUB_A"),
        "member_b": macro("PUB_B"),
        "hash": macro("HASH"),
        "msg": macro("MSG"),
        "sig_a": macro("SIG_A"),
        "sig_b": macro("SIG_B"),
    }


class WitnessVector(unittest.TestCase):
    def test_sql_vector_matches_expected(self):
        found = sql_constants(SQL.read_text())
        self.assertEqual(set(found), {"authority", "a", "b", "c", "h", "msg", "x", "y"})
        self.assertEqual(found["authority"], EXPECTED["authority"])
        self.assertEqual(found["a"], EXPECTED["member_a"])
        self.assertEqual(found["b"], EXPECTED["member_b"])
        self.assertEqual(found["c"], EXPECTED["member_c"])
        self.assertEqual(found["h"], EXPECTED["hash"])
        self.assertEqual(found["msg"], EXPECTED["msg"])
        self.assertEqual(found["x"], EXPECTED["sig_a"])
        self.assertEqual(found["y"], EXPECTED["sig_b"])

    def test_erlang_vector_matches_expected(self):
        found = erl_constants(ERL.read_text())
        for key, value in found.items():
            self.assertEqual(value, EXPECTED[key], key)

    def test_sql_exercises_the_real_functions(self):
        text = SQL.read_text()
        for needle in ("to_regprocedure('public.imboy_verify_ed25519(bytea,bytea,bytea)')",
                       "public.fn_witness_ready(", "public.fn_witness_quorum(",
                       "witness_no_quorum", "witness_vector_tampered_signature_accepted",
                       "SELECT 'witness_vector=OK'", "ROLLBACK;"):
            self.assertIn(needle, text)

    def test_vector_shapes(self):
        msg = bytes.fromhex(EXPECTED["msg"])
        self.assertTrue(msg.startswith(b"imboy-terminal-v1"))
        self.assertEqual(len(msg), 168)
        self.assertEqual(len(bytes.fromhex(EXPECTED["sig_a"])), 64)
        self.assertEqual(len(bytes.fromhex(EXPECTED["sig_b"])), 64)
        self.assertNotEqual(EXPECTED["sig_a"], EXPECTED["sig_b"])


if __name__ == "__main__":
    unittest.main()
