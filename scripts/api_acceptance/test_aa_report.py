import unittest

from aa_report import assess


class CoverageTest(unittest.TestCase):
    def test_operation_requires_positive_and_all_cases(self):
        op = "GET /api/v1/items/<id>"
        case = dict(method="GET", path="/api/v1/items/{{id}}", applicability="applicable")
        catalog = {"a": case, "b": dict(case, applicability="applicable-negative")}
        results = {k: dict(outcome="PASS", sha="s", round=1) for k in catalog}
        requests = [dict(case_id=k, status=status, sha="s", round=1,
                         method="GET", req_url="/api/v1/items/42")
                    for k, status in zip(catalog, (200, 401))]

        def check(rows):
            return assess(catalog, results, rows, {op}, 1)[1]

        self.assertEqual(check(requests), {op})
        self.assertFalse(check(requests[1:]))
        self.assertFalse(check([dict(requests[0], status=400), requests[1]]))
        self.assertFalse(check([dict(requests[0], req_url="/other"), requests[1]]))
        self.assertFalse(check([dict(requests[0], sha="old"), requests[1]]))
        results["b"]["outcome"] = "ASSERT_FAIL"
        self.assertFalse(check(requests))
        del results["b"]
        self.assertFalse(check(requests))
        self.assertFalse(assess(catalog, results, [], {op}, 1)[2])
