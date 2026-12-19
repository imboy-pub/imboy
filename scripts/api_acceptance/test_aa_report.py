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

    def test_error_envelope_and_mixed_candidate(self):
        op = "GET /api/v1/page"
        case = dict(method="GET", path="/api/v1/page", applicability="applicable")
        record = dict(case_id="a", status=200, sha="s", round=1, method="GET",
                      req_url=case["path"], resp_text={"code": 400})
        result = dict(outcome="PASS", sha="s", round=1)
        self.assertFalse(assess({"a": case}, {"a": result}, [record], {op}, 1)[1])
        rows = [dict(record, resp_text={"code": 0}), dict(record, case_id="b", sha="t")]
        results = {"a": result, "b": dict(result, sha="t")}
        self.assertFalse(assess(dict(a=case, b=case), results, rows, {op}, 1)[1])
