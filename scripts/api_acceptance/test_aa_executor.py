import unittest
from unittest.mock import Mock

from aa_executor import Context, Executor, check_assertion


class StrictAssertions(unittest.TestCase):
    def test_business_code_cannot_override_missing_data(self):
        runner = Executor.__new__(Executor)
        runner.state = {"done": [], "results": {}}
        runner.routes = {"POST /item": {}}
        runner.ctx = Context()
        runner.record_result = Mock()
        runner.do_attempt = Mock(return_value=dict(
            status=200, body={"code": 0, "id": 9}, text="", headers={}, dur=1))
        outcome = runner.run_case(dict(
            case_id="create", method="POST", path="/item", applicability="applicable",
            depends_on="", param_sources="item=$resp.id", expected_business="0",
            assertions="status=200|json:code=0|json:payload=__exists__"))
        self.assertEqual(outcome, "ASSERT_FAIL")
        runner.do_attempt.assert_called_once()
        self.assertNotIn("item", runner.ctx.vars)

    def test_sources(self):
        ctx = Context()
        ctx.apply_param_sources("x=$resp.id; y=$resp.id|z=$status", {"id": 7}, {}, 201)
        self.assertEqual(ctx.vars, dict(x=7, y=7, z=201))

    def test_internal_field_presence(self):
        for body, expected in [({"id": 2}, True), ({}, False)]:
            result, _ = check_assertion("json:id__exists__", 200, body, {}, "")
            self.assertEqual(result, expected)

    def test_unresolved_variables_block_before_http(self):
        runner = Executor.__new__(Executor)
        runner.ctx = Context()
        for path, spec in [("/{{id}}", ""), ("/", "query:id={{id}}"), ("/", "hdr:X={{id}}")]:
            result = runner.do_attempt(dict(method="GET", path=path, scenario=spec))
            self.assertEqual(result["error"], "PARAM_UNRESOLVED")

    def test_route_shape_preserves_method_and_literals(self):
        from aa_executor import route_shape
        self.assertEqual(route_shape("GET /item/<source>"), route_shape("GET /item/<id>"))
        self.assertNotEqual(route_shape("POST /item/<id>"), route_shape("GET /item/<id>"))
        self.assertNotEqual(route_shape("GET /item/list"), route_shape("GET /item/<id>"))

    def test_catalog_list_bounds(self):
        for spec, items, ok in [
            ("items __len>=7__", [1] * 7, True), ("items __len>=7__", [1] * 6, False),
            ("items=__len>=1__", [], False), ("items=__len=0__", [], True),
            ("items=__len=0__", None, False),
        ]:
            self.assertEqual(check_assertion("json:" + spec, 200, {"items": items}, {}, "")[0], ok)
