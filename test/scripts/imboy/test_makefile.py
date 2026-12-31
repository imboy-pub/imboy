import io
import json
import os
from pathlib import Path
import shutil
import subprocess
import tarfile
import tempfile
import unittest


ROOT = Path(__file__).resolve().parents[3]
MAKE = shutil.which("gmake") or shutil.which("make")


class MakefileTest(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix="imboy-make-test-")
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        for name in ("Makefile", "erlang.mk", "include/deps.mk", "include/tpl.mk", "include/cli.mk", "include/quality.mk"):
            self.write(name, (ROOT / name).read_text())
        self.write("VERSION", "0.0.0\n")
        (self.root / ".erlang.mk").mkdir()
        self.write("config/sys.config.example", "[].\n")
        self.write("relx.config", '{release, {imboy, "0.0.0"}, [imboy]}.\n{extended_start_script, true}.\n')
        self.write("scripts/dev/dependencies/mod_check.sh", 'echo "audit:$1"\nexit "${AUDIT_EXIT:-0}"\n')
        self.write("scripts/quality.escript", '''#!/usr/bin/env escript
main(Args) ->
    {ok, F} = file:open("quality.calls", [append]),
    io:format(F, "~p~n", [Args]), file:close(F), halt(0).
''')
        # The quality-full Make recipe invokes this wrapper in its temporary repo.
        self.write("scripts/ci/quality_timed.sh", (ROOT / "scripts/ci/quality_timed.sh").read_text())
        self.write("probe.mk", '''.PHONY: probe
probe:
	@printf 'eunit_var=[%s] relx=[%s] sys=[%s] default=[%s] mods=[%s]\\n' '$(EUNIT)' '$(RELX_CONFIG)' '$(_SYS_RUNTIME_SRC)' '$(.DEFAULT_GOAL)' '$(EUNIT_MODS)'
''')
        self.environment = {
            name: value for name, value in os.environ.items()
            if name in ("PATH", "HOME", "TMPDIR", "LANG")
        }
        self.options = ["SKIP_DEPS=1", "DEPS=", "BUILD_DEPS=relx", "TEST_DEPS=", "DOC_DEPS=",
                        "LOCAL_DEPS=", "ERLC_COMPILE_OPTS=", "ERLC_OPTS=+debug_info",
                        "TEST_ERLC_OPTS=+debug_info -DTEST=1", "PROJECT_MOD="]

    def write(self, name, content):
        destination = self.root / name
        destination.parent.mkdir(parents=True, exist_ok=True)
        destination.write_text(content)
        return destination

    def make(self, *arguments, success=True, executable=MAKE):
        result = subprocess.run(
            [executable, "--no-print-directory", "-f", "Makefile", "-f", "probe.mk", *self.options, *arguments],
            cwd=self.root, env=self.environment, text=True, stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, timeout=60,
        )
        if success:
            self.assertEqual(result.returncode, 0, result.stdout)
            self.assertNotIn("Runtime terminating", result.stdout)
        else:
            self.assertNotEqual(result.returncode, 0, result.stdout)
        return result

    def journal_transport_fixture(self):
        # The offline fixture has no fetched deps. Exercise the real test-build
        # recipe with a transport module that requires TEST compilation.
        self.write("deps/imboy_journal/src/imboy_journal_transport.erl", """\
-module(imboy_journal_transport).
-ifndef(TEST).
-error("transport test support requires TEST").
-endif.
""")

    def pure_tests(self):
        self.journal_transport_fixture()
        self.write("test/make_probe_tests.erl", '''-module(make_probe_tests).
-include_lib("eunit/include/eunit.hrl").
passes_test() -> ?assertEqual(2, 1 + 1).
generator_test_() -> ?_assertEqual(ok, ok).
''')
        self.write("test/talk_record_owned_eunit_fixture.erl", '''-module(talk_record_owned_eunit_fixture).
-export([entry/1]).
entry(Module) -> Module.
''')
        self.write(
            "test/eunit_nonempty_guard.erl",
            (ROOT / "test/common/eunit_nonempty_guard.erl").read_text(),
        )

    def release_probe(self):
        self.write("src/make_probe.erl", "-module(make_probe).\n-export([value/0]).\nvalue() -> ok.\n")
        with (self.root / "probe.mk").open("a") as stream:
            stream.write('''
define relx_release.erl
    {ok, _} = file:read_file("config/sys.runtime.config"),
    true = filelib:is_file("ebin/imboy.app"),
    ok = file:write_file("release.called", <<"ok">>), halt(0).
endef
define relx_tar.erl
    halt(0).
endef
''')
        executable = self.write("_rel/imboy/bin/imboy", '''#!/usr/bin/env python3
import json, os
from pathlib import Path
Path("run.env").write_text(json.dumps({name: os.environ.get(name) for name in
    ["BIGMODEL_API_KEY", "ARK_API_KEY", "BAILIAN_API_KEY"]}))
''')
        executable.chmod(0o755)

    def test_configuration_selection(self):
        self.write("config/sys..config", "unused when IMBOYENV is unset\n")
        for environment in ("", "local", "dev", "pro"):
            with self.subTest(environment=environment):
                result = self.make("probe", "IMBOYENV=" + environment)
                self.assertIn("relx=[" + str(self.root.resolve() / "relx.config") + "]", result.stdout)
                self.assertIn("sys=[config/sys.config.example]", result.stdout)
                if environment:
                    relx = self.write("relx" + environment + ".config", "[].\n")
                    config = self.write("config/sys." + environment + ".config", "[].\n")
                    result = self.make("probe", "IMBOYENV=" + environment)
                    self.assertIn("/relx" + environment + ".config]", result.stdout)
                    self.assertIn("sys=[config/sys." + environment + ".config]", result.stdout)
                    relx.unlink()
                    config.unlink()
        self.write("config/sys.config", "[].\n")
        self.assertIn("sys=[config/sys.config]", self.make("probe").stdout)
        self.assertIn("default=[test-build]", self.make("probe").stdout)

    def hex_fixture(self):
        # Exercise erlang.mk's actual eval-generated fetch/extract recipe offline.
        # Only the Hex transport is replaced; no shared deps/cache or network I/O.
        self.write(".erlang.mk/dep_built/hex_core", "offline transport fixture\n")
        self.write("fixtures/hex_core.erl", '''-module(hex_core).
-export([default_config/0]).
default_config() -> #{offline_fixture => true}.
''')
        self.write("fixtures/hex_repo.erl", '''-module(hex_repo).
-export([get_tarball/3]).
get_tarball(#{offline_fixture := true} = Config, <<"fixture">>, <<"1.0.0">>) ->
    ok = file:write_file("hex.request", <<"fixture 1.0.0">>),
    case maps:get(response_status, Config, 200) of
        200 ->
            {ok, Tarball} = file:read_file("fixtures/package.tar"),
            {ok, {200, [], Tarball}};
        Status -> {ok, {Status, [], <<"offline fixture failure">>}}
    end.
''')
        subprocess.run(
            ["erlc", "-Werror", "-o", "fixtures", "fixtures/hex_core.erl", "fixtures/hex_repo.erl"],
            cwd=self.root, env=self.environment, check=True, capture_output=True, timeout=20,
        )
        bin_dir = self.root / "bin"
        bin_dir.mkdir(exist_ok=True)
        real_tar = shutil.which("tar")
        tar = bin_dir / "tar"
        tar.write_text(
            "#!/bin/sh\n"
            "for arg in \"$@\"; do\n"
            "  if [ \"$arg\" = \"-\" ]; then\n"
            "    data=$(mktemp \"${TMPDIR:-/tmp}/imboy-hex-tar.XXXXXXXX\") || exit 1\n"
            "    cat > \"$data\"\n"
            "    if [ ! -s \"$data\" ]; then\n"
            "      rm -f \"$data\"\n"
            "      echo \"tar: empty archive\" >&2\n"
            "      exit 2\n"
            "    fi\n"
            f"    {real_tar} \"$@\" < \"$data\"\n"
            "    rc=$?\n"
            "    rm -f \"$data\"\n"
            "    exit $rc\n"
            "  fi\n"
            "done\n"
            f"exec {real_tar} \"$@\"\n"
        )
        tar.chmod(0o755)
        self.environment["PATH"] = str(bin_dir) + os.pathsep + self.environment["PATH"]
        payload = b"verified local Hex payload\n"
        contents = io.BytesIO()
        with tarfile.open(fileobj=contents, mode="w:gz") as archive:
            member = tarfile.TarInfo("payload.txt")
            member.size = len(payload)
            archive.addfile(member, io.BytesIO(payload))
        with tarfile.open(self.root / "fixtures/package.tar", mode="w") as archive:
            member = tarfile.TarInfo("contents.tar.gz")
            member.size = len(contents.getvalue())
            archive.addfile(member, io.BytesIO(contents.getvalue()))
        return (
            os.path.realpath(self.root / "deps/fixture"), "DEPS=fixture", "dep_fixture=hex 1.0.0",
            "NO_AUTOPATCH=fixture", "ERL=erl -noshell -pa fixtures",
            "CACHE_DIR=" + str(self.root / "cache"),
        ), payload

    def test_hex_fetch_runs_before_extraction_with_and_without_cache(self):
        arguments, payload = self.hex_fixture()
        for cached in (0, 1):
            with self.subTest(cached=cached):
                shutil.rmtree(self.root / "deps/fixture", ignore_errors=True)
                self.make(*arguments, "CACHE_DEPS=" + str(cached))
                self.assertEqual((self.root / "hex.request").read_text(), "fixture 1.0.0")
                self.assertEqual((self.root / "deps/fixture/payload.txt").read_bytes(), payload)
                (self.root / "hex.request").unlink()
                shutil.rmtree(self.root / "deps/fixture")
                if cached:
                    # A populated cache must work when the transport would fail.
                    self.make(*arguments, "CACHE_DEPS=1", "HEX_CONFIG=#{response_status => 503}")
                    self.assertFalse((self.root / "hex.request").exists())
                    self.assertEqual((self.root / "deps/fixture/payload.txt").read_bytes(), payload)

    def test_hex_download_and_archive_failures_remain_failures(self):
        arguments, _ = self.hex_fixture()
        for cached in (0, 1):
            for failure in ("transport", "archive"):
                with self.subTest(cached=cached, failure=failure):
                    if failure == "archive":
                        (self.root / "fixtures/package.tar").write_bytes(b"invalid archive")
                    status = 503 if failure == "transport" else 200
                    result = self.make(
                        *arguments, "CACHE_DEPS=" + str(cached),
                        "HEX_CONFIG=#{response_status => " + str(status) + "}", success=False,
                    )
                    self.assertEqual((self.root / "hex.request").read_text(), "fixture 1.0.0")
                    if failure == "transport":
                        self.assertIn("Error 503", result.stdout)
                    self.assertFalse((self.root / "deps/fixture/payload.txt").exists())
                    (self.root / "hex.request").unlink()
                    shutil.rmtree(self.root / "deps/fixture")

    def test_audit_and_help_have_no_release_side_effects(self):
        self.write("relxlocal.config", "this is invalid Erlang\n")
        self.write(".env.local", "BIGMODEL_API_KEY=$(touch SECRET_READ)\n")
        erlang_probe = self.write("bin/erl-probe", '#!/bin/sh\nprintf called >> erlang.calls\nexit 93\n')
        erlang_probe.chmod(0o755)
        for executable in dict.fromkeys([MAKE, shutil.which("make")]):
            for arguments in (("help",), ("mod-check",), ("-j4", "help", "mod-check")):
                with self.subTest(make=executable, arguments=arguments):
                    self.make(*arguments, "IMBOYENV=local", "ERL=bin/erl-probe", executable=executable)
                    self.assertFalse((self.root / "config/sys.runtime.config").exists())
                    self.assertFalse((self.root / "deps").exists())
                    self.assertFalse((self.root / "SECRET_READ").exists())
                    self.assertFalse((self.root / "erlang.calls").exists())
        result = self.make("mod-check", "_RELX_SRC=$(if true, relxlocal.config)")
        self.assertIn("audit:check", result.stdout)
        self.environment["AUDIT_EXIT"] = "7"
        self.assertIn("Error 7", self.make("mod-check", success=False).stdout)

    def test_feature_smoke_preserves_arguments_without_evaluation_or_secret_output(self):
        self.write("test/smoke/run_feature_flag_smoke.sh", r'''for argument; do printf '%s\0' "$argument"; done > feature.args
printf '%s\0' "$IMBOY_FEATURE_BASE_URL" "$IMBOY_FEATURE_PUBLIC_PATH" \
    "$IMBOY_FEATURE_ADMIN_PATH" "$IMBOY_FEATURE_TIMEOUT" > feature.env
''')
        values = {
            "FEATURE_SMOKE_BASE_URL": "http://127.0.0.1:9800",
            "FEATURE_SMOKE_PUBLIC_PATH": "/custom/features",
            "FEATURE_SMOKE_ADMIN_PATH": "/custom/admin/features",
            "FEATURE_SMOKE_TIMEOUT": "7",
            "FEATURE_SMOKE_ADMIN_HEADER": '''authorization: Bearer a'b"c;$(touch COMMAND_EXECUTED)''',
            "FEATURE_SMOKE_FORBIDDEN_HEADER": "authorization: Bearer limited token",
            "FEATURE_SMOKE_EXPECTS": "core=true moment=false",
            "FEATURE_SMOKE_INSECURE": "1",
            "FEATURE_SMOKE_SHOW_BODY": "1",
        }
        arguments = [name + "=" + value.replace("$", "$$") for name, value in values.items()]
        result = self.make("feature-smoke", *arguments)
        expected = ["--insecure", "--show-body", "--admin-header", values["FEATURE_SMOKE_ADMIN_HEADER"],
                    "--forbidden-header", values["FEATURE_SMOKE_FORBIDDEN_HEADER"],
                    "--expect", "core=true", "--expect", "moment=false"]
        self.assertEqual((self.root / "feature.args").read_bytes().split(b"\0")[:-1],
                         [value.encode() for value in expected])
        self.assertEqual((self.root / "feature.env").read_bytes().split(b"\0")[:-1],
                         [values[name].encode() for name in list(values)[:4]])
        self.assertFalse((self.root / "COMMAND_EXECUTED").exists())
        self.assertNotIn("authorization:", result.stdout)

    def test_feature_smoke_defaults_missing_url_and_failure_propagation(self):
        self.write("test/smoke/run_feature_flag_smoke.sh", (ROOT / "test/smoke/run_feature_flag_smoke.sh").read_text())
        for base_url in ("", " \t "):
            with self.subTest(base_url=base_url):
                result = self.make("feature-smoke", "FEATURE_SMOKE_BASE_URL=" + base_url, success=False)
                self.assertIn("FEATURE_SMOKE_BASE_URL is required.", result.stdout)
        self.write("test/smoke/run_feature_flag_smoke.sh", r'''for argument; do printf '%s\0' "$argument"; done > feature.args
printf '%s\0' "$IMBOY_FEATURE_PUBLIC_PATH" "$IMBOY_FEATURE_ADMIN_PATH" \
    "$IMBOY_FEATURE_TIMEOUT" > feature.env
exit "${SMOKE_EXIT:-0}"
''')
        arguments = ("feature-smoke", "FEATURE_SMOKE_BASE_URL=http://127.0.0.1:9800")
        self.make(*arguments)
        self.assertEqual((self.root / "feature.args").read_bytes(), b"")
        self.assertEqual((self.root / "feature.env").read_bytes(),
                         b"/v1/app/features\0/adm/admin/config/features\x0015\0")
        self.environment["SMOKE_EXIT"] = "7"
        self.assertIn("Error 7", self.make(*arguments, success=False).stdout)

    def test_release_rejects_missing_invalid_and_whitespace_paths(self):
        for target in ("rel", "run", "relx-rel", "relup", "relx-relup"):
            with self.subTest(target=target):
                result = self.make(target, "RELX_CONFIG=missing.config", success=False)
                self.assertIn("Missing relx configuration", result.stdout)
        self.write("relxlocal.config", "[].\n")
        self.assertIn("Invalid relx", self.make("rel", "IMBOYENV=local", success=False).stdout)
        result = self.make("rel", "_RELX_SRC=$(if true, relxlocal.config)", success=False)
        self.assertIn("/ relxlocal.config]", result.stdout)
        self.write("relx.config", "invalid Erlang\n")
        self.make("rel", success=False)

    def test_release_prerequisites_and_failure_propagation(self):
        self.release_probe()
        self.make("-j4", "help", "rel", "RELX_TAR=0")
        self.assertEqual((self.root / "config/sys.runtime.config").read_text(), "[].\n")
        self.assertTrue((self.root / "release.called").exists())
        (self.root / "release.called").unlink()
        (self.root / "config/sys.config.example").unlink()
        self.make("rel", success=False)
        self.assertFalse((self.root / "release.called").exists())
        self.write("config/sys.config.example", "[].\n")
        self.write("src/broken.erl", "invalid Erlang\n")
        self.make("rel", success=False)
        self.assertFalse((self.root / "release.called").exists())

    def test_run_loads_literal_llm_values_with_existing_precedence(self):
        self.release_probe()
        literal = "fake$cash#hash with spaces"
        self.environment["BIGMODEL_API_KEY"] = "inherited"
        self.environment["ARK_API_KEY"] = literal
        self.write(".env.local", "BIGMODEL_API_KEY=" + literal + "\nBAILIAN_API_KEY=\n")
        self.write(".env", "BIGMODEL_API_KEY=fallback\nBAILIAN_API_KEY=" + literal + "\n")
        self.make("run")
        values = json.loads((self.root / "run.env").read_text())
        self.assertEqual(list(values.values()), [literal, literal, literal])
        self.make("run", "BIGMODEL_API_KEY=command$$literal# with spaces")
        self.assertEqual(json.loads((self.root / "run.env").read_text())["BIGMODEL_API_KEY"],
                         "command$literal# with spaces")

    def test_eunit_always_uses_native_erlang_mk_rule(self):
        # erlang.mk is vendored: `EUNIT` must stay `system` (its official switch), and
        # neither quality.mk nor Makefile may add prerequisites/recipes that hijack `eunit`.
        for environment in ("", "local", "dev"):
            for arguments in ([], ["t=make_probe_tests"], ["EUNIT_CONFIG=config/sys.local"]):
                with self.subTest(environment=environment, arguments=arguments):
                    self.assertIn("eunit_var=[system]", self.make("probe", "IMBOYENV=" + environment, *arguments).stdout)
        self.pure_tests()
        self.write("config/sys.local.config", "[].\n")
        bare = self.make("eunit", "IMBOYENV=local").stdout
        self.assertIn("passed", bare)
        self.assertNotIn("quality gate 未供给", bare)
        self.assertNotIn("== EUNIT PG", bare)

    def test_parallel_aliases_do_not_run_native_tests_and_dedup(self):
        self.write("src/broken.erl", "invalid Erlang\n")
        for target in ("eunit-full", "eunit-all", "quality-full", "quality-group"):
            with self.subTest(target=target):
                self.make(target, "IMBOYENV=local", "g=make_probe_tests")
                self.assertFalse((self.root / "ebin/broken.beam").exists())
        calls = (self.root / "quality.calls").read_text()
        self.assertEqual(calls.count('["eunit","--full"]'), 3)
        self.assertEqual(calls.count('["eunit","--group=make_probe_tests"]'), 1)
        self.make("-j4", "eunit-full", "eunit-all", "quality-full", "IMBOYENV=local")
        self.assertEqual((self.root / "quality.calls").read_text().count('["eunit","--full"]'), 4)

    def test_native_module_function_and_test_failure(self):
        self.pure_tests()
        for environment in ("", "local"):
            for selection in ("make_probe_tests", "make_probe_tests:generator_test_"):
                self.assertIn("passed", self.make("eunit", "IMBOYENV=" + environment, "t=" + selection).stdout)
        self.assertIn("mods=[make_probe_tests]", self.make("probe", "EUNIT_MODS=make_probe_tests").stdout)
        self.make("eunit", "EUNIT_MODS=make_probe_tests")
        self.make("eunit", "EUNIT_MODS=", success=False)
        self.write("test/make_probe_tests.erl", '''-module(make_probe_tests).
-include_lib("eunit/include/eunit.hrl").
fails_test() -> ?assert(false).
''')
        self.make("eunit", "t=make_probe_tests", success=False)
        self.write("test/empty_probe_tests.erl", '''-module(empty_probe_tests).
-export([helper/0]).
helper() -> ok.
''')
        for environment in ("", "local"):
            self.make("eunit", "IMBOYENV=" + environment, "t=empty_probe_tests", success=False)
        self.assertFalse((self.root / "quality.calls").exists())

    def test_local_wrapper_aliases_are_fixed_and_forward_parameters(self):
        self.pure_tests()
        self.write("config/sys.local.config", "[].\n")
        for target in ("eunit-local", "eunit-legacy", "eunit-local-legacy"):
            with self.subTest(target=target):
                result = self.make(target, "IMBOYENV=local", "EUNIT_USE_RELAY=0", "EUNIT_MODS=make_probe_tests")
                self.assertIn("passed", result.stdout)
                self.assertIn("== EUNIT PG DIRECT:", result.stdout)
                self.assertFalse(list((self.root / "config").glob("sys.eunit-relay.*.config")))
        # Local wrapper semantics must not change when an archived gate STATE.json exists.
        quality_ctrl = self.root / "quality-ctrl"
        quality_ctrl.mkdir()
        (quality_ctrl / "STATE.json").write_text("{}\n")
        result = self.make("eunit-local", "IMBOYENV=local", "IMBOY_QUALITY_CTRL=" + str(quality_ctrl))
        self.assertIn("passed", result.stdout)
        self.assertIn("== EUNIT PG DIRECT:", result.stdout)
        self.assertFalse((self.root / "quality.calls").exists())
        (self.root / "config/sys.local.config").unlink()
        self.make("eunit-local", "EUNIT_USE_RELAY=0", success=False)

    def test_eunit_keeps_explicit_config_options(self):
        self.write("probe.mk", '''.PHONY: config-probe
config-probe:
	@printf '%s\\0' $(EUNIT_ERL_OPTS) > eunit.args
''')
        for options in ("-config config/owned", "-config config/base config/owned"):
            with self.subTest(options=options):
                self.make("config-probe", "EUNIT_ERL_OPTS=" + options)
                arguments = (self.root / "eunit.args").read_bytes().split(b"\0")[:-1]
                self.assertEqual(arguments.count(b"-config"), 1)
                self.assertEqual(arguments[:len(options.split())],
                                 [value.encode() for value in options.split()])
                self.assertNotIn(str(self.root / "config/sys.runtime").encode(), arguments)

    def test_eunit_config_precedence_and_owned_wrapper(self):
        self.pure_tests()
        self.write("src/make_probe.erl", "-module(make_probe).\n-export([value/0]).\nvalue() -> ok.\n")
        self.write("test/make_probe_tests.erl", '''-module(make_probe_tests).
-include_lib("eunit/include/eunit.hrl").
configuration_test() ->
    _ = application:load(imboy),
    Expected = list_to_atom(os:getenv("EXPECTED_CONFIG")),
    ?assertEqual({ok, Expected}, application:get_env(imboy, make_config)),
    {ok, ConfigArgs} = init:get_argument(config),
    ?assertEqual(1, length(lists:append(ConfigArgs))).
''')
        self.write("config/sys.config.example", "[{imboy, [{make_config, default}]}].\n")
        owned = self.write("config/owned.config", "[{imboy, [{make_config, owned}]}].\n")
        self.environment["EXPECTED_CONFIG"] = "default"
        self.make("eunit", "t=make_probe_tests")
        runtime = self.root / "config/sys.runtime.config"
        self.assertEqual(runtime.read_text(), "[{imboy, [{make_config, default}]}].\n")
        runtime.unlink()

        # A caller-owned config must neither be overwritten nor require the default source.
        (self.root / "config/sys.config.example").unlink()
        self.environment["EXPECTED_CONFIG"] = "owned"
        self.environment["IMBOY_TEST_CONFIG"] = "config/missing.config"
        self.make("eunit", "t=make_probe_tests", "EUNIT_CONFIG=config/missing",
                  "EUNIT_ERL_OPTS=-config config/owned -pa test ebin")
        self.make("eunit", "t=make_probe_tests", "EUNIT_CONFIG=config/owned")
        self.environment["EUNIT_CONFIG"] = "config/owned"
        self.make("eunit", "t=make_probe_tests")
        del self.environment["EUNIT_CONFIG"]
        self.environment["IMBOY_TEST_CONFIG"] = str(owned)
        self.make("eunit", "t=make_probe_tests")
        self.make("eunit-local", "t=make_probe_tests", "EUNIT_CONFIG=config/owned",
                  "EUNIT_USE_RELAY=0")
        self.assertFalse(runtime.exists())
        self.assertFalse(list((self.root / "config").glob("sys.eunit-relay.*.config")))

    def test_beam_recovery_test_mode_and_recursive_exclusions(self):
        self.journal_transport_fixture()
        self.write("src/make_probe.erl", '''-module(make_probe).
-export([mode/0]).
-ifdef(TEST).
mode() -> test.
-else.
mode() -> app.
-endif.
''')
        self.write("src/deep/nested/make_feature.erl", "-module(make_feature).\n-export([value/0]).\nvalue() -> ok.\n")
        for target, expected in (("compile", "app"), ("test-build", "test"), ("compile", "app")):
            self.make(target)
            result = subprocess.run(
                ["erl", "-noshell", "-pa", "ebin", "-eval",
                 "case make_probe:mode() of " + expected + " -> halt(0); _ -> halt(1) end."],
                cwd=self.root, env=self.environment, capture_output=True, timeout=10,
            )
            self.assertEqual(result.returncode, 0, result.stdout)
        self.make("imboy-prune-excluded-beams", "ERLC_EXCLUDE=make_feature")
        self.assertFalse((self.root / "ebin/make_feature.beam").exists())
        self.assertNotIn("make_feature", (self.root / "ebin/imboy.app").read_text())
        self.make("test-build", "ERLC_EXCLUDE=make_feature")
        self.assertTrue((self.root / ".erlang.mk/feature-test-ebin/make_feature.beam").exists())
        self.assertFalse((self.root / "ebin/make_feature.beam").exists())
        self.make("test-build")
        self.assertTrue((self.root / "ebin/make_feature.beam").exists())
        (self.root / "ebin/make_probe.beam").unlink()
        self.assertIn("beam missing", self.make("test-build").stdout)
        self.assertTrue((self.root / "ebin/make_probe.beam").exists())

    def test_perf_gate_requires_a_profile_and_forwards_workers(self):
        self.journal_transport_fixture()
        self.write("scripts/ci/eunit_perf_gate.escript", '''#!/usr/bin/env escript
main(Args) ->
    {ok, F} = file:open("perf.calls", [append]),
    io:format(F, "~p~n", [Args]), file:close(F), halt(7).
''')
        missing = self.make("perf-gate", success=False)
        self.assertEqual(2, missing.returncode)
        self.assertIn("IMBOY_EUNIT_PROFILE", missing.stdout)
        self.assertFalse((self.root / "perf.calls").exists())
        result = self.make("perf-gate", "IMBOY_EUNIT_PROFILE=/tmp/root-times.json", "IMBOY_QUALITY_WORKERS=6",
                           success=False)
        # make reports a failed recipe as its own status 2 and echoes the command's.
        self.assertEqual(2, result.returncode)
        self.assertIn("Error 7", result.stdout)
        self.assertIn('["--workers","6","/tmp/root-times.json"]', (self.root / "perf.calls").read_text())

    def test_feature_test_ebin_is_installed_atomically_for_concurrent_test_builds(self):
        self.journal_transport_fixture()
        # test-build recompiles the excluded modules unconditionally; two `make eunit`
        # in one checkout must never hand the other a half-written beam.
        self.write("src/make_probe.erl", "-module(make_probe).\n-export([value/0]).\nvalue() -> ok.\n")
        self.write("src/make_feature.erl", "-module(make_feature).\n-export([value/0]).\nvalue() -> ok.\n")
        recipe = self.make("-n", "test-build", "ERLC_EXCLUDE=make_feature").stdout
        self.assertRegex(recipe, r'mktemp -d "[^"]*feature-test-ebin/\.feature\.XXXXXX"')
        self.assertIn("trap 'rm -rf \"$out\"' EXIT INT TERM", recipe)
        self.assertIn('mv "$out"/*.beam "', recipe)
        self.assertNotRegex(recipe, r'-o \$\(IMBOY_FEATURE_TEST_EBIN\) ')
        # A warm tree: only the unconditional feature recompile is left to overlap.
        self.make("test-build", "ERLC_EXCLUDE=make_feature")
        build = [MAKE, "--no-print-directory", "-f", "Makefile", "-f", "probe.mk", *self.options,
                 "test-build", "ERLC_EXCLUDE=make_feature"]
        builds = [subprocess.Popen(build, cwd=self.root, env=self.environment, text=True,
                                   stdout=subprocess.PIPE, stderr=subprocess.STDOUT) for _ in range(3)]
        outputs = [proc.communicate(timeout=60)[0] for proc in builds]
        self.assertEqual([0, 0, 0], [proc.returncode for proc in builds], outputs)
        self.assertEqual([], list((self.root / ".erlang.mk/feature-test-ebin").glob(".*")))
        loaded = subprocess.run(
            ["erl", "-noshell", "-pa", ".erlang.mk/feature-test-ebin", "-eval",
             "make_feature:value() =:= ok andalso halt(0), halt(1)."],
            cwd=self.root, env=self.environment, capture_output=True, timeout=10)
        self.assertEqual(0, loaded.returncode, loaded.stdout)

    def test_journal_transport_beam_is_isolated(self):
        self.journal_transport_fixture()
        self.make("test-build")
        beam = "imboy_journal_transport.beam"
        support = self.root / ".erlang.mk/quality-test-ebin"
        self.assertEqual([support / beam], list(self.root.rglob(beam)))
        self.assertFalse(list(support.glob(".journal.*")))

    def test_batch_compilation_failure_does_not_seal_stamp(self):
        self.journal_transport_fixture()
        self.write("test/broken_tests.erl", "invalid Erlang\n")
        result = self.make("test-build", success=False)
        self.assertIn("Error", result.stdout)
        self.assertFalse((self.root / ".erlang.mk/imboy.last-testdir-build").exists())

    def test_retired_commands_and_unused_variables_are_absent(self):
        database = self.make("-np", "probe").stdout
        self.assertNotRegex(database, r"(?m)^(?:efmt|clean-beam|clear_beam):")
        self.assertNotRegex(database, r"(?m)^(?:APP_VERSION|DIALYZER_WARNINGS)\s*[:?+]?=")

    def test_proto_generation_preserves_native_format_and_propagates_failure(self):
        self.write("fixtures/gpb_compile.erl", '''-module(gpb_compile).
-export([file/2]).
file(Source, Options) ->
    case file:read_file(Source) of
        {ok, <<"invalid">>} -> {error, invalid_proto};
        {ok, _} ->
            Name = filename:basename(Source, ".proto"),
            ExpectedPackages = Name =:= "textguard",
            ExpectedPackages = lists:member(use_packages, Options),
            file:write_file("src/" ++ Name ++ "_pb.erl",
                ["%% -*- coding: utf-8 -*-\\n-module(", Name, "_pb).\\n",
                 "-export([value/0]).\\nvalue()->native.\\n"])
    end.
''')
        subprocess.run(["erlc", "-Werror", "-o", "fixtures", "fixtures/gpb_compile.erl"],
                       cwd=self.root, env=self.environment, check=True, capture_output=True)
        self.write("src/imboy.proto", "valid")
        self.write("src/textguard.proto", "valid")
        self.write("probe.mk", '''.PHONY: proto-probe
proto-probe:
	@$(call erlang,$(call compile_proto.erl,src/imboy.proto src/textguard.proto))
''')
        arguments = ("proto-probe", "ERL=erl -noshell -pa fixtures")
        self.make(*arguments)
        first = {}
        for name in ("imboy", "textguard"):
            output = self.root / "src" / (name + "_pb.erl")
            first[name] = output.read_bytes()
            self.assertTrue(first[name].startswith(b"%% @noformat\n%% -*- coding: utf-8 -*-\n"))
            self.assertIn(b"value()->native.", first[name])
        self.make(*arguments)
        for name, expected in first.items():
            self.assertEqual((self.root / "src" / (name + "_pb.erl")).read_bytes(), expected)
        self.write("src/textguard.proto", "invalid")
        result = self.make(*arguments, success=False)
        self.assertIn("invalid_proto", result.stdout)

    def test_erlang_default_and_command_line_override_preserve_vm_arguments(self):
        self.write("probe.mk", '''.PHONY: erlang-probe
erlang-probe:
	@$(call erlang,halt(0).,-pa fixtures)
''')
        default = self.make("--dry-run", "erlang-probe").stdout
        self.assertIn("erl -noinput -boot no_dot_erlang +P 32768 +Q 1024", default)
        self.assertNotIn("start_distribution false", default)
        executable = self.write("bin/erl-probe", r'''#!/bin/sh
printf '%s\0' "$@" > erlang.args
''')
        executable.chmod(0o755)
        self.make("erlang-probe", "ERL=bin/erl-probe +S 1:1")
        self.assertTrue((self.root / "erlang.args").exists(), "caller-selected ERL was not invoked")
        arguments = (self.root / "erlang.args").read_bytes().split(b"\0")[:-1]
        self.assertEqual(arguments[:4], [b"+S", b"1:1", b"-pa", b"fixtures"])
        self.assertIn(b"-eval", arguments)
        self.assertIn(b"halt(0).", arguments)

    def test_native_clean_preserves_dependency_beams(self):
        self.write("src/make_probe.erl", "-module(make_probe).\n")
        products = ("ebin/make_probe.beam", "test/make_probe_tests.beam",
                    ".erlang.mk/beam-cache/imboy/ebin-app/make_probe.beam")
        for name in products:
            self.write(name, "synthetic build product\n")
        dependency = self.write("deps/fixture/ebin/dependency.beam", "synthetic dependency\n")
        self.make("clean")
        for name in products:
            self.assertFalse((self.root / name).exists(), name)
        self.assertEqual(dependency.read_text(), "synthetic dependency\n")

    def test_quality_include_invalidates_native_build_stamps(self):
        self.write("src/make_probe.erl", "-module(make_probe).\n-export([value/0]).\nvalue() -> ok.\n")
        self.pure_tests()
        database = self.make("-np", "probe").stdout
        for stamp in ("last-makefile-change", "imboy.last-testdir-build"):
            with self.subTest(stamp=stamp):
                rule = next(line for line in database.splitlines()
                            if line.partition(":")[0].endswith(".erlang.mk/" + stamp))
                self.assertIn("include/quality.mk", rule)

    def test_eqwalize_all_preserves_tool_failures_and_diagnostics(self):
        executable = self.write("bin/elp", '''#!/bin/sh
printf '%s\\n' "$ELP_OUTPUT"
exit "$ELP_EXIT"
''')
        executable.chmod(0o755)
        for exit_code, output, success in ((0, "checked", True),
                                          (0, "error: invalid type", False),
                                          (7, "tool crashed", False)):
            with self.subTest(exit_code=exit_code, output=output):
                self.environment.update(ELP_EXIT=str(exit_code), ELP_OUTPUT=output)
                result = self.make("eqwalize-all", "ELP=bin/elp", success=success)
                self.assertIn(output, result.stdout)
                self.assertEqual((self.root / ".elp/eqwalize-all.log").read_text(), output + "\n")


if __name__ == "__main__":
    unittest.main()
