#!/usr/bin/env python3
"""Prove real Linux UID write isolation on this root-owned GitHub runner."""
import json
import os
from pathlib import Path
import pwd
import stat
import sys

def main():
    if os.geteuid() != 0:
        raise SystemExit("UID preflight must run as root")
    if len(sys.argv) != 3:
        raise SystemExit("usage: native-eunit-uid-preflight.py PRIVATE_DIR OUTPUT_JSON")

    private_arg = Path(sys.argv[1])
    if private_arg.is_symlink():
        raise SystemExit("private directory must not be a symlink")
    private = private_arg.resolve(strict=True)
    output = Path(sys.argv[2]).resolve()
    if not private.is_dir():
        raise SystemExit("private directory must be a real directory")
    runner_uid = int(os.environ.get("SUDO_UID", "-1"))
    if runner_uid <= 0 or os.stat(private).st_uid != runner_uid:
        raise SystemExit("private directory must belong to the invoking runner user")

    writer = pwd.getpwnam("nobody")
    if writer.pw_uid <= 0 or writer.pw_uid == os.geteuid():
        raise SystemExit("no distinct unprivileged writer identity available")

    probe = private / "uid-permission-probe"
    probe.mkdir(mode=0o700)
    os.chmod(probe, 0o700)  # nosemgrep:python.lang.security.audit.insecure-file-permissions.insecure-file-permissions — mode set deliberately for the uid-preflight probe contract
    before = os.stat(probe, follow_symlinks=False)
    if before.st_uid != 0 or stat.S_IMODE(before.st_mode) != 0o700:
        raise SystemExit("probe directory ownership/mode invariant failed")

    root_file = probe / "root-write.txt"
    root_file.write_text("root-write-ok\n", encoding="ascii")
    if root_file.read_text(encoding="ascii") != "root-write-ok\n":
        raise SystemExit("root write/read control failed")

    target = probe / "nobody-must-not-write.txt"
    pid = os.fork()
    if pid == 0:
        try:
            os.setgroups([])
            os.setgid(writer.pw_gid)
            os.setuid(writer.pw_uid)
            fd = os.open(target, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
            os.close(fd)
            os._exit(10)  # Unexpected write success.
        except PermissionError as exc:
            os._exit(13 if exc.errno == 13 else 11)
        except BaseException:
            os._exit(12)

    _, status = os.waitpid(pid, 0)
    writer_exit = os.waitstatus_to_exitcode(status)
    if writer_exit != 13 or target.exists():
        raise SystemExit("unprivileged write was not denied with EACCES")

    after = os.stat(probe, follow_symlinks=False)
    result = {
        "probe": "root_owned_mode_0700_directory",
        "owner_uid": before.st_uid,
        "owner_gid": before.st_gid,
        "directory_mode": stat.S_IMODE(before.st_mode),
        "writer_uid": writer.pw_uid,
        "writer_gid": writer.pw_gid,
        "unprivileged_writer_exit": writer_exit,
        "denial_errno": "EACCES",
        "root_write_verified": True,
        "unprivileged_file_created": target.exists(),
        "ownership_unchanged": after.st_uid == before.st_uid and after.st_gid == before.st_gid,
    }
    if not result["ownership_unchanged"] or result["unprivileged_file_created"]:
        raise SystemExit("UID preflight postcondition failed")
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(json.dumps(result, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(result, sort_keys=True))

if __name__ == "__main__":
    main()
