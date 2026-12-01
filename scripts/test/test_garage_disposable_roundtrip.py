"""P2-03 (live, disposable): Garage PUT/GET/HEAD/Range round-trip.

Starts a BRAND-NEW single-node Garage container (unique name, random loopback
ports, dedicated bucket, host-temp data dir) and exercises SigV4 requests with
Python stdlib only. The instance is destroyed in `finally`; nothing outside the
temp dir is written. It never touches any pre-existing Garage instance/bucket.

Blocked honestly as SKIP when docker or the pinned local image is missing
(no pulls in this environment).
"""

import hashlib
import hmac
import os
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import time
import unittest
import uuid
from datetime import datetime, timezone
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GARAGE_IMAGE = "dxflrs/garage:v2.4.1"
ACCESS_KEY = "GK" + uuid.uuid4().hex[:28]
SECRET_KEY = uuid.uuid4().hex * 2
REGION = "garage"


def docker(*args, check=True, timeout=60):
    return subprocess.run(["docker", *args], text=True, capture_output=True,
                          check=check, timeout=timeout)


def sigv4_headers(method, host_header, path, payload=b""):
    now = datetime.now(timezone.utc)
    date, timestamp = now.strftime("%Y%m%d"), now.strftime("%Y%m%dT%H%M%SZ")
    digest = hashlib.sha256(payload).hexdigest()
    headers = {"x-amz-content-sha256": digest, "x-amz-date": timestamp}
    # Garage enforces the Host header being part of the signed header set.
    signed = "host;x-amz-content-sha256;x-amz-date"
    canonical = "\n".join([method, path, "",
                           f"host:{host_header}\nx-amz-content-sha256:{digest}\nx-amz-date:{timestamp}\n",
                           signed, digest])
    scope = f"{date}/{REGION}/s3/aws4_request"
    to_sign = "\n".join(["AWS4-HMAC-SHA256", timestamp, scope,
                         hashlib.sha256(canonical.encode()).hexdigest()])
    key = ("AWS4" + SECRET_KEY).encode()
    for part in (date, REGION, "s3", "aws4_request"):
        key = hmac.new(key, part.encode(), hashlib.sha256).digest()
    signature = hmac.new(key, to_sign.encode(), hashlib.sha256).hexdigest()
    headers["Authorization"] = (f"AWS4-HMAC-SHA256 Credential={ACCESS_KEY}/{scope}, "
                                f"SignedHeaders={signed}, Signature={signature}")
    return headers


def request(method, host, port, path, payload=b"", headers=None, timeout=15):
    import http.client
    connection = http.client.HTTPConnection(host, port, timeout=timeout)
    try:
        connection.request(method, path, body=payload, headers=headers or {})
        response = connection.getresponse()
        body = response.read()
        return response.status, dict(response.getheaders()), body
    finally:
        connection.close()


@unittest.skipUnless(shutil.which("docker"), "docker unavailable (BLOCKED-ENV)")
class GarageDisposableRoundtripTests(unittest.TestCase):
    container = None
    tmp = None

    @classmethod
    def setUpClass(cls):
        image_present = subprocess.run(
            ["docker", "image", "inspect", GARAGE_IMAGE],
            capture_output=True, timeout=30).returncode == 0
        if not image_present:
            raise unittest.SkipTest(
                f"{GARAGE_IMAGE} not in local image store; pull forbidden (BLOCKED-ENV)")
        # dir="/tmp": empirically required on macOS Docker Desktop — bind
        # mounts from the default TMPDIR (/var/folders/...) fail and the
        # container exits instantly; /tmp is in the default file-sharing set.
        cls.tmp = tempfile.TemporaryDirectory(prefix="v2gate_a1_garage_", dir="/tmp")
        data_dir = Path(cls.tmp.name) / "data"
        data_dir.mkdir()
        (data_dir / "meta").mkdir()
        (data_dir / "data").mkdir()
        config = Path(cls.tmp.name) / "garage.toml"
        config.write_text(
            f'metadata_dir = "/var/lib/garage/meta"\n'
            f'data_dir = "/var/lib/garage/data"\n'
            f'db_engine = "lmdb"\nreplication_factor = 1\n'
            f'rpc_bind_addr = "[::]:3901"\nrpc_secret = "{uuid.uuid4().hex * 2}"\n'
            f'[s3_api]\ns3_region = "{REGION}"\napi_bind_addr = "[::]:3900"\n'
            f'[admin]\napi_bind_addr = "[::]:3903"\n')
        cls.container = f"v2gate_a1_garage_{uuid.uuid4().hex[:8]}"
        docker("run", "-d", "--rm",
               "--name", cls.container,
               "-v", f"{data_dir}:/var/lib/garage",
               "-v", f"{config}:/etc/garage.toml:ro",
               "-p", "127.0.0.1::3900",
               "-e", f"GARAGE_DEFAULT_ACCESS_KEY={ACCESS_KEY}",
               "-e", f"GARAGE_DEFAULT_SECRET_KEY={SECRET_KEY}",
               "-e", "GARAGE_DEFAULT_BUCKET=probe-bucket",
               GARAGE_IMAGE,
               "/garage", "server", "--single-node", "--default-bucket",
               timeout=120)
        mapping = docker("port", cls.container, "3900/tcp").stdout.strip()
        cls.port = int(re.search(r"127\.0\.0\.1:(\d+)", mapping).group(1))
        deadline = time.time() + 60
        while time.time() < deadline:
            try:
                status, _, _ = request("GET", "127.0.0.1", cls.port, f"/{ACCESS_KEY}/probe")
                if status in (200, 403, 404):
                    break
            except OSError:
                pass
            time.sleep(1)
        else:
            raise RuntimeError("disposable garage did not become reachable in 60s")

    @classmethod
    def tearDownClass(cls):
        if cls.container:
            subprocess.run(["docker", "rm", "-f", cls.container],
                           capture_output=True, timeout=30)
        if cls.tmp:
            cls.tmp.cleanup()

    def test_put_get_head_range_and_auth_failures(self):
        host, port = "127.0.0.1", self.port
        # http.client sends Host as host:port (non-80); SignV4 must match it exactly.
        host_header = f"{host}:{port}"
        key_path = "/probe-bucket/p2%2003/obj.bin"
        payload = b"imboy-disposable-garage-p2-03-payload-0123456789"
        put = request("PUT", host, port, key_path, payload,
                      sigv4_headers("PUT", host_header, key_path, payload))
        self.assertEqual(put[0], 200, (put[0], put[1], put[2][:400]))
        got = request("GET", host, port, key_path, b"", sigv4_headers("GET", host_header, key_path))
        self.assertEqual(got[0], 200)
        self.assertEqual(got[2], payload)
        head = request("HEAD", host, port, key_path, b"", sigv4_headers("HEAD", host_header, key_path))
        self.assertEqual(head[0], 200)
        # Header lookup is case-insensitive (Garage emits lowercase headers).
        head_values = {k.lower(): v for k, v in head[1].items()}
        self.assertEqual(head_values.get("content-length"), str(len(payload)))
        ranged = dict(sigv4_headers("GET", host_header, key_path),
                      **{"Range": "bytes=0-3"})
        part = request("GET", host, port, key_path, b"", ranged)
        self.assertEqual(part[0], 206)
        self.assertEqual(part[2], payload[:4])
        part_values = {k.lower(): v for k, v in part[1].items()}
        self.assertEqual(part_values.get("content-range"), f"bytes 0-3/{len(payload)}")
        bad_range = dict(sigv4_headers("GET", host_header, key_path),
                         **{"Range": f"bytes={len(payload) + 10}-"})
        invalid = request("GET", host, port, key_path, b"", bad_range)
        self.assertEqual(invalid[0], 416, invalid[:2])
        tampered = sigv4_headers("GET", host_header, key_path)
        tampered["Authorization"] = tampered["Authorization"][:-4] + "0000"
        wrong_sig = request("GET", host, port, key_path, b"", tampered)
        self.assertEqual(wrong_sig[0], 403, wrong_sig[:2])
        unsigned = request("GET", host, port, key_path)
        self.assertEqual(unsigned[0], 403, unsigned[:2])


if __name__ == "__main__":
    unittest.main(verbosity=2)
