"""P2-03 (static): nginx-layer CORS configuration matches the S3 direct-upload
browser contract.

Checked-in expected list (nginx lane). The backend signer (src/lib/elib_oss.erl)
is src-domain (A5 lane); facts used here as of 2026-12-01:
  * server-side signing adds `x-amz-date` and `x-amz-content-sha256` headers
    (elib_oss.erl:539-540, UNSIGNED-PAYLOAD);
  * browser direct upload (presigned PUT) requires `content-type` and
    `x-amz-checksum-sha256` request headers (V3 direct-upload contract; also the
    header set exercised by test_dev_compose.gateway_object_roundtrip).
TODO(A5/协调者): if the signer's required browser header set changes, update
EXPECTED_* below together with the nginx templates in the same change.
"""

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]

S3_UPLOAD_METHODS = "GET, HEAD, PUT, OPTIONS"
S3_UPLOAD_HEADERS = re.compile(r"content-type,\s*x-amz-checksum-sha256", re.IGNORECASE)
WEBSITE_METHODS = "GET, HEAD, OPTIONS"
EXPOSE_HEADERS = re.compile(r"ETag,\s*Content-Range,\s*Accept-Ranges,\s*Content-Length")

# (file, marker line that starts the /s3/ or website location block)
S3_PROXY_SITES = [
    ROOT / "deploy/nginx/dev.conf.template",
    ROOT / "deploy/nginx/templates/imboy.conf.template",
    ROOT / "deploy/nginx/prod-vhosts/s3.imboy.pub.conf",
]
WEBSITE_SITES = [
    ROOT / "deploy/nginx/dev.conf.template",
]


def block_after(text, marker, lines=30):
    idx = text.find(marker)
    assert idx >= 0, f"marker not found: {marker}"
    return text[idx:idx + lines * 120]


def proxy_site_block(path):
    text = path.read_text()
    markers = ["location ^~ /s3/ {", "location /s3/ {", "location /s3 {"]
    for marker in markers:
        if marker in text:
            return block_after(text, marker)
    if path.name == "s3.imboy.pub.conf":
        # Dedicated S3 vhost: the whole site is the S3 API; the *second*
        # `location / {` block (after the ACME/301 redirects) is the API block.
        blocks = [m.start() for m in re.finditer(r"location / \{", text)]
        if len(blocks) >= 2:
            return text[blocks[-1]:blocks[-1] + 3600]
    raise AssertionError(f"no /s3 location block in {path}")


class S3CorsStaticTests(unittest.TestCase):
    def test_s3_proxy_sites_declare_upload_cors(self):
        for path in S3_PROXY_SITES:
            with self.subTest(file=str(path.relative_to(ROOT))):
                block = proxy_site_block(path)
                self.assertIn("Access-Control-Allow-Methods", block, path)
                self.assertIn(S3_UPLOAD_METHODS, block, path)
                self.assertIsNotNone(S3_UPLOAD_HEADERS.search(block),
                                     f"{path}: Allow-Headers must cover content-type + x-amz-checksum-sha256")
                # Single-origin guarantee: upstream CORS headers are stripped
                # before nginx adds its own (no double ACAO).
                self.assertIn("proxy_hide_header Access-Control-Allow-Origin", block, path)
                self.assertIn("add_header Access-Control-Allow-Origin", block, path)
                # OPTIONS preflight is terminated at nginx.
                self.assertIn("OPTIONS", block, path)

    def test_s3_proxy_expose_headers_cover_range_contract(self):
        for path in (ROOT / "deploy/nginx/templates/imboy.conf.template",
                     ROOT / "deploy/nginx/dev.conf.template",
                     ROOT / "deploy/nginx/prod-vhosts/s3.imboy.pub.conf"):
            text = path.read_text()
            match = re.search(r"add_header Access-Control-Expose-Headers ['\"]([^'\"]+)['\"]", text)
            self.assertIsNotNone(match, path)
            self.assertRegex(match.group(1), EXPOSE_HEADERS.pattern, path)

    def test_public_website_allows_only_reads(self):
        text = (ROOT / "deploy/nginx/dev.conf.template").read_text()
        block = block_after(text, f"server_name ${{FILES_DOMAIN}};", lines=40)
        self.assertIn(WEBSITE_METHODS, block)
        self.assertNotIn("PUT", re.sub(r"GET, HEAD, OPTIONS", "", block),
                         "website vhost must not advertise PUT")

    def test_signed_query_not_logged(self):
        # SigV4 auth travels in the Authorization header or X-Amz-* query args;
        # the /s3/ access log format must not include the query string.
        for path in (ROOT / "deploy/nginx/templates/imboy.conf.template",
                     ROOT / "deploy/nginx/dev.conf.template"):
            text = path.read_text()
            self.assertIn("s3_nosig", text, f"{path}: /s3/ must use the s3_nosig log format")
            match = re.search(r"log_format\s+s3_nosig\s+([^;]+);", text, re.DOTALL)
            if match:
                self.assertNotIn("$args", match.group(1).replace("$query_string", "$args"),
                                 f"{path}: s3_nosig must not log query args")
                self.assertNotIn("$query_string", match.group(1),
                                 f"{path}: s3_nosig must not log query_string")

    def test_s3_proxy_disables_cache_head_conversion(self):
        # nginx's proxy_cache (inherited from http-level proxy.conf on some hosts)
        # defaults proxy_cache_convert_head to on, converting an upstream HEAD to
        # GET on a cache miss (ngx_http_upstream.c:853). SigV4 presigned URLs bind
        # the HTTP method, so Garage returns 403 Invalid signature and direct-v1
        # finalize quarantines the object as UNKNOWN_QUARANTINED.
        for path in S3_PROXY_SITES:
            with self.subTest(file=str(path.relative_to(ROOT))):
                block = proxy_site_block(path)
                self.assertIn("proxy_cache off;", block,
                              f"{path}: S3 proxy location must disable inherited proxy_cache")
                self.assertIn("proxy_cache_convert_head off;", block,
                              f"{path}: S3 proxy location must disable HEAD->GET cache conversion")

    def test_signer_header_facts_unchecked_placeholder(self):
        # Placeholder contract check: the src signer adds these two headers
        # server-side (elib_oss.erl). This only pins our recorded facts; the
        # authoritative alignment test belongs to the src lane (A5).
        signer = (ROOT / "src/lib/elib_oss.erl").read_text()
        self.assertIn('"x-amz-date"', signer)
        self.assertIn('"x-amz-content-sha256"', signer)


if __name__ == "__main__":
    unittest.main(verbosity=2)
