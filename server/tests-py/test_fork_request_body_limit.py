"""
Black-box tests for the fork's Request Body Size Limit feature.

The engine enforces a maximum request body size, from which admins are exempt on
the endpoints that take metadata and migrations. Configured via
HASURA_GRAPHQL_MAX_REQUEST_BODY_LENGTH.
"""

import http.client
import json
from urllib.parse import urlparse

import pytest
import requests


def graphql_raw(hge_ctx, body_str):
    """Send raw body bytes to the GraphQL endpoint."""
    headers = {
        "X-Hasura-Admin-Secret": hge_ctx.hge_key,
        "Content-Type": "application/json",
    }
    return requests.post(
        f"{hge_ctx.hge_url}/v1/graphql",
        data=body_str.encode("utf-8"),
        headers=headers,
    )


def graphql_chunked(hge_ctx, body_str, chunk_size=100):
    """Send the body with chunked encoding, without a Content-Length."""
    body = body_str.encode("utf-8")
    headers = {
        "X-Hasura-Admin-Secret": hge_ctx.hge_key,
        "Content-Type": "application/json",
    }
    return requests.post(
        f"{hge_ctx.hge_url}/v1/graphql",
        # `requests` uses chunked encoding for generators
        data=(body[i:i + chunk_size] for i in range(0, len(body), chunk_size)),
        headers=headers,
    )


# Endpoints that take metadata and migrations, with a request that has no effect
ADMIN_REQUESTS = [
    ("/v1/metadata", "get_inconsistent_metadata"),
    ("/v1/query", "get_inconsistent_metadata"),
    ("/v2/query", "bulk"),
]


def admin_request(request_type, size):
    """The JSON of a request to one of the endpoints above, of the given length."""
    body = json.dumps({"type": request_type, "args": [] if request_type == "bulk" else {}})
    return (body + " " * (size - len(body))).encode("utf-8")


def chunked(body, chunk_size=100):
    """`requests` uses chunked encoding for generators."""
    return (body[i:i + chunk_size] for i in range(0, len(body), chunk_size))


def post(hge_ctx, path, body, headers={}):
    return requests.post(
        hge_ctx.hge_url + path,
        data=body,
        headers={
            "X-Hasura-Admin-Secret": hge_ctx.hge_key,
            "Content-Type": "application/json",
            **headers,
        },
    )


# ---------------------------------------------------------------------------
# Tests with a custom low limit (1024 bytes)
# ---------------------------------------------------------------------------

@pytest.mark.admin_secret
@pytest.mark.usefixtures("per_class_tests_db_state")
@pytest.mark.hge_env("HASURA_GRAPHQL_MAX_REQUEST_BODY_LENGTH", "1024")
class TestRequestBodyLimitCustom:

    @classmethod
    def dir(cls):
        return "queries/fork/request_body_limit"

    def test_request_within_limit_succeeds(self, hge_ctx):
        small_query = json.dumps({"query": "{ fork_items { id } }"})
        assert len(small_query) < 1024
        resp = graphql_raw(hge_ctx, small_query)
        assert resp.status_code == 200, resp.text

    def test_request_exceeding_limit_rejected(self, hge_ctx):
        # Create a body larger than 1024 bytes using a padded variable
        padding = "x" * 2000
        big_body = json.dumps({
            "query": "query ($v: String) { fork_items { id } }",
            "variables": {"v": padding},
        })
        assert len(big_body) > 1024
        resp = graphql_raw(hge_ctx, big_body)
        assert resp.status_code == 400, f"Expected 400, got {resp.status_code}: {resp.text}"

    def test_chunked_request_within_limit_succeeds(self, hge_ctx):
        query = json.dumps({"query": "{ fork_items { id } }"})
        body = query + " " * (1024 - len(query))
        resp = graphql_chunked(hge_ctx, body)
        assert resp.status_code == 200, resp.text
        assert "data" in resp.json(), resp.text

    def test_chunked_request_exceeding_limit_rejected(self, hge_ctx):
        query = json.dumps({"query": "{ fork_items { id } }"})
        body = query + " " * (1025 - len(query))
        resp = graphql_chunked(hge_ctx, body)
        assert resp.status_code == 400, f"Expected 400, got {resp.status_code}: {resp.text}"

    @pytest.mark.parametrize("encode", [bytes, chunked])
    @pytest.mark.parametrize("path, request_type", ADMIN_REQUESTS)
    def test_admin_endpoints_exempt_for_admins(self, hge_ctx, path, request_type, encode):
        resp = post(hge_ctx, path, encode(admin_request(request_type, 100 * 1024)))
        assert resp.status_code == 200, resp.text

    @pytest.mark.parametrize("encode", [bytes, chunked])
    @pytest.mark.parametrize("path, request_type", ADMIN_REQUESTS)
    def test_admin_endpoints_limited_for_other_roles(self, hge_ctx, path, request_type, encode):
        body = encode(admin_request(request_type, 1025))
        resp = post(hge_ctx, path, body, headers={"X-Hasura-Role": "user"})
        assert (resp.status_code, resp.content) == (400, b"")

    @pytest.mark.parametrize("path, request_type", ADMIN_REQUESTS)
    def test_admin_endpoints_authenticate_before_reading_the_body(self, hge_ctx, path, request_type):
        """The server answers without waiting for a body that never arrives."""
        url = urlparse(hge_ctx.hge_url)
        connection = http.client.HTTPConnection(url.hostname, url.port, timeout=10)
        connection.putrequest("POST", path)
        connection.putheader("Content-Length", "100")
        connection.putheader("X-Hasura-Admin-Secret", "wrong")
        connection.endheaders()
        assert connection.getresponse().status == 401
        connection.close()

    @pytest.mark.parametrize("path", ["/v1/relay", "/api/rest/unknown", "/unknown"])
    def test_other_endpoints_enforced(self, hge_ctx, path):
        resp = post(hge_ctx, path, b" " * 1025)
        assert (resp.status_code, resp.content) == (400, b"")

    def test_v1_graphql_enforced(self, hge_ctx):
        # Explicitly verify the /v1/graphql endpoint enforces the limit
        padding = "x" * 2000
        big_body = json.dumps({
            "query": "{ fork_items { id } }",
            "variables": {"pad": padding},
        })
        resp = graphql_raw(hge_ctx, big_body)
        assert resp.status_code == 400, f"Expected 400, got {resp.status_code}: {resp.text}"


# ---------------------------------------------------------------------------
# Tests with the default limit (50 KiB)
# ---------------------------------------------------------------------------

@pytest.mark.admin_secret
@pytest.mark.usefixtures("per_class_tests_db_state")
class TestRequestBodyLimitDefault:

    @classmethod
    def dir(cls):
        return "queries/fork/request_body_limit"

    def test_default_limit_rejects_large_body(self, hge_ctx):
        # Default is 50 KiB = 51200 bytes
        padding = "x" * 60000
        big_body = json.dumps({
            "query": "{ fork_items { id } }",
            "variables": {"pad": padding},
        })
        assert len(big_body) > 51200
        resp = graphql_raw(hge_ctx, big_body)
        assert resp.status_code == 400, f"Expected 400, got {resp.status_code}: {resp.text}"
