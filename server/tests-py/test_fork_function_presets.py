"""
Black-box tests for presets of tracked function arguments.

A function permission can preset arguments with the "set" key. The role can't
see those arguments, and the engine provides their values.
"""

import pytest
import requests

TENANT = {"X-Hasura-Tenant-Id": "2"}

TENANT_PRESET = {"tenant_id": "X-Hasura-Tenant-Id"}


def metadata_api(hge_ctx, type_, args, *, expect_ok=True):
    resp = requests.post(
        f"{hge_ctx.hge_url}/v1/metadata",
        json={"type": type_, "args": args},
        headers={"X-Hasura-Admin-Secret": hge_ctx.hge_key},
    )
    if expect_ok:
        assert resp.status_code == 200, f"{type_} failed: {resp.text}"
    return resp


def graphql(hge_ctx, query, role=None, session=None, endpoint="v1/graphql", variables=None):
    headers = {"X-Hasura-Admin-Secret": hge_ctx.hge_key, **(session or {})}
    if role:
        headers["X-Hasura-Role"] = role
    resp = requests.post(
        f"{hge_ctx.hge_url}/{endpoint}",
        json={"query": query, "variables": variables},
        headers=headers,
    )
    assert resp.status_code == 200, resp.text
    return resp.json()


def error_message(result):
    assert "errors" in result, f"expected an error, got {result}"
    return result["errors"][0]["message"]


def item_ids(result, field):
    assert "data" in result, result
    return [item["id"] for item in result["data"][field]]


def arg_names(hge_ctx, role, type_name):
    result = graphql(
        hge_ctx,
        f'{{ __type(name: "{type_name}") {{ inputFields {{ name }} }} }}',
        role=role,
    )
    type_ = result["data"]["__type"]
    return type_ and sorted(field["name"] for field in type_["inputFields"])


def create_permission(hge_ctx, function, role, set_=None, **kwargs):
    args = {"function": function, "role": role}
    if set_ is not None:
        args["set"] = set_
    return metadata_api(hge_ctx, "pg_create_function_permission", args, **kwargs)


def add_inherited_role(hge_ctx, role, parents):
    metadata_api(hge_ctx, "add_inherited_role", {"role_name": role, "role_set": parents})


@pytest.fixture
def functions(per_method_tests_db_state, hge_ctx):
    """Track the functions, and let some roles select the table they return."""
    yield from track_functions(hge_ctx)


def track_functions(hge_ctx):
    metadata_api(hge_ctx, "pg_track_function", {"function": "fork_search_items"})
    metadata_api(hge_ctx, "pg_track_function", {"function": "fork_list_items"})
    metadata_api(
        hge_ctx,
        "pg_track_function",
        {
            "function": "fork_items_of_tenants",
            "configuration": {"session_argument": "hasura_session"},
        },
    )
    metadata_api(hge_ctx, "pg_track_function", {"function": "fork_rename_item"})
    for role in ["user", "support", "other"]:
        metadata_api(
            hge_ctx,
            "pg_create_select_permission",
            {
                "table": "fork_items",
                "role": role,
                "permission": {
                    "columns": "*",
                    "filter": {},
                    "allow_aggregations": True,
                },
            },
        )
    yield
    inherited_roles = metadata_api(hge_ctx, "export_metadata", {}).json().get("inherited_roles", [])
    for inherited_role in sorted(inherited_roles, key=lambda r: r["role_name"], reverse=True):
        metadata_api(hge_ctx, "drop_inherited_role", {"role_name": inherited_role["role_name"]})


class FunctionPresets:
    """Tests that must pass whether or not function permissions are inferred"""

    @classmethod
    def dir(cls):
        return "queries/fork/function_presets"

    def test_session_variable(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        query = '{ fork_search_items(args: {keyword: "red"}) { id } }'

        assert item_ids(graphql(hge_ctx, query, "user", TENANT), "fork_search_items") == [3]
        assert item_ids(
            graphql(hge_ctx, query, "user", {"X-Hasura-Tenant-Id": "1"}), "fork_search_items"
        ) == [1, 2]

    def test_missing_session_variable(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        result = graphql(hge_ctx, '{ fork_search_items(args: {keyword: "red"}) { id } }', "user")
        assert "missing session variable" in error_message(result)

    def test_static_value(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", {"tenant_id": 2, "keyword": "green"})
        # every argument is preset: there is no "args" argument
        result = graphql(hge_ctx, "{ fork_search_items { id } }", "user")
        assert item_ids(result, "fork_search_items") == [4]
        assert arg_names(hge_ctx, "user", "fork_search_items_args") is None

    def test_preset_argument_is_hidden(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        assert arg_names(hge_ctx, "user", "fork_search_items_args") == ["keyword"]
        assert arg_names(hge_ctx, None, "fork_search_items_args") == ["keyword", "tenant_id"]

        query = '{ fork_search_items(args: {keyword: "red", tenant_id: 1}) { id } }'
        assert "'tenant_id' not found" in error_message(graphql(hge_ctx, query, "user", TENANT))
        # and it can't be passed using variables either
        query = "query ($args: fork_search_items_args!) { fork_search_items(args: $args) { id } }"
        result = graphql(
            hge_ctx, query, "user", TENANT, variables={"args": {"keyword": "red", "tenant_id": 1}}
        )
        assert "'tenant_id' not found" in error_message(result)

    def test_presets_are_per_role(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        create_permission(hge_ctx, "fork_search_items", "support")
        query = '{ fork_search_items(args: {keyword: "red", tenant_id: 1}) { id } }'
        for role in ["support", None]:
            assert item_ids(graphql(hge_ctx, query, role, TENANT), "fork_search_items") == [1, 2]

    @pytest.mark.parametrize("args", ["", "(args: {})", "(args: {min_id: 0})"])
    def test_arguments_with_defaults(self, hge_ctx, functions, args):
        """The preset must be used, not the SQL default, whichever way arguments are omitted"""
        create_permission(hge_ctx, "fork_list_items", "user", TENANT_PRESET)
        result = graphql(hge_ctx, f"{{ fork_list_items{args} {{ id }} }}", "user", TENANT)
        assert item_ids(result, "fork_list_items") == [3, 4]

    def test_null_args_do_not_skip_presets(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_list_items", "user", TENANT_PRESET)
        result = graphql(hge_ctx, "{ fork_list_items(args: null) { id } }", "user", TENANT)
        assert "errors" in result or item_ids(result, "fork_list_items") == [3, 4]

    def test_array_with_session_argument(self, hge_ctx, functions):
        create_permission(
            hge_ctx, "fork_items_of_tenants", "user", {"tenant_ids": "X-Hasura-Tenant-Ids"}
        )
        result = graphql(
            hge_ctx,
            "{ fork_items_of_tenants { id name } }",
            "user",
            {"X-Hasura-Tenant-Ids": "{2,3}"},
        )
        assert result["data"]["fork_items_of_tenants"] == [
            {"id": 3, "name": "user"},
            {"id": 4, "name": "user"},
        ]

    def test_aggregate(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        query = '{ fork_search_items_aggregate(args: {keyword: "red"}) { aggregate { count } } }'
        result = graphql(hge_ctx, query, "user", TENANT)
        assert result["data"]["fork_search_items_aggregate"]["aggregate"]["count"] == 1

    def test_relay(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        query = '{ fork_search_items_connection(args: {keyword: "red"}) { edges { node { name } } } }'
        result = graphql(hge_ctx, query, "user", TENANT, endpoint="v1beta1/relay")
        edges = result["data"]["fork_search_items_connection"]["edges"]
        assert [edge["node"]["name"] for edge in edges] == ["red plum"]

    def test_subscription(self, hge_ctx, functions, ws_client):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        headers = {"X-Hasura-Admin-Secret": hge_ctx.hge_key, "X-Hasura-Role": "user", **TENANT}
        ws_client.init(headers)
        query = 'subscription { fork_search_items(args: {keyword: "red"}) { id } }'
        responses = ws_client.send_query({"query": query}, query_id="presets", timeout=15)
        event = next(responses)
        assert event["type"] == "data", event
        assert item_ids(event["payload"], "fork_search_items") == [3]
        ws_client.stop("presets")

    def test_mutation(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_rename_item", "user", TENANT_PRESET)

        def rename(item_id):
            query = f'mutation {{ fork_rename_item(args: {{item_id: {item_id}, new_name: "x"}}) {{ id }} }}'
            return item_ids(graphql(hge_ctx, query, "user", TENANT), "fork_rename_item")

        assert rename(3) == [3]
        assert rename(1) == []  # belongs to another tenant

    def test_metadata_roundtrip(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        create_permission(hge_ctx, "fork_search_items", "support")
        metadata = metadata_api(hge_ctx, "export_metadata", {}).json()

        def permissions(metadata):
            [function] = [
                f
                for source in metadata["sources"]
                for f in source.get("functions", [])
                if f["function"]["name"] == "fork_search_items"
            ]
            return sorted(function["permissions"], key=lambda p: p["role"])

        expected = [{"role": "support"}, {"role": "user", "set": TENANT_PRESET}]
        assert permissions(metadata) == expected
        metadata_api(hge_ctx, "replace_metadata", metadata)
        assert permissions(metadata_api(hge_ctx, "export_metadata", {}).json()) == expected
        assert arg_names(hge_ctx, "user", "fork_search_items_args") == ["keyword"]

    @pytest.mark.parametrize(
        "function, preset, message",
        [
            ("fork_search_items", {"tenant": 1}, "the function has no argument with that name"),
            ("fork_search_items", {"tenant_id": {"a": 1}}, "in the preset of argument"),
            ("fork_items_of_tenants", {"hasura_session": {}}, "it is the session argument"),
        ],
    )
    def test_invalid_presets(self, hge_ctx, functions, function, preset, message):
        resp = create_permission(hge_ctx, function, "user", preset, expect_ok=False)
        assert resp.status_code == 400, resp.text
        assert message in resp.text

    def test_invalid_preset_does_not_expose_function(self, hge_ctx, functions):
        """Metadata can be replaced allowing inconsistencies: the function must not be accessible"""
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        metadata = metadata_api(hge_ctx, "export_metadata", {}).json()
        for source in metadata["sources"]:
            for function in source.get("functions", []):
                for permission in function.get("permissions", []):
                    permission["set"] = {"tenant": "X-Hasura-Tenant-Id"}
        metadata_api(
            hge_ctx,
            "replace_metadata",
            {"allow_inconsistent_metadata": True, "metadata": metadata},
        )
        query = '{ fork_search_items(args: {keyword: "red", tenant_id: 1}) { id } }'
        assert "'fork_search_items' not found" in error_message(graphql(hge_ctx, query, "user", TENANT))

    @pytest.mark.parametrize(
        "permissions, message",
        [
            (
                [{"role": "user", "set": TENANT_PRESET}, {"role": "user"}],
                "multiple permissions with different argument presets",
            ),
            (
                [{"role": "user"}, {"role": "user", "set": TENANT_PRESET}],
                "multiple permissions with different argument presets",
            ),
            (
                [{"role": "admin", "set": TENANT_PRESET}],
                "cannot preset function arguments for the admin role",
            ),
        ],
    )
    def test_ambiguous_permissions_are_rejected(self, hge_ctx, functions, permissions, message):
        metadata = self.metadata_with_permissions(hge_ctx, permissions)
        resp = metadata_api(hge_ctx, "replace_metadata", metadata, expect_ok=False)
        assert resp.status_code == 400, resp.text
        assert message in resp.text

        # If inconsistencies are allowed, the function must not be accessible
        metadata_api(
            hge_ctx,
            "replace_metadata",
            {"allow_inconsistent_metadata": True, "metadata": metadata},
        )
        query = '{ fork_search_items(args: {keyword: "red", tenant_id: 1}) { id } }'
        assert "'fork_search_items' not found" in error_message(graphql(hge_ctx, query, "user", TENANT))

    def test_harmless_permissions_are_accepted(self, hge_ctx, functions):
        """Identical entries and admin entries without presets were always accepted"""
        user = {"role": "user", "set": TENANT_PRESET}
        metadata = self.metadata_with_permissions(hge_ctx, [user, user, {"role": "admin"}])
        metadata_api(hge_ctx, "replace_metadata", metadata)
        assert arg_names(hge_ctx, "user", "fork_search_items_args") == ["keyword"]
        assert arg_names(hge_ctx, None, "fork_search_items_args") == ["keyword", "tenant_id"]

    @staticmethod
    def metadata_with_permissions(hge_ctx, permissions):
        metadata = metadata_api(hge_ctx, "export_metadata", {}).json()
        for source in metadata["sources"]:
            for function in source.get("functions", []):
                if function["function"]["name"] == "fork_search_items":
                    function["permissions"] = permissions
        return metadata

    def test_inherited_role_gets_presets(self, hge_ctx, functions):
        # "other" has no function permission, so doesn't affect the presets
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        create_permission(hge_ctx, "fork_search_items", "support", {"tenant_id": "x-hasura-tenant-id"})
        add_inherited_role(hge_ctx, "inherited", ["user", "support", "other"])

        assert arg_names(hge_ctx, "inherited", "fork_search_items_args") == ["keyword"]
        query = '{ fork_search_items(args: {keyword: "red"}) { id } }'
        assert item_ids(graphql(hge_ctx, query, "inherited", TENANT), "fork_search_items") == [3]

    def test_inherited_role_with_conflicting_presets(self, hge_ctx, functions):
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        create_permission(hge_ctx, "fork_search_items", "support")
        add_inherited_role(hge_ctx, "inherited", ["user", "support"])
        add_inherited_role(hge_ctx, "nested", ["inherited"])

        for role in ["inherited", "nested"]:
            for args in ['{keyword: "red"}', '{keyword: "red", tenant_id: 1}']:
                query = f"{{ fork_search_items(args: {args}) {{ id }} }}"
                message = error_message(graphql(hge_ctx, query, role, TENANT))
                assert "'fork_search_items' not found" in message

        inconsistencies = metadata_api(hge_ctx, "get_inconsistent_metadata", {}).json()
        assert {
            "function": "fork_search_items",
            "source": "default",
        } in [obj.get("entity") for obj in inconsistencies["inconsistent_objects"]]

        # An explicit permission solves the conflict
        create_permission(hge_ctx, "fork_search_items", "inherited", TENANT_PRESET)
        query = '{ fork_search_items(args: {keyword: "red"}) { id } }'
        for role in ["inherited", "nested"]:
            assert item_ids(graphql(hge_ctx, query, role, TENANT), "fork_search_items") == [3]
        assert metadata_api(hge_ctx, "get_inconsistent_metadata", {}).json()["is_consistent"]


    def test_inherited_role_overrides_presets_of_single_parent(self, hge_ctx, functions):
        """Roles with a single parent share parsers with it, which must not include presets"""
        create_permission(hge_ctx, "fork_search_items", "user", TENANT_PRESET)
        add_inherited_role(hge_ctx, "inherited", ["user"])
        create_permission(hge_ctx, "fork_search_items", "inherited", {"keyword": "green"})

        assert arg_names(hge_ctx, "user", "fork_search_items_args") == ["keyword"]
        assert arg_names(hge_ctx, "inherited", "fork_search_items_args") == ["tenant_id"]
        query = "{ fork_search_items(args: {tenant_id: 2}) { id } }"
        assert item_ids(graphql(hge_ctx, query, "inherited", TENANT), "fork_search_items") == [4]


@pytest.mark.admin_secret
class TestFunctionPresetsInferredPermissions(FunctionPresets):
    pass


@pytest.mark.admin_secret
@pytest.mark.hge_env("HASURA_GRAPHQL_INFER_FUNCTION_PERMISSIONS", "false")
class TestFunctionPresetsExplicitPermissions(FunctionPresets):
    pass


@pytest.mark.admin_secret
class TestOmittedArgs:
    """The session argument is passed even if the "args" object is omitted"""

    @classmethod
    def dir(cls):
        return "queries/fork/function_presets"

    def test_session_argument(self, per_method_tests_db_state, hge_ctx):
        sql = """
          CREATE FUNCTION fork_session_items(hasura_session JSON, min_id INTEGER DEFAULT 0)
          RETURNS SETOF fork_items AS $$
            SELECT * FROM fork_items i
            WHERE i.id >= $2 AND i.tenant_id = ($1->>'x-hasura-tenant-id')::INTEGER
            ORDER BY i.id;
          $$ LANGUAGE sql STABLE;
        """
        hge_ctx.v2q({"type": "run_sql", "args": {"sql": sql}})
        metadata_api(
            hge_ctx,
            "pg_track_function",
            {
                "function": "fork_session_items",
                "configuration": {"session_argument": "hasura_session"},
            },
        )
        try:
            result = graphql(hge_ctx, "{ fork_session_items { id } }", session=TENANT)
            assert item_ids(result, "fork_session_items") == [3, 4]
        finally:
            sql = "DROP FUNCTION fork_session_items(JSON, INTEGER)"
            hge_ctx.v2q({"type": "run_sql", "args": {"sql": sql, "cascade": True}})
