"""How python-openapi's openapi-core reads the documents in tests/fixtures.

openapi-core (on jsonschema-path and referencing) is the reference: it follows
$ref lazily, across files, for OpenAPI 3.0 and 3.1, and has the defaults of
style and explode. Run from the repository root, versions pinned:

  uv run --with openapi-core==0.23.1 python -I tests/parity/openapi_core_gold.py \
    > tests/openapi-core-gold.json

A $ref inside a schema is reduced to its last segment: how a reference is
spelled is not compared, what it leads to is (the "references" entries).
"""

import importlib.metadata
import json
import pathlib
import sys

from jsonschema_path import SchemaPath
from openapi_core.schema.parameters import get_explode, get_style

DOCUMENTS = [
    "petstore.yaml",
    "petstore.json",
    "swagger-petstore.yaml",
    "split/openapi.yaml",
    "matrix-client-server-v1.20.json",
]
METHODS = ["get", "put", "post", "delete", "options", "head", "patch", "trace"]


def last_segment(reference):
    return reference.rsplit("/", 1)[-1]


def reduce(node):
    """NODE with each reference as its last segment."""
    if isinstance(node, dict):
        out = {}
        for key, value in node.items():
            if key == "$ref" and isinstance(value, str):
                out[key] = last_segment(value)
            elif key == "mapping" and isinstance(value, dict):
                out[key] = {k: last_segment(v) for k, v in value.items()}
            else:
                out[str(key)] = reduce(value)
        return out
    if isinstance(node, list):
        return [reduce(item) for item in node]
    return node


def contents(path):
    with path.open() as node:
        return node


def parameters(operation, item):
    """As openapi-core's request validator: the operation's win."""
    seen = {}
    for holder in (operation, item):
        if "parameters" in holder:
            for parameter in holder / "parameters":
                key = ((parameter / "in").read_str(), (parameter / "name").read_str())
                if key not in seen:
                    schema = contents(parameter).get("schema")
                    seen[key] = [
                        *key,
                        bool(contents(parameter).get("required", False)),
                        get_style(parameter),
                        get_explode(parameter),
                        reduce(schema),
                    ]
    return sorted(seen.values(), key=lambda p: (p[0], p[1]))


def media_types(holder):
    return sorted((contents(holder).get("content") or {}).keys())


def operations(root):
    out = []
    for path, item in (root / "paths").items():
        for method in METHODS:
            if method in item:
                operation = item / method
                out.append(
                    {
                        "path": path,
                        "method": method,
                        "operationId": contents(operation).get("operationId"),
                        "parameters": parameters(operation, item),
                        "requestBody": media_types(operation / "requestBody")
                        if "requestBody" in operation
                        else None,
                        "responses": {
                            str(status): media_types(response)
                            for status, response in (operation / "responses").items()
                        },
                    }
                )
    return out


def references(root):
    """Every reference that can be reached -> [last segment, what it leads to]."""
    found = {}

    def walk(node, resolver):
        if isinstance(node, dict):
            reference = node.get("$ref")
            if isinstance(reference, str):
                resolved = resolver.lookup(reference)
                while isinstance(resolved.contents, dict) and "$ref" in resolved.contents:
                    resolved = resolved.resolver.lookup(resolved.contents["$ref"])
                entry = [last_segment(reference), reduce(resolved.contents)]
                key = json.dumps(entry, sort_keys=True)
                if key not in found:
                    found[key] = entry
                    walk(resolved.contents, resolved.resolver)
            for value in node.values():
                walk(value, resolver)
        elif isinstance(node, list):
            for item in node:
                walk(item, resolver)

    with root.resolve() as resolved:
        walk(resolved.contents, resolved.resolver)
    return [found[key] for key in sorted(found)]


def read(name):
    root = SchemaPath.from_file_path(str((pathlib.Path("tests/fixtures") / name).resolve()))
    components = root / "components" / "schemas"
    return {
        "operations": operations(root),
        "schemas": sorted(components.keys()) if components.exists() else [],
        "references": references(root),
    }


json.dump(
    {
        "generator": "tests/parity/openapi_core_gold.py",
        "versions": {
            name: importlib.metadata.version(name)
            for name in ("openapi-core", "jsonschema-path", "referencing")
        },
        "documents": {name: read(name) for name in DOCUMENTS},
    },
    sys.stdout,
    ensure_ascii=True,
    separators=(",", ":"),
    default=str,
)
print()
