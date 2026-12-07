"""FastAPI gold for request binding (openapi-protocol#2).

uv run --with fastapi --with httpx python tests/parity/fastapi_gold.py > tests/fastapi-gold.json

Same model as tests/binding-test.lisp: path + query + body on one operation.
Writes the status and the error locations per case, and the operation's
parameters / requestBody / Item schema from the OpenAPI document.
"""
import json
from typing import Optional

from fastapi import FastAPI, Query
from fastapi.testclient import TestClient
from pydantic import BaseModel, ConfigDict, Field

app = FastAPI()


class Item(BaseModel):
    model_config = ConfigDict(extra="forbid")
    name: str = Field(min_length=1)
    price: float = Field(ge=0)
    tags: list[str] = []


@app.put("/items/{item_id}", operation_id="updateItem")
def update_item(item_id: int, item: Item, q: Optional[str] = None,
                limit: int = Query(10, ge=1, le=100)) -> Item:
    return item


CASES = [
    ("valid", "/items/7?limit=5&q=x", {"name": "pen", "price": 1.5}),
    ("valid-defaults", "/items/7", {"name": "pen", "price": 0, "tags": ["a", "b"]}),
    ("path-not-int", "/items/abc", {"name": "pen", "price": 1}),
    ("query-not-int", "/items/7?limit=abc", {"name": "pen", "price": 1}),
    ("query-too-small", "/items/7?limit=0", {"name": "pen", "price": 1}),
    ("query-too-big", "/items/7?limit=101", {"name": "pen", "price": 1}),
    ("body-missing-name", "/items/7", {"price": 1}),
    ("body-empty-name", "/items/7", {"name": "", "price": 1}),
    ("body-negative-price", "/items/7", {"name": "pen", "price": -1}),
    ("body-price-not-number", "/items/7", {"name": "pen", "price": "cheap"}),
    ("body-extra-field", "/items/7", {"name": "pen", "price": 1, "colour": "red"}),
    ("body-tags-not-strings", "/items/7", {"name": "pen", "price": 1, "tags": ["a", 2]}),
    ("body-missing", "/items/7", None),
    ("all-wrong", "/items/abc?limit=0", {"price": -1}),
]


def main():
    client = TestClient(app)
    cases = []
    for name, url, body in CASES:
        r = client.put(url) if body is None else client.put(url, json=body)
        locs = []
        if r.status_code == 422:
            locs = sorted({tuple(str(x) for x in e["loc"]) for e in r.json()["detail"]})
        cases.append({"name": name, "url": url, "body": body,
                      "status": r.status_code, "locs": [list(l) for l in locs]})
    doc = app.openapi()
    op = doc["paths"]["/items/{item_id}"]["put"]
    item = doc["components"]["schemas"]["Item"]
    gold = {
        "cases": cases,
        "parameters": [{"name": p["name"], "in": p["in"], "required": p["required"],
                        "type": p["schema"].get("type") or "string",
                        "minimum": p["schema"].get("minimum"),
                        "maximum": p["schema"].get("maximum")}
                       for p in op["parameters"]],
        "requestBodyRequired": op["requestBody"]["required"],
        "item": {"required": sorted(item.get("required", [])),
                 "properties": sorted(item["properties"])},
        "responses": sorted(op["responses"]),
    }
    print(json.dumps(gold, indent=1))


if __name__ == "__main__":
    main()
