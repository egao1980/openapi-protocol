# openapi-protocol

OpenAPI 3.x **document emit** for [cl-stack](https://github.com/egao1980/cl-stack). Dogfoods the stack — no second schema, YAML, or app layer.

| Layer | Use |
|-------|-----|
| Document envelope | [`json-protocol`](https://github.com/egao1980/json-protocol) `:json` / [`yaml-protocol`](https://github.com/egao1980/json-protocol) `:yaml` |
| Components / schemas | [`schema-protocol`](https://github.com/egao1980/schema-protocol) + [`schema-protocol-json`](https://github.com/egao1980/schema-protocol-json) (JSON Schema 2020-12 as in OpenAPI 3.1; `oneOf` + `discriminator`; component keys always valid, see below) |
| App contract | Clack env + named routes ([`http-server-protocol`](https://github.com/egao1980/http-server-protocol) 0.5.2) |
| Request binding | `schema-protocol` `parse` (path / query coerced, body strict) |

| System | Role | OCI |
|--------|------|-----|
| `openapi-protocol` (`stack-openapi`) | `make-document` / `encode` / `document-app` / `add-operation` | **0.4.1** |

```lisp
(asdf:load-system "json-backend-jzon")
(asdf:load-system "openapi-protocol")

(schema-protocol:defschema pet ()
  (name string))

(let ((doc (stack-openapi:make-document
             :title "Pets"
             :version "1.0.0"
             :paths (list (cons "/pets/{id}"
                                (stack-openapi:path-item
                                 :get (stack-openapi:operation
                                       :operation-id "getPet"
                                       :responses (list (cons 200 (stack-openapi:response
                                                                   :description "ok"
                                                                   :schema 'pet)))))))
             :schemas '(pet))))
  (stack-openapi:encode doc)              ; JSON
  (stack-openapi:encode doc :format :yaml)
  (stack-http-server:serve (stack-openapi:wrap-app #'your-app doc)))
```

## Component keys (0.4.0)

`(component-key schema)` is the downcased name. OpenAPI allows `a-z A-Z 0-9 . _ -` in a key; any other character becomes `_xHHHH_`, its code in hex (the convention of SQL/XML and .NET XML names).

| Name | Key |
|------|-----|
| `pet`, `order-line` | `pet`, `order-line` |
| `%pet` | `_x0025_pet` |
| `pet/v2` | `pet_x002F_v2` |

- Different names give different keys: a `_` that reads as an escape is escaped itself.
- Names are downcased and their package is not in the key. Two different schemas with one key (`a::pet` and `b::pet`, `PET` and `|pet|`) signal `openapi-error`; `continue` keeps the first.

## Request binding (0.2.0)

One declaration per operation. `add-operation` adds a route to an
http-server-protocol router, checks the request against the schemas before
the handler runs, and `make-document :router` puts the same schemas in the
document.

```lisp
(schema-protocol:defschema item ()
  (name string :min-length 1)
  (price number :minimum 0)
  (tags (vector string) :default #()))

(schema-protocol:defschema item-path ()
  (item-id integer)
  (:key-style :snake))

(schema-protocol:defschema item-query ()
  (q string :optional t)
  (limit integer :minimum 1 :maximum 100 :default 10))

(let ((r (stack-http-server:make-router)))
  (stack-openapi:add-operation
   r "/items/{item_id}"
   (lambda (env)
     ;; bound instances; returning one sends it as JSON
     (stack-openapi:bound-body env))
   :method :put :operation-id "updateItem"
   :path 'item-path :query 'item-query :body 'item
   :responses '((200 . item)))
  (stack-openapi:wrap-app (stack-http-server:router-app r)
                          (stack-openapi:make-document :title "Items" :router r)))
```

- Handler env gets `:openapi.path` / `:openapi.query` / `:openapi.body` (`bound-path`, `bound-query`, `bound-body`).
- Path and query values are coerced from strings. The query string is read with `stack-http-server:query-params` (0.3.0, #34): `&` separates pairs, `;` is a plain character. A repeated query key fills a sequence slot; a scalar slot takes the last value. The body is JSON, parsed strictly (`:coerce-body t` to loosen).
- No `:path` schema: path parameters come from the route converters (`{id:int}` → `integer`).
- Errors are conditions; `binding-app` turns them into `application/problem+json` (RFC 9457) with `problem-response`:

| Condition | Status |
|-----------|--------|
| `request-validation-error` (issues from path, query and body together) | 422 |
| `request-body-malformed` (not JSON) | 400 |
| `unsupported-media-type` (not `application/json` / `+json`) | 415 |
| `request-body-too-large` (`*max-body-length*`, 1 MiB) | 413, with `Connection: close` |
| a bad escape in the query string (`stack-http-server:query-params`) | 400 |

`detail` is what went wrong, without the status and title (0.3.0, #4): `"request body is not valid JSON: …"`. Specialize `problem-detail-text` to change it.

`bind-request` signals; restart `use-value` takes a plist `(:path :query :body)`.

422 body:

```json
{"type": "about:blank", "title": "Unprocessable Content", "status": 422,
 "detail": "request validation failed",
 "errors": [{"loc": ["query", "limit"], "msg": "number must be in [1, 100]", "input": 0},
            {"loc": ["body", "name"], "msg": "required"}]}
```

`loc` follows FastAPI. `tests/fastapi-gold.json` (from `tests/parity/fastapi_gold.py`) pins FastAPI's status and error locations for the same model; the Rove suite checks them and the emitted parameters / request body. Two known differences: a body that is not JSON is 400 here (FastAPI: 422), and `schema-protocol` forbids unknown body fields by default (Pydantic ignores them unless `extra="forbid"`).

The 422 response schema is `validation-problem` in `components.schemas`.

## Changes

- 0.4.1: a body without Content-Length is read with buffer-protocol's `read-stream-octets` (#13).
- 0.4.0: component keys match `^[a-zA-Z0-9._-]+$`; two schemas with one key signal `openapi-error` (#6).
- 0.3.1: needs http-server-protocol 0.11.0; a bad query string's cause comes from `http-server-error-cause` (#10).
- 0.3.0: problem `detail` without status and title; 413 says `Connection: close`; `problem-detail-text`; query strings through `stack-http-server:query-params` (#4, http-server-protocol#34).
- 0.2.1: components as JSON Schema 2020-12, percent-encoded refs (#5).
- 0.2.0: request binding on named routes.

## License

MIT — see [LICENSE](LICENSE).
