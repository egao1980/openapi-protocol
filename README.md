# openapi-protocol

OpenAPI 3.x for [cl-stack](https://github.com/egao1980/cl-stack): emit documents, bind requests, read documents, **generate clients and servers**. Dogfoods the stack — no second schema, YAML, or app layer.

| Layer | Use |
|-------|-----|
| Document envelope | [`json-protocol`](https://github.com/egao1980/json-protocol) `:json` / [`yaml-protocol`](https://github.com/egao1980/json-protocol) `:yaml` |
| Components / schemas | [`schema-protocol`](https://github.com/egao1980/schema-protocol) + [`schema-protocol-json`](https://github.com/egao1980/schema-protocol-json) (JSON Schema 2020-12 as in OpenAPI 3.1; `oneOf` + `discriminator`; component keys always valid, see below) |
| App contract | Clack env + named routes ([`http-server-protocol`](https://github.com/egao1980/http-server-protocol) 0.19.0) |
| Request binding | `schema-protocol` `parse` (path / query coerced, body strict) |

| System | Role | OCI |
|--------|------|-----|
| `openapi-protocol` (`stack-openapi`) | `make-document` / `encode` / `document-app` / `add-operation` / `parse-api` / `define-client` / `define-server` | **0.6.0** |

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

## Clients and servers from a document (0.5.0)

`parse-api` reads an OpenAPI 3.0 / 3.1 document, JSON or YAML. Generic functions turn the result into Lisp forms for a backend. The backends here use the stack; one for another library is a few methods (below).

| System | Generates |
|--------|-----------|
| `openapi-protocol/client` (`stack-openapi-client`) | functions that call through `http-protocol` |
| `openapi-protocol/server` (`stack-openapi-server`) | an `http-server-protocol` router; loads no HTTP client |

```lisp
;; depends on openapi-protocol/client; the path is relative to this file
(stack-openapi:define-client pets
  (:source "petstore.yaml"))

(list-pets :limit 10)          ; → a vector of PETS-SCHEMAS:PET, 200, headers
(show-pet-by-id "7")
(create-pets)
```

```lisp
;; depends on openapi-protocol/server
(stack-openapi:define-server pets-api
  (:source "petstore.yaml"))

(stack-http-server:serve
 (stack-http-server:router-app
  (make-pets-api-router
   :show-pet-by-id (lambda (env) (find-pet (pets-api-schemas:petid (stack-openapi:bound-path env))))
   :list-pets (lambda (env) (all-pets)))))   ; createPets has no handler: 501
```

The document is read when the macro expands. Options: `:source` (a file name, or a form), `:operations` (ids; default all), `:prefix` for the function names (`(:prefix "pets-")` when a name like `search` belongs to another package), `:schema-package`, `:base-url` (client), `:resolver` / `:base-uri`, `:backend`. `write-client` and `write-server` write the same code to a file for you to check in.

Leave `:schema-package` out or name a package that uses no other: class and reader names come from the document, and in a package that uses `CL` a property `list` would be `cl:list`. Such a package signals `openapi-error`; the restart `continue` defines the schemas there and shadows the names that are symbols of `COMMON-LISP`. In a package of its own, a property `log` or `list` needs nothing: its reader is `pets-schemas:log`.

### Unicode in patterns (0.6.0)

A `pattern` with `\p{…}` or `\P{…}`, such as `^\p{Lu}`, needs Unicode data. This library loads no Unicode backend: your application chooses one. [`cl-stack-unicode`](https://github.com/egao1980/cl-stack-unicode) picks the best for the Lisp; or name a `unicode-backend-*` system.

```lisp
(defsystem "my-app"
  :depends-on ("openapi-protocol/client" "cl-stack-unicode")
  …)
```

- Without one, `define-client` and `define-server` signal `stack-schema-json:json-schema-unicode-unavailable`, which names the pattern and what to load. The restart `use-value` takes a predicate of a character.
- The classes are made when the code is compiled and again when it is loaded: the backend is needed both times.
- `write-client` and `write-server` only write text and need none. The file does, when it is compiled or loaded.
- Other patterns need no backend. Nor does `format`, `idn-hostname` included: generated code does not check it. If you check internationalised host names with `schema-protocol-json` yourself, load the same backend.

### Reading

```lisp
(let ((api (stack-openapi:parse-api #p"petstore.yaml")))
  (stack-openapi:operation-path (stack-openapi:find-operation api "showPetById")) ; "/pets/{petId}"
  (stack-openapi:encode api :format :yaml))
```

- The source is text, octets, a stream, a pathname or a decoded table.
- Nothing is lost: each object keeps the table it was read from (`api-source`), `x-` and unknown keys too.
- References are followed offline: inside the document and, for a pathname, in files in its directory and below. For more, pass `:resolver` (`make-file-resolver`, or a function from an absolute URI to a table). A reference to nothing signals `unresolved-reference` (restart `use-value`).
- `api-operations`, `api-schemas` and their parts have readers. A schema is the JSON object it was read from; `(dereference api node)` gives what a `$ref` in it leads to.
- An operation without `operationId` gets an id from its method and path, `get-pets-id`, with `-2` and so on where that is taken.
- In 3.1 the keywords beside a `$ref` hold together with its target. Those that do not combine are left out with an `unsupported-feature` warning. In 3.0 they are ignored, as the specification says.
- Symbolic links below the document's directory are not checked: one may lead out of it.
- Another OpenAPI version signals `unsupported-openapi-version` (restart `continue`).
- Compared with Python's openapi-core 0.23.1 on five documents (Petstore, swagger-petstore, the Matrix client-server API, one split over three files): operations, parameters with style and explode, bodies, responses, reference targets, schema names. 852 of 854 checks agree. The two others are Matrix paths that end in a space, which `operation-path` leaves out and `operation-path-key` keeps. `tests/parity/openapi_core_gold.py` makes the fixture.

### Client

- Path parameters and a required body are positional, the rest are keywords: `(update-pet "7" '(:id 7 :name "Rex") :notify t)`. Objects may be plists, hash tables or schema instances. The body is checked before it is sent.
- An argument given as `nil` is false for a boolean parameter, no elements for an array and no value for any other.
- A line break or NUL in a header signals `openapi-error`.
- Values: the decoded body, the status, the headers. JSON objects are instances of the classes in `PETS-SCHEMAS`; fields the document does not name stay in them and in `dump`.
- `*pets*` holds the API's address and credentials. Make others with `make-api-client` and bind it, or pass `:client`:

```lisp
(setf *pets* (stack-openapi:make-api-client
              :base-url "https://pets.example/v1"
              :credentials '(("bearerAuth" . "token"))   ; security scheme name → secret
              :transport my-http-client))                ; an http-protocol client, optional
```

| Condition | When | Restarts |
|-----------|------|----------|
| `api-client-error`, `api-server-error` (`api-response-error`) | status 4xx, 5xx; `api-response-error-body` is decoded as documented | `retry-request`, `use-value` |
| `api-response-mismatch` | the body is not what the document says | `continue` (use it unchecked), and the above |
| `missing-argument` | no value for a required parameter or body | |
| `schema-validation-error` | the body to send does not fit its schema | |

Errors of the HTTP library pass through, with `retry-request` and `use-value` around them.

### Server

Handlers get the bound request as in [Request binding](#request-binding-020), with `bound-header` for header parameters. They return a schema instance, a table or a vector (200), `(json-response value :status 201)`, or any Clack response. The server does **not** check `security`; do that in the handler or around the app.

### What is left out

Each case is a `style-warning`, `unsupported-feature`, when the code is generated.

- Client: `multipart/*` bodies go out as you pass them.
- Server: cookie parameters, `multipart/*` and form bodies, `deepObject` and delimited arrays or objects are not bound. The handler still has the env.
- Server: a path a router cannot tell from an earlier one is skipped, as is a path parameter that is not a whole segment.
- Webhooks, callbacks and links are read (`api-source`) and generate nothing.

### Another library

A client backend is one method. The form it returns sends the `api-request` and gives status, headers (an alist) and body:

```lisp
(defclass my-backend (stack-openapi:openapi-backend) ())

(defmethod stack-openapi:generate-call ((backend my-backend) request operation)
  `(my-http:send (stack-openapi:api-request-method ,request)
                 (stack-openapi:api-request-url ,request)
                 (stack-openapi:api-request-headers ,request)
                 (stack-openapi:api-request-body ,request)))
```

A server backend has `generate-router` and `generate-route`, with `operation-binding` for the schemas. Pass it as `(:backend (make-instance 'my-backend))` or set `*client-backend*` / `*server-backend*`.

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

- Handler env gets `:openapi.path` / `:openapi.query` / `:openapi.body` (`bound-path`, `bound-query`, `bound-body`, and `bound-header` for a `:header` schema).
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

`bind-request` signals; restart `use-value` takes a plist `(:path :query :body :header)`.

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

- 0.6.0: needs schema-protocol-json 0.9.2 (#28).
  - **A document with `\p{…}` patterns needs a Unicode backend that your application loads**, for example `cl-stack-unicode`. Before, one came with the library. Without one, `json-schema-unicode-unavailable` is signalled when the code is compiled or loaded.
  - Generated clients and servers now check `required`, `items` and other keywords without a `type`, `items: false`, `type` beside `const` or `enum`, and a `required` name that `properties` does not have. `const: 1` takes `1.0`. A variant of a union used on its own is no longer held to the `properties` and `required` beside the `oneOf`.
  - `:schema-package` that uses `CL`: after `continue`, names that are symbols of `COMMON-LISP` are shadowed.
- 0.5.2: needs schema-protocol-json 0.8.7 and schema-protocol 0.10.3. With older ones, generated clients and servers accept bodies and answers that break a keyword of a component: `multipleOf`, `uniqueItems`, `allOf`, `anyOf`, `const: false`, keywords inside `items`, behind a `$ref` or an alias, or beside `oneOf` + `discriminator` (#26).
- 0.5.1: fixes from a review of 0.5.0. Write files made by `write-client` / `write-server` again, and look at the top of those made from documents you do not trust.
  - Security: a line break in the document's title or version put code into the files `write-client` and `write-server` write (#20).
  - Client: `nil` is false only for a boolean parameter; label and matrix parameters explode; header values are checked (#21).
  - 3.1: keywords beside a `$ref`; array-or-null parameters (#22).
  - `apiKey` places, server handler names, schema packages that use `CL`, unique default operation ids (#23).
  - `operation-path-key` (#24).
- 0.5.0: `parse-api`, `define-client`, `define-server` (#15); header binding (`:header`); handlers may return tables and vectors; `json-response`.
- 0.4.1: a body without Content-Length is read with buffer-protocol's `read-stream-octets` (#13).
- 0.4.0: component keys match `^[a-zA-Z0-9._-]+$`; two schemas with one key signal `openapi-error` (#6).
- 0.3.1: needs http-server-protocol 0.11.0; a bad query string's cause comes from `http-server-error-cause` (#10).
- 0.3.0: problem `detail` without status and title; 413 says `Connection: close`; `problem-detail-text`; query strings through `stack-http-server:query-params` (#4, http-server-protocol#34).
- 0.2.1: components as JSON Schema 2020-12, percent-encoded refs (#5).
- 0.2.0: request binding on named routes.

## License

MIT — see [LICENSE](LICENSE).
