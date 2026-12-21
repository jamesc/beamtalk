# Conduit — the RealWorld API in Beamtalk

[RealWorld](https://github.com/gothinkster/realworld) specifies one backend
API, a Medium-style blogging site called Conduit, that hundreds of projects
have built in their own language. This package is the Beamtalk version. It
uses the Beamtalk HTTP stack (the [`http`](https://github.com/jamesc/beamtalk-http)
package, served by Buccaneer), the standard library's `Json`, `Digest` and
`DateTime`, and keeps its data in memory.

It implements the whole backend spec:

- **Users and auth**: register, login, current user, update user; JWT auth
  with `Authorization: Token <jwt>`.
- **Profiles**: get, follow, unfollow.
- **Articles**: list (filter by tag, author and favouriting user; `limit` and
  `offset`), feed, get, create, update, delete; slugs.
- **Favourites**: favourite, unfavourite.
- **Comments**: list, add, delete.
- **Tags**: list.
- **Errors** in the spec's shape, `{"errors": {"<field>": ["<message>"]}}`,
  with 401, 403, 404, 409 and 422 where the spec asks for them.

## Running the server

```bash
cd examples/conduit
beamtalk build
beamtalk run Conduit main: 8000      # or: just serve 8000
```

The API is then at `http://localhost:8000/api`:

```bash
curl -s -X POST localhost:8000/api/users -H 'content-type: application/json' \
  -d '{"user": {"username": "ann", "email": "ann@example.com", "password": "password123"}}'
```

Tokens are signed with `CONDUIT_JWT_SECRET` when it is set, and with a
fixed development secret otherwise. Data lives only as long as the server.

## Running the API tests

```bash
./run-api-tests                  # build, start a server, run the suite, stop it
./run-api-tests auth.hurl        # one file of the suite
HOST=http://localhost:8000 ./run-api-tests   # against a server you started
```

The suite is RealWorld's own API test suite, the Hurl files under
`specs/api/hurl` (it replaced the older Postman collection). The script
fetches it at a pinned commit into `_build/realworld`:

| Suite | Version |
|---|---|
| gothinkster/realworld `specs/api/hurl` | commit `4248dbe042138a357578c15a655a38c12abba353` (2026-11-20) |
| Hurl | 8.1.0 (from `PATH`, or installed from npm into `_build/hurl`) |

At that version all 13 files, 157 requests, pass.

The suite needs network access to GitHub and npm and a free local port, so
it is not part of the repository's CI. Run the BUnit tests with
`beamtalk test` here, or `just test-conduit` from the repository root (with the
compiler built from source). The repository's `just test-examples` and
`build-examples` leave this package out, because building it fetches the
`http` package and its dependencies from GitHub and those recipes stay offline.

## Design

```
HTTPServer ── HTTPRouter ── ConduitApi ──(blocks)──▶ ConduitStore (actor)
                                │                          │ holds
                                ▼                          ▼
                         HTTPResponse ◀── ApiReply ◀── ConduitDb (immutable value)
```

- **`ConduitDb`** is the whole data set as one immutable `Value`: users,
  articles, comments and follows, each a Dictionary keyed by id. Every API
  operation is a method on it. A query answers an `ApiReply` (an HTTP status
  and a JSON body); a command answers `{newDb, reply}`. The domain is plain
  functions over values, so the tests in `test/conduit_db_test.bt` exercise
  it with no server or process.
- **`ConduitStore`** is the one actor. It holds the current `ConduitDb` and
  has two messages: `query:` runs a block on the db, and `update:` runs a
  block that answers `{newDb, reply}`, keeps the new db and answers the
  reply. Requests are serialised through it, so every operation is atomic
  (a duplicate-username check and the insert cannot interleave).
- **`ConduitApi`** is the HTTP layer. Route blocks run in each connection's
  own process (the `http` package's model); they read the `Authorization`
  header, parse the JSON body, ask the store, and write the reply as JSON.
  The literal `/api/articles/feed` route is declared before
  `/api/articles/:slug` because the router takes the first match.
- **Entities** (`User`, `Article`, `Comment`) are `Value`s that know their
  JSON shape. An article keeps the ids of the users who favourited it, so
  `favoritesCount` is the size of that list and favouriting twice counts
  once.
- **Slugs** are the lower-cased title with runs of other characters turned
  into `-`. A repeated title gets `-2`, `-3`, ...; a new title gets a new
  slug.
- **Auth**: `Jwt` is a small HS256 implementation (HMAC from `Digest`,
  base64url from `Binary`, a constant-time signature check, and an `exp`
  claim of 30 days). The `oauth` package is an OAuth/OIDC client, not a
  token signer, so it does not fit here. Passwords are stored as salted
  PBKDF2-HMAC-SHA256 (`crypto:pbkdf2_hmac/5`, 10,000 iterations).
- **Times** are stored as integer milliseconds and formatted as ISO 8601
  with milliseconds, so an update in the same second as the create still
  gets a later `updatedAt`.

### Using a real database

Only `ConduitStore` knows where data lives. To use PostgreSQL (through an
Erlang driver such as `epgsql`, added under `[native.dependencies]`) or
Mnesia, keep the store's interface and its `ApiReply` answers, and replace
the immutable `ConduitDb` with methods that run SQL or Mnesia transactions:
the lookups become `SELECT`s, a command becomes one transaction that checks
and writes, and the uniqueness checks move to unique indexes. `ConduitApi`
and the entity values do not change. A pool of connections would also lift
the one-process bottleneck that the single actor imposes.

## Tests

| File | Covers |
|---|---|
| `test/slug_test.bt` | Slugs from titles, numbering repeated titles |
| `test/validation_test.bt` | Field rules and messages for every request body |
| `test/jwt_test.bt` | JWT round trip, bad signature, tampering, expiry; password hashes |
| `test/article_query_test.bt` | Filters and paging parameters; timestamps |
| `test/conduit_db_test.bt` | Every operation: users, follows and the feed, favourites counts, ownership (403), comments, tags |
| `test/conduit_api_test.bt` | The HTTP layer over a real local server: auth header, JSON errors, routing |

## Language and library gaps found

- **`main:` arguments are `Binary`, not `String`.** `beamtalk run Conduit main: 8000`
  passes `#("8000")`, but each element is a `Binary`, so `args first asInteger`
  raises `does_not_understand` even though the parameter is typed
  `List(String)` (BT-6569). `Conduit main:` parses the port with
  `erlang:binary_to_integer/1`; switch back to `args first asInteger` once
  BT-6569 is fixed.
- **`DateTime` has whole seconds only.** There is no millisecond field or
  format token, so `Timestamp` adds the milliseconds itself.
- **`asBase64Url` always pads.** JWT wants unpadded base64url; `Jwt` strips
  the `=`s and adds them back before decoding.
- **No constant-time comparison in the standard library.** `Jwt` and
  `Password` call `crypto:hash_equals/2`, which raises on inputs of
  different sizes, so they compare sizes first.
