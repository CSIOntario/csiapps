# CSIAPPS REST API

`csiapps` includes a generic `make_request()` function for the CSIAPPS REST API,
plus registration helpers (`fetch_org_options()`, `fetch_profiles()`,
`fetch_profile()`). See the
[CSIAPPS Swagger docs](https://apps.csiontario.ca/api/swagger/) for every
endpoint, parameter, and response shape.

To reach the **real** API, scripts can use `CSIAPPS_ACCESS_TOKEN` or an explicit
`token` argument. Wrapped Shiny, Dash, Streamlit, and Quarto apps use the current
viewer's session token. An environment token does not authenticate a signed-out
production browser.

!!! note "Sandbox mode is the default"
    The **warehouse** `make_request()` calls below are routed to a local,
    in-memory warehouse rather than the production API, so you can develop
    safely. Not every endpoint is emulated: the registration and auth endpoints
    are **not**, and require `sandbox=False` (R: `sandbox = FALSE`). See
    [Which calls work in sandbox](#which-calls-work-in-sandbox) at the end, and
    the dedicated [Sandbox mode](sandbox.md) article for the full local
    workflow.

## R 0.3.0 API v2 migration

R 0.3.0 uses v2 endpoints for authentication user-info reads, organisation and
profile helpers, and `fetch_ams_mapping()`. Python 0.5.1 retains its unversioned
helper defaults. In either language, generic `make_request()` calls use the
endpoint supplied by the application and do not rewrite legacy paths.

For an R app migrating its Warehouse calls, use:

| Operation | Endpoint |
|---|---|
| Read source metadata and schema | `GET api/warehouse/v2/data-sources/{uuid}/` |
| Submit records through primary ingestion | `POST api/warehouse/v2/ingestion/primary/` |
| Retrieve records with pagination | `GET api/warehouse/v2/data-records/` with `source_uuid` |

The source UUID, primary-ingestion payload, and pagination handling remain
compatible. The intended user needs an active enrollment, a valid acting
profile, and graph-based grants for the datasource and subject population.
The relevant datasource actions are `list` for discovery, `view` for schema
reads, `record:bulk_create` for primary ingestion, and `record:list` for the
paginated records list. Record detail retrieval additionally needs `record:view`.
Registration Profile `view` must cover the subjects through the same effective
group as the datasource authority.

An empty v2 collection or a detail 404 can indicate insufficient effective
access even when the unversioned endpoint works. Staff status and legacy global
access alone do not grant v2 Warehouse permissions. Confirm the source grants
and an in-scope test subject, then validate the complete round-trip with the
same account before publishing an app's new manifest. See the
[R 0.3.0 release notes](release-notes.md#r-030).

## Authorization status

The simplest endpoint is `/api/csiauth/me/`, which reports the authenticated
user. A successful response means your token is valid. Set your institute first.
`token_ready()` only reports that a token is available; a stale token may still
return `True` until a request rejects it.

Python 0.5.1 raises `AuthenticationError` (a `RuntimeError` subclass) on 401 and
on a 403 whose JSON `detail` is exactly `Authentication credentials were not
provided.` or `Invalid token.`. Only a session whose own token was rejected is
cleared. Other 403 responses, including active-profile and permission denials,
preserve the session. Framework wrappers then offer sign-in recovery; scripts
must obtain a valid token before retrying.

| Institute value | Display name | API host |
|---|---|---|
| `csipacific` | CSI Pacific | `https://apps.csipacific.ca` |
| `csiontario` | CSI Ontario | `https://apps.csiontario.ca` |
| `csiatlantic` | CSI Atlantic | `https://apps.csiatlantic.ca` |

The Atlantic host is planned for the future service; configuring it before
that service is available will fail only when a live request is attempted.

=== "R"

    ```r
    set_institute("csiontario")   # also "csiatlantic"; "csipacific" is the default

    result <- make_request(
      endpoint = "api/csiauth/me/",
      sandbox  = FALSE            # /me is not emulated; it needs the real API
    )
    ```

=== "Python"

    ```python
    csiapps.set_institute("csiontario")   # also "csiatlantic"; "csipacific" is the default

    result = csiapps.make_request(
        "api/csiauth/me/",
        sandbox=False,            # /me is not emulated; it needs the real API
    )
    ```

!!! warning "Sandbox note"
    `/api/csiauth/me/` is **not** emulated by the sandbox, so calling it in the
    default sandbox mode raises a 501. Pass `sandbox=False` to reach the real
    endpoint. Inside a wrapped Shiny app, `/me` is loaded for you by the login
    simulation — you don't call it directly.

## Registration API

The registration API exposes organisations and profiles. The examples below
pass `sandbox=False` to contact the **real** registration API; in sandbox mode
(the default) these same helpers read a local dummy registry instead — see the
[Sandbox mode](sandbox.md) article.

### Organisations

`fetch_org_options()` returns all organisations your token can see, in a shape
ready for a select input.

=== "R"

    ```r
    set_institute("csiontario")

    orgs <- fetch_org_options(sandbox = FALSE)
    # list(list(label = "CSI Ontario", value = 1L), ...)  -> selectInput() choices
    ```

=== "Python"

    ```python
    csiapps.set_institute("csiontario")

    orgs = csiapps.fetch_org_options(sandbox=False)
    # {1: "CSI Ontario", ...}  -> ui.input_select(choices=...) directly
    ```

!!! info "Deliberate divergence"
    The return **shape** differs by design. R returns `label`/`value` pairs for
    R's `selectInput()`; Python returns a `{value: label}` dict, which is what
    Shiny for Python's `ui.input_select(choices=...)` expects (the R shape would
    raise `TypeError: unhashable type: 'dict'`). Same data, framework-native
    shape.

Both are thin wrappers over a `GET` to `api/registration/organization/`; you can
make the same call directly with `make_request()`:

=== "R"

    ```r
    resp <- make_request(
      endpoint = "api/registration/organization/",
      query    = list(limit = 1000),
      sandbox  = FALSE            # registration is NOT emulated in sandbox
    )
    orgs <- resp$results          # each element has $id and $name
    ```

=== "Python"

    ```python
    resp = csiapps.make_request(
        "api/registration/organization/",
        query={"limit": 1000},
        sandbox=False,            # registration is NOT emulated in sandbox
    )
    orgs = resp["results"]        # each element has "id" and "name"
    ```

### Profiles

`fetch_profiles()` returns all profiles your token can see, auto-paginating.
Filter by organisation with `sport_org_id`.

=== "R"

    ```r
    profiles <- fetch_profiles(sandbox = FALSE)

    # Filter to a specific organisation
    profiles <- fetch_profiles(
      filters = list(sport_org_id = 42L),
      sandbox = FALSE
    )
    ```

=== "Python"

    ```python
    profiles = csiapps.fetch_profiles(sandbox=False)

    # Filter to a specific organisation
    profiles = csiapps.fetch_profiles(
        filters={"sport_org_id": 42},
        sandbox=False,
    )
    ```

Profiles come back as deeply nested records. Flatten them into a table for
display or matching:

=== "R"

    ```r
    profile_df <- do.call(rbind, lapply(profiles, function(p) {
      data.frame(
        id         = p$id,
        first_name = p$person$first_name %||% NA_character_,
        last_name  = p$person$last_name  %||% NA_character_,
        email      = p$person$email      %||% NA_character_
      )
    }))
    ```

=== "Python"

    ```python
    import pandas as pd

    # flatten_profile() turns one nested profile into scalar fields
    profile_df = pd.DataFrame(csiapps.flatten_profile(p) for p in profiles)
    ```

    `flatten_profile()` is a Python-only convenience — Shiny for Python's
    `render.data_frame` rejects nested dicts. See the
    [parity checklist](parity.md).

`fetch_profile()` retrieves a single profile by id:

=== "R"

    ```r
    profile <- fetch_profile(profile_id = 123L, sandbox = FALSE)
    profile$person$first_name
    ```

=== "Python"

    ```python
    profile = csiapps.fetch_profile(123, sandbox=False)
    profile["person"]["first_name"]
    ```

## Data warehouse ingestion

Ingesting records is a `POST` to `api/warehouse/ingestion/primary/`. You supply
the `source` (uuid) of the target data source, a list of `records`, and
optionally the `subject_field` that uniquely assigns each record to a user. The
records must comply with the data source's JSON schema.

!!! note "You don't choose the source uuid"
    The `source` uuid is provisioned by the CSIAPPS team when they set up the
    remote warehouse for your app, and supplied through a `SOURCE_UUID`
    environment variable — the app developer never hard-codes it. Read it from
    the environment so the same code runs in development and production. See
    [Sandbox mode](sandbox.md) for how this works locally.

### JSON schema

Consider this [JSON Schema](https://json-schema.org/learn):

```json
{
  "title": "A registration form",
  "type": "object",
  "required": ["id", "firstName", "lastName"],
  "properties": {
    "id":        {"type": "string",  "title": "ID"},
    "firstName": {"type": "string",  "title": "First name"},
    "lastName":  {"type": "string",  "title": "Last name"},
    "age":       {"type": "integer", "title": "Age"},
    "telephone": {"type": "string",  "title": "Telephone", "minLength": 10}
  }
}
```

Here `id` is the field that uniquely assigns each record to a subject. Retrieve
the registered schema through the same call production uses — it is nested under
`head_primary_definition.schema`, exactly like the real API:

=== "R"

    ```r
    data_source <- make_request(
      endpoint = paste0("api/warehouse/data-sources/", Sys.getenv("SOURCE_UUID"))
    )
    schema <- data_source$head_primary_definition$schema
    ```

=== "Python"

    ```python
    import os

    data_source = csiapps.make_request(
        "api/warehouse/data-sources/" + os.environ["SOURCE_UUID"]
    )
    schema = data_source["head_primary_definition"]["schema"]
    ```

### Prepare and validate records

Build records that comply with the schema. The warehouse validates them at
ingestion, but you can validate up front with the same validator each language
uses:

=== "R"

    ```r
    records <- list(
      list(id = "xxxx", firstName = "John", lastName = "Doe",   age = 30, telephone = "1234567890"),
      list(id = "yyyy", firstName = "Jane", lastName = "Smith", age = 25, telephone = "0987654321")
    )

    # jsonvalidate (Ajv). Set auto_unbox = TRUE when serializing.
    json_schema <- jsonvalidate::json_schema$new(jsonlite::toJSON(schema, auto_unbox = TRUE))
    stopifnot(all(sapply(records, function(r)
      json_schema$validate(jsonlite::toJSON(r, auto_unbox = TRUE)))))
    ```

=== "Python"

    ```python
    from jsonschema import Draft7Validator

    records = [
        {"id": "xxxx", "firstName": "John", "lastName": "Doe",   "age": 30, "telephone": "1234567890"},
        {"id": "yyyy", "firstName": "Jane", "lastName": "Smith", "age": 25, "telephone": "0987654321"},
    ]

    validator = Draft7Validator(schema)
    for r in records:
        assert not list(validator.iter_errors(r))
    ```

    Python validates with `jsonschema` (Draft 7) where R uses Ajv via
    `jsonvalidate`; wording differs on edge cases (see the
    [parity checklist](parity.md)).

### Ingest

=== "R"

    ```r
    result <- make_request(
      endpoint = "api/warehouse/ingestion/primary/",
      method   = "POST",
      body = list(
        source        = Sys.getenv("SOURCE_UUID"),
        records       = records,
        subject_field = "id"
      )
    )
    ```

=== "Python"

    ```python
    result = csiapps.make_request(
        "api/warehouse/ingestion/primary/",
        method="POST",
        body={
            "source": os.environ["SOURCE_UUID"],
            "records": records,
            "subject_field": "id",
        },
    )
    ```

## Data record retrieval

Retrieval is a `GET` on `api/warehouse/data-records`. The only required query
parameter is `source_uuid`; set `paginate=True` to fetch all matching records.

=== "R"

    ```r
    records <- make_request(
      endpoint = "api/warehouse/data-records",
      query    = list(source_uuid = Sys.getenv("SOURCE_UUID")),
      paginate = TRUE
    )
    ```

=== "Python"

    ```python
    records = csiapps.make_request(
        "api/warehouse/data-records",
        query={"source_uuid": os.environ["SOURCE_UUID"]},
        paginate=True,
    )
    ```

## Which calls work in sandbox

`make_request()` runs against the **local sandbox** by default. The sandbox
emulates the **warehouse** endpoints but **not** the registration or auth
endpoints — calls it does not emulate raise a **501** unless you pass
`sandbox=False`:

| Endpoint (`make_request`)            | Default sandbox | `sandbox=False` | Sandbox alternative                    |
|--------------------------------------|-----------------|-----------------|----------------------------------------|
| `api/csiauth/me/`                    | ✗ 501           | ✓               | login simulation (Shiny)               |
| `api/registration/organization/`     | ✗ 501           | ✓               | `fetch_org_options()`                  |
| `api/registration/profile/`          | ✗ 501           | ✓               | `fetch_profiles()` / `fetch_profile()` |
| `api/warehouse/data-sources/{uuid}`  | ✓ emulated      | ✓               | —                                      |
| `api/warehouse/ingestion/primary/`   | ✓ emulated      | ✓               | —                                      |
| `api/warehouse/data-records`         | ✓ emulated      | ✓               | —                                      |

In short: the **warehouse** examples work in both modes, while the
**registration/auth** examples work only against the real API (`sandbox=False`).
For registration data in sandbox, use the `fetch_*` helpers, which read the
local dummy registry directly. The full sandbox workflow is documented in
**[Sandbox mode](sandbox.md)**.

## R request controls (0.2.1)

Starting in R 0.2.1, repeated athlete filters can be sent with
`query = list(subject = c(1L, 2L)), query_multi = "explode"`. Set
`retry_max_tries = 1L` for a write that must not be repeated automatically.
`retry_is_transient` optionally accepts an httr2 response predicate for read retries.

With `paginate = TRUE`, the client follows next links or advances limit/offset
using the returned count and actual page size. If `max_pages` is reached while
more records remain, the request fails rather than returning incomplete data.
These controls do not change the package's default sandbox routing.

The existing retry default remains three attempts. The new arguments are added
after the existing arguments, so existing positional calls remain compatible.
For pagination, `max_pages` still defaults to 50; increase it when more pages
are expected. Callers that previously accepted a truncated response must now
handle the error or increase the limit.


## Python request controls (0.5.1)

Python list values produce repeated query parameters:

```python
pages = csiapps.make_request(
    "api/warehouse/data-records",
    query={"source_uuid": source_uuid, "subject": [1, 2]},
    paginate=True,
    sandbox=False,
)
```

Pagination follows next links or uses count/offset when links are absent or
null. The request raises if `max_pages` would truncate the data, a page URL
repeats, or an empty page arrives before the advertised count is reached.
`fetch_profiles()` uses the same behavior; callers that previously accepted a
partial list with a warning must now handle the error or increase `max_pages`.

The default retry limit is still three attempts. Pass `retry_max_tries=1` for a
write that must not be repeated automatically. `retry_is_transient` optionally
accepts a predicate receiving an `httpx.Response`; explicit authentication
failures are never retried. Empty successful responses return `[]`, while empty
HTTP error responses raise. The two retry arguments are keyword-only, preserving
the existing positional arguments.
