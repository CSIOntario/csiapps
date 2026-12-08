# Sandbox mode

`csiapps` ships with a **local sandbox** that emulates the CSIAPPS data
warehouse and registration API entirely on your machine — no network, no
authentication, and no risk of writing test data to production. It runs the full
**schema → validate → ingest → retrieve** warehouse workflow and the
**register orgs → register athletes → fetch profiles** registration workflow,
using the *same* function calls your production app will use.

**Sandbox mode is enabled by default.** Every request routes to a local,
in-memory warehouse instead of the REST API, and every sandboxed call prints a
`csiapps sandbox:` message so it is always visible that no real API call was
made. When your app is ready, you disable sandbox mode at deployment time — with
no changes to your app code.

## What is real and what is dummy

Sandbox mode does not require credentials or a CSI login. Wrapped apps can
optionally use a developer token to show a real name in their header:

| Concern | In sandbox mode |
| --- | --- |
| **Login / `/me` identity** | No OAuth login is required. If you explicitly provide `CSIAPPS_ACCESS_TOKEN`, the wrapper may call the real `/me` endpoint to display your name. With no token, it skips that identity lookup. |
| **Sport organizations** | Dummy. Created locally with `create_sport_org()`. |
| **Athlete profiles** | Dummy. Created locally with `create_profile()`. |
| **Warehouse schemas & records** | Dummy. Registered and ingested into an in-memory warehouse; nothing leaves your machine. |

Sandbox registration and warehouse calls use local fixtures. The optional
`/me` header lookup is a real network request; leave `CSIAPPS_ACCESS_TOKEN`
unset or empty for an entirely credential-free sandbox run.

## Local apps and dummy test suites

Localhost does not select sandbox mode. `CSIAPPS_ENV=production`, an explicit
package setting, or a wrapper's `sandbox=False` can enable real login and data
requests while an app runs locally. Python dummy apps load `.env` during app
startup; their example files enable production mode.

For a credential-free Python Shiny dummy app, launch it with explicit sandbox
settings and an empty token:

```bash
CSIAPPS_ENV=sandbox CSIAPPS_ACCESS_TOKEN= .venv/bin/shiny run --reload --port 8000 app.py
```

`python selftest.py` runs the dummy's sandbox suite without loading `.env`.
The in-app sandbox board also preserves the viewer's existing login state.
The separate live board runs after real login and can perform a test-source
ingest round-trip when `CSIAPPS_TEST_SOURCE_UUID` is configured. See the
[release validation guide](releasing.md#2-validate-against-the-dummy-apps-locally)
for launch and test details.

## Enabling and disabling

`is_sandbox_mode()` reports whether the sandbox is on, and supplies the default
for the `sandbox` argument of every sandbox-aware function. Resolution order:

1. The explicit override, if set, always wins (R: the `csiapps.sandbox` option;
   Python: `set_sandbox_mode(...)`).
2. Otherwise `CSIAPPS_ENV` — only the exact value `"production"` disables it.
3. Otherwise, sandbox mode is **on**.

=== "R"

    ```r
    is_sandbox_mode()   # TRUE by default

    # Turn sandbox OFF (route to the production warehouse)
    options(csiapps.sandbox = FALSE)   # ...or set CSIAPPS_ENV=production

    # Turn sandbox back ON / restore the default
    options(csiapps.sandbox = NULL)
    ```

=== "Python"

    ```python
    csiapps.is_sandbox_mode()   # True by default

    # Turn sandbox OFF (route to the production warehouse)
    csiapps.set_sandbox_mode(False)   # ...or set CSIAPPS_ENV=production

    # Turn sandbox back ON / restore the default
    csiapps.set_sandbox_mode(None)
    ```

You can also override the global setting for a **single call** with the
`sandbox` argument, which every relevant function accepts:

=== "R"

    ```r
    # One real org lookup while the sandbox is otherwise on
    orgs <- fetch_org_options(sandbox = FALSE)
    ```

=== "Python"

    ```python
    # One real org lookup while the sandbox is otherwise on
    orgs = csiapps.fetch_org_options(sandbox=False)
    ```

!!! tip "Best practice for the sandbox → production transition"
    **Do not set the sandbox toggle in your app code** — rely on the default.
    Hard-coding sandbox *on* would override the deployer's attempt to turn it
    off, silently serving sandbox data in production. Turn it *off* only at
    deployment, in a location the deployer controls (R: `options(...)` in
    `global.R` / `Rprofile.site`; either language: `CSIAPPS_ENV=production` in
    the production environment). The same code then runs unchanged in both.

## The registration workflow

In sandbox mode the registration helpers read from a **local dummy registry**.
Seed it with `create_sport_org()` and `create_profile()`; the fetch helpers then
return dummy data in the same shape the real API uses.

### 1. Register sport organizations

`create_sport_org()` registers a dummy sport org. Its `name` becomes the sport
name of every athlete created under it. Omit the id to auto-generate an unused
one in `1:999`, or pin any positive integer up to 999. Ids must be unique.

=== "R"

    ```r
    # Auto-generated id
    org <- create_sport_org("Rowing Canada")
    org$id

    # ...or pin a specific id
    create_sport_org("Athletics Canada", id = 42L)
    ```

=== "Python"

    ```python
    # Auto-generated id
    org = csiapps.create_sport_org("Rowing Canada")
    org["id"]

    # ...or pin a specific id
    csiapps.create_sport_org("Athletics Canada", id=42)
    ```

Calling `create_sport_org()` outside sandbox mode warns and has no effect.

### 2. Register athletes under a sport org

`create_profile()` generates `n` random athlete profiles under an **existing**
sport org. Each profile is production-shaped, so downstream code sees the same
structure the real API returns. Supply explicit names (both vectors/lists, or
neither) or let them be generated.

=== "R"

    ```r
    # 5 athletes with unique random names (drawn from `babynames`)
    create_profile(5, org$id)

    # ...or supply explicit names
    create_profile(
      2, org$id,
      first_names = c("Ada", "Blair"),
      last_names  = c("Nkemelu", "Okafor")
    )
    ```

=== "Python"

    ```python
    # 5 athletes with unique random names (generated with `faker`)
    csiapps.create_profile(5, org["id"])

    # ...or supply explicit names
    csiapps.create_profile(
        2, org["id"],
        first_names=["Ada", "Blair"],
        last_names=["Nkemelu", "Okafor"],
    )
    ```

The org must already exist. Each athlete's sport id is the `sport_org_id`, which
is the field the `sport_org_id` filter matches in `fetch_profiles`.

### 3. Fetch orgs and athlete profiles

The same fetch helpers your production app uses read the registry back.
`fetch_org_options()` returns choices for a select input, and `fetch_profiles()`
returns athletes, optionally filtered by organisation (**only the
`sport_org_id` filter is honoured in the sandbox**).

=== "R"

    ```r
    fetch_org_options()   # list(list(label = "Rowing Canada", value = 123L), ...)

    # All dummy athletes
    profiles <- fetch_profiles()

    # Athletes for one organisation
    profiles <- fetch_profiles(filters = list(sport_org_id = org$id))

    # A single athlete by id (NULL if none registered)
    fetch_profile(profile_id = 1L)
    ```

=== "Python"

    ```python
    csiapps.fetch_org_options()   # {123: "Rowing Canada", ...}

    # All dummy athletes
    profiles = csiapps.fetch_profiles()

    # Athletes for one organisation
    profiles = csiapps.fetch_profiles(filters={"sport_org_id": org["id"]})

    # A single athlete by id (None if none registered)
    csiapps.fetch_profile(1)
    ```

!!! note
    Only warehouse endpoints are routed through `make_request()`. Calling
    `make_request("api/registration/...")` in the sandbox raises a 501 — use the
    `fetch_*` helpers above, which read the dummy registry instead.

## The data warehouse workflow

The sandbox emulates three warehouse endpoints through the ordinary
`make_request()` interface, validating records against a registered JSON schema
and storing accepted payloads locally.

### 1. Register a data source (schema)

!!! note "You never handle the real data source uuid"
    In production a CSIAPPS insider provisions the warehouse and supplies the
    source uuid through a `SOURCE_UUID` environment variable. Reference the
    source **only** from the environment — never a hard-coded uuid — so the same
    code runs in development and production. In development set `SOURCE_UUID`
    yourself to any throwaway placeholder; the sandbox accepts any identifying
    string.

The schema may be an object, a JSON string, or a path to a JSON file.

=== "R"

    ```r
    Sys.setenv(SOURCE_UUID = "dev-placeholder")

    schema <- '{
      "type": "object",
      "required": ["id", "firstName", "lastName"],
      "properties": {
        "id":        {"type": "string"},
        "firstName": {"type": "string"},
        "lastName":  {"type": "string"},
        "age":       {"type": "integer"},
        "telephone": {"type": "string", "minLength": 10}
      }
    }'

    register_sandbox_schema(Sys.getenv("SOURCE_UUID"), schema)
    ```

=== "Python"

    ```python
    import os
    os.environ["SOURCE_UUID"] = "dev-placeholder"

    schema = {
        "type": "object",
        "required": ["id", "firstName", "lastName"],
        "properties": {
            "id":        {"type": "string"},
            "firstName": {"type": "string"},
            "lastName":  {"type": "string"},
            "age":       {"type": "integer"},
            "telephone": {"type": "string", "minLength": 10},
        },
    }

    csiapps.register_sandbox_schema(os.environ["SOURCE_UUID"], schema)
    ```

You can retrieve the registered schema back through the same call production
uses — nested under `head_primary_definition.schema`, exactly like the real API
(see the [REST API](rest-api.md) article).

### 2. Prepare and ingest records

Records must comply with the schema; the sandbox validates every record before
accepting it, stores accepted payloads in memory, and writes a JSON copy to disk
for inspection.

=== "R"

    ```r
    records <- list(
      list(id = "xxxx", firstName = "John", lastName = "Doe",   age = 30, telephone = "1234567890"),
      list(id = "yyyy", firstName = "Jane", lastName = "Smith", age = 25, telephone = "0987654321")
    )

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
    records = [
        {"id": "xxxx", "firstName": "John", "lastName": "Doe",   "age": 30, "telephone": "1234567890"},
        {"id": "yyyy", "firstName": "Jane", "lastName": "Smith", "age": 25, "telephone": "0987654321"},
    ]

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

Records that fail schema validation are **rejected** with an error naming which
records failed and why — so you exercise the same failure handling as
production:

=== "R"

    ```r
    # Missing the required `id` field -> rejected before anything is stored
    bad <- list(list(firstName = "No", lastName = "Id"))
    make_request(
      endpoint = "api/warehouse/ingestion/primary/",
      method   = "POST",
      body     = list(source = Sys.getenv("SOURCE_UUID"), records = bad, subject_field = "id")
    )
    #> Error: ... validation failed for record(s) 1 ...
    ```

=== "Python"

    ```python
    # Missing the required "id" field -> rejected before anything is stored
    bad = [{"firstName": "No", "lastName": "Id"}]
    csiapps.make_request(
        "api/warehouse/ingestion/primary/",
        method="POST",
        body={"source": os.environ["SOURCE_UUID"], "records": bad, "subject_field": "id"},
    )
    # RuntimeError: ... validation failed for record(s) 1 ...
    ```

### 3. Pull records back

Retrieval is a `GET` on the data-records endpoint; the only required query
parameter is `source_uuid`. Set pagination on to return all matching records
(the sandbox returns a single page, mirroring the paginated shape).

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

Each record is wrapped in the same envelope the real API uses (`id`,
`dataset_uuid`, `data`, `subject`, `created_at`, `updated_at`). If a record's
`subject_field` value matches an athlete registered with `create_profile()`, the
sandbox resolves `subject` to that athlete; otherwise it is null. Resolution
happens at **read time**, so athletes registered *after* ingestion backfill on
the next read.

## Inspecting and resetting

Accepted payloads are written as pretty-printed JSON, one folder per data
source, so you can inspect the exact JSON that would have been sent to the API.
Clear a single source or the whole sandbox to reset state between tests.

=== "R"

    ```r
    browse_sandbox(Sys.getenv("SOURCE_UUID"))  # open the payload folder
    browse_sandbox()                           # open the sandbox root

    clear_sandbox(Sys.getenv("SOURCE_UUID"))   # clear one source
    clear_sandbox()                            # clear everything
    ```

=== "Python"

    ```python
    csiapps.browse_sandbox(os.environ["SOURCE_UUID"])  # open the payload folder
    csiapps.browse_sandbox()                           # open the sandbox root

    csiapps.clear_sandbox(os.environ["SOURCE_UUID"])   # clear one source
    csiapps.clear_sandbox()                            # clear everything
    ```

Sandbox state lasts only for the session.

## A complete end-to-end example

Registration and warehouse workflows in a local script follow below. For the
optional real `/me` lookup, set `CSIAPPS_INSTITUTE` in the environment to the
institute that issued your token.

=== "R"

    ```r
    library(csiapps)

    # 1. (Optional) simulate login for a wrapped app's /me header
    Sys.setenv(CSIAPPS_ACCESS_TOKEN = "your-dev-access-token")
    check_secrets()

    # 2. Point the app at a placeholder source
    Sys.setenv(SOURCE_UUID = "dev-placeholder")

    # 3. Seed the registration registry
    org <- create_sport_org("Rowing Canada")
    create_profile(3, org$id, first_names = c("Ada", "Blair", "Cai"),
                              last_names  = c("Nkemelu", "Okafor", "Zhang"))

    # 4. Read it back like production
    athletes <- fetch_profiles(filters = list(sport_org_id = org$id))

    # 5. Register a schema and ingest records keyed to those athletes
    register_sandbox_schema(Sys.getenv("SOURCE_UUID"), '{
      "type": "object",
      "required": ["athlete_id", "weight"],
      "properties": {"athlete_id": {"type": "integer"}, "weight": {"type": "number"}}
    }')

    make_request(
      endpoint = "api/warehouse/ingestion/primary/",
      method   = "POST",
      body = list(
        source        = Sys.getenv("SOURCE_UUID"),
        records       = list(
          list(athlete_id = athletes[[1]]$id, weight = 72.5),
          list(athlete_id = athletes[[2]]$id, weight = 68.1)
        ),
        subject_field = "athlete_id"
      )
    )

    # 6. Pull the records back; subjects resolve to the registered athletes
    make_request(
      endpoint = "api/warehouse/data-records",
      query    = list(source_uuid = Sys.getenv("SOURCE_UUID")),
      paginate = TRUE
    )

    # 7. Reset when done
    clear_sandbox()
    ```

=== "Python"

    ```python
    import os
    import csiapps

    # 1. (Optional) simulate login for a wrapped app's /me header
    os.environ["CSIAPPS_ACCESS_TOKEN"] = "your-dev-access-token"
    csiapps.check_secrets()

    # 2. Point the app at a placeholder source
    os.environ["SOURCE_UUID"] = "dev-placeholder"

    # 3. Seed the registration registry
    org = csiapps.create_sport_org("Rowing Canada")
    csiapps.create_profile(3, org["id"], first_names=["Ada", "Blair", "Cai"],
                           last_names=["Nkemelu", "Okafor", "Zhang"])

    # 4. Read it back like production
    athletes = csiapps.fetch_profiles(filters={"sport_org_id": org["id"]})

    # 5. Register a schema and ingest records keyed to those athletes
    csiapps.register_sandbox_schema(os.environ["SOURCE_UUID"], {
        "type": "object",
        "required": ["athlete_id", "weight"],
        "properties": {"athlete_id": {"type": "integer"}, "weight": {"type": "number"}},
    })

    csiapps.make_request(
        "api/warehouse/ingestion/primary/",
        method="POST",
        body={
            "source": os.environ["SOURCE_UUID"],
            "records": [
                {"athlete_id": athletes[0]["id"], "weight": 72.5},
                {"athlete_id": athletes[1]["id"], "weight": 68.1},
            ],
            "subject_field": "athlete_id",
        },
    )

    # 6. Pull the records back; subjects resolve to the registered athletes
    csiapps.make_request(
        "api/warehouse/data-records",
        query={"source_uuid": os.environ["SOURCE_UUID"]},
        paginate=True,
    )

    # 7. Reset when done
    csiapps.clear_sandbox()
    ```

When deployed, disable sandbox mode and let CSIAPPS set `SOURCE_UUID` to the real
warehouse uuid — the app code above is **unchanged**. The schema registration in
step 5 is development-only scaffolding; in production the schema already lives in
the remote warehouse.

## Worked example: integrating third-party vendor data

A common real task is joining a **third-party vendor's** data — a testing
platform, a wearable, a lab system — onto CSIAPPS athletes. CSI Ontario
maintains an **AMS_mapping** data source whose records link each CSIAPPS athlete
(`id`) to that athlete's profile in a vendor system (`vendor_profile_id`,
`vendor_profile_name`). A consumer app reads AMS_mapping to translate the
vendor's own ids into canonical CSIAPPS athlete ids.

In production the warehouse stores append-only mapping history and response
metadata. Consumer apps need only the current four-column mapping, so
`fetch_ams_mapping()` hides that difference: in the sandbox it returns the
simple current mapping you ingest; in production it flattens the full response,
keeps the latest record per mapping identity, and removes inactive mappings.

!!! note
    Steps 1–2 below (dummy athletes, schema, ingestion) are **development-only
    scaffolding**. In production the AMS_mapping source is already populated
    upstream; only the read-and-join in step 3 is real app code, and it ships
    **unchanged**. Give each source its own descriptively-named environment
    variable (here `AMS_MAPPING_UUID`) rather than a generic `SOURCE_UUID`.

### 1. Create dummy athletes and note their ids

The `id` column of your mapping must match real athlete ids. In the sandbox
those come from `create_profile()`, which assigns ids in insertion order.

=== "R"

    ```r
    Sys.setenv(AMS_MAPPING_UUID = "dev-ams-mapping")

    org <- create_sport_org("Rowing Canada")
    create_profile(3, org$id,
                   first_names = c("Ada", "Blair", "Cai"),
                   last_names  = c("Nkemelu", "Okafor", "Zhang"))

    athletes <- fetch_profiles(filters = list(sport_org_id = org$id))
    vapply(athletes, function(p) p$id, integer(1))   # e.g. 1 2 3
    ```

=== "Python"

    ```python
    os.environ["AMS_MAPPING_UUID"] = "dev-ams-mapping"

    org = csiapps.create_sport_org("Rowing Canada")
    csiapps.create_profile(3, org["id"],
                           first_names=["Ada", "Blair", "Cai"],
                           last_names=["Nkemelu", "Okafor", "Zhang"])

    athletes = csiapps.fetch_profiles(filters={"sport_org_id": org["id"]})
    [p["id"] for p in athletes]   # e.g. [1, 2, 3]
    ```

### 2. Register a simple AMS_mapping schema and ingest the current mapping

The mapping bridges two id systems: `id` is the CSIAPPS athlete id (matching the
dummy profiles above), and `vendor_profile_id` is the athlete's id in **your**
vendor system — a real value from your data. The sandbox schema intentionally
contains only the four columns consumer apps use; it does not reproduce the
production warehouse's `active` history or response metadata. Ingest with
`subject_field = "id"` so each row links to its dummy CSIAPPS athlete.

=== "R"

    ```r
    mapping_schema <- list(
      type = "object",
      additionalProperties = FALSE,
      required = as.list(c("id", "vendor", "vendor_profile_id",
                           "vendor_profile_name")),
      properties = list(
        id                  = list(type = "number"),
        vendor              = list(type = "string"),
        vendor_profile_id   = list(type = "string"),
        vendor_profile_name = list(type = "string")
      )
    )
    register_sandbox_schema(Sys.getenv("AMS_MAPPING_UUID"), mapping_schema)

    mapping <- list(
      list(id = 1, vendor = "VendorX", vendor_profile_id = "VX-8841",
           vendor_profile_name = "Ada N."),
      list(id = 2, vendor = "VendorX", vendor_profile_id = "VX-8842",
           vendor_profile_name = "Blair O."),
      list(id = 3, vendor = "VendorX", vendor_profile_id = "VX-9001",
           vendor_profile_name = "Cai Z.")
    )

    make_request(
      endpoint = "api/warehouse/ingestion/primary/",
      method   = "POST",
      body = list(source = Sys.getenv("AMS_MAPPING_UUID"),
                  records = mapping, subject_field = "id")
    )
    ```

=== "Python"

    ```python
    mapping_schema = {
        "type": "object",
        "additionalProperties": False,
        "required": ["id", "vendor", "vendor_profile_id", "vendor_profile_name"],
        "properties": {
            "id": {"type": "number"},
            "vendor": {"type": "string"},
            "vendor_profile_id": {"type": "string"},
            "vendor_profile_name": {"type": "string"},
        },
    }
    csiapps.register_sandbox_schema(os.environ["AMS_MAPPING_UUID"], mapping_schema)

    mapping = [
        {"id": 1, "vendor": "VendorX", "vendor_profile_id": "VX-8841",
         "vendor_profile_name": "Ada N."},
        {"id": 2, "vendor": "VendorX", "vendor_profile_id": "VX-8842",
         "vendor_profile_name": "Blair O."},
        {"id": 3, "vendor": "VendorX", "vendor_profile_id": "VX-9001",
         "vendor_profile_name": "Cai Z."},
    ]

    csiapps.make_request(
        "api/warehouse/ingestion/primary/",
        method="POST",
        body={"source": os.environ["AMS_MAPPING_UUID"],
              "records": mapping, "subject_field": "id"},
    )
    ```

Keep `vendor_profile_id` a **string** (vendor id formats vary). If you are
loading the mapping from a CSV, read that column as text before building the
records.

### 3. Fetch the current mapping and join your vendor data

Set `AMS_MAPPING_UUID` to the UUID of the AMS mapping data source before
calling `fetch_ams_mapping()`. The function uses this environment variable
when `source_uuid` is not supplied and returns `id`, `vendor`,
`vendor_profile_id`, and `vendor_profile_name`. It stops with a clear error if
the UUID is missing or empty.

In production, `fetch_ams_mapping()` fetches the data-source records and
flattens and cleans the warehouse response so the result contains the most
up-to-date mapping. In sandbox mode, it returns the four columns you ingested
directly. The returned mapping is ready to join to vendor data by
`vendor_profile_id`.

=== "R"

    ```r
    mapping <- fetch_ams_mapping()
    mapping <- mapping[mapping$vendor == "VendorX", ]

    # your REAL third-party data, keyed by the vendor's own id
    vendor_data <- data.frame(
      vendor_profile_id = c("VX-8841", "VX-8842", "VX-9001"),
      resting_hr        = c(52, 58, 49),
      stringsAsFactors  = FALSE
    )

    joined <- merge(vendor_data, mapping, by = "vendor_profile_id")
    joined$athlete <- vapply(joined$id, function(i) {
      p <- fetch_profile(profile_id = i)
      paste(p$person$first_name, p$person$last_name)
    }, character(1))
    joined
    ```

=== "Python"

    ```python
    import pandas as pd

    mapping = csiapps.fetch_ams_mapping()
    mapping = mapping[mapping["vendor"] == "VendorX"]

    # your REAL third-party data, keyed by the vendor's own id
    vendor_data = pd.DataFrame({
        "vendor_profile_id": ["VX-8841", "VX-8842", "VX-9001"],
        "resting_hr": [52, 58, 49],
    })

    joined = vendor_data.merge(mapping, on="vendor_profile_id")
    joined["athlete"] = [
        " ".join([(p := csiapps.fetch_profile(i))["person"]["first_name"],
                  p["person"]["last_name"]])
        for i in joined["id"]
    ]
    joined
    ```

### Going to production

Disable sandbox mode and ensure `AMS_MAPPING_UUID` contains the real AMS
mapping data-source UUID. The same `fetch_ams_mapping()` call will then return
the cleaned, current production mapping.

## Limitations

The sandbox faithfully simulates the *schema contract*, not the warehouse.
Anything that depends on server-side state will differ from production:

- **Validation parity is approximate.** The sandbox validates records against
  the JSON Schema only (R: Ajv via `jsonvalidate`; Python: `jsonschema`,
  Draft 7), catching the most common failures. The real server additionally
  enforces things the schema cannot express — `subject_field` resolution against
  registered profiles, duplicate/dataset handling, and token permissions — and
  validators differ on edge cases (e.g. `format` enforcement). Passing sandbox
  validation is *necessary but not sufficient* for production acceptance.
- **`subject` linkage is emulated only for registered athletes.** On retrieval
  the sandbox resolves each record's `subject_field` value against athletes
  created with `create_profile()`, returning the matched athlete or null.
  Production would reject an unresolved subject; the sandbox accepts it silently.
- **Only warehouse endpoints go through `make_request()`.** Registration
  endpoints raise a 501; use the `fetch_*` helpers. Any other endpoint is
  unsupported.
