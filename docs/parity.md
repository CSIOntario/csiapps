# Parity checklist

This page is a translation guide for the operational parity between the R and
Python versions of `csiapps`. Each row is a capability; the R and Python columns
give the function(s) that provide it. An empty cell marks a capability that
exists in only one language (see the notes below for why).

The packages provide corresponding core API and sandbox capabilities. Framework
coverage, helper functions, and some authentication behavior differ as recorded
below and under [Intentional divergences](#intentional-divergences).

## Configuration

| Capability | R | Python |
|---|---|---|
| Set the target institute | `CSIAPPS_INSTITUTE` environment variable | `CSIAPPS_INSTITUTE` environment variable |
| Check whether sandbox mode is on | `is_sandbox_mode()` | `is_sandbox_mode()` |
| Force sandbox mode on/off | `options(csiapps.sandbox = )` | `set_sandbox_mode()` |
| Check auth environment / secrets | `check_secrets()` | `check_secrets()` |

## REST API client

| Capability | R | Python |
|---|---|---|
| Authenticated request to any endpoint | `make_request()` | `make_request()` |
| Fetch the current four-column AMS mapping | `fetch_ams_mapping()` | `fetch_ams_mapping()` |
| Fetch organisation options | `fetch_org_options()` | `fetch_org_options()` |
| Fetch profiles (auto-paginating) | `fetch_profiles()` | `fetch_profiles()` |
| Fetch a single profile by id | `fetch_profile()` | `fetch_profile()` |
| Helper endpoint defaults | R 0.3.0: v2 | Python 0.5.1: unversioned |
| Flatten a profile into a table row |  | `flatten_profile()` |

## Sandbox

| Capability | R | Python |
|---|---|---|
| Register a JSON schema for a source | `register_sandbox_schema()` | `register_sandbox_schema()` |
| Create a dummy sport organization | `create_sport_org()` | `create_sport_org()` |
| Create dummy athlete profiles | `create_profile()` | `create_profile()` |
| Clear sandbox state | `clear_sandbox()` | `clear_sandbox()` |
| Open the sandbox payload folder | `browse_sandbox()` | `browse_sandbox()` |

## Shiny app wrappers

| Capability | R | Python |
|---|---|---|
| Wrap app UI (navbar/footer/auth status) | `ui_wrapper()` | `csiapps.shiny.ui_wrapper()` |
| Wrap app server (OAuth2 / sandbox login) | `server_wrapper()` | `csiapps.shiny.server_wrapper()` |
| Reactive login guard | `token_ready()` | `token_ready()` |
| Make globals visible to the server | `global_wrapper()` |  |

## Quarto documents

Both languages use the same `csiapps-quarto` extension and YAML. R places
`quarto_setup()` in Quarto's native `server.R`; Quarto generates the
corresponding Python app runtime from the Python document.

| Capability | R | Python |
|---|---|---|
| Attach CSI authentication | `quarto_setup()` | `csiapps.quarto.quarto_setup()` |
| Install runtime dependency | Included with the R package | `csiapps[quarto]` |
| Per-viewer session token | Existing Shiny session token | Existing Shiny session token |

## Dash app wrappers (Python only)

Dash is a Python framework with no R counterpart, so these have no R column. See
the [Dash apps](dash-apps.md) tutorial.

| Capability | R | Python |
|---|---|---|
| Wrap app layout (navbar/footer/auth status) |  | `csiapps.dash.layout_wrapper()` |
| Install the auth guard + OAuth routes |  | `csiapps.dash.attach()` |

## Streamlit app wrappers (Python only)

Streamlit is a Python framework with no R counterpart. See the
[Streamlit apps](streamlit-apps.md) tutorial.

| Capability | R | Python |
|---|---|---|
| Authenticate, then render navbar, footer, auth status, and sandbox banner |  | `csiapps.streamlit.page_wrapper()` |

## Intentional divergences

These are the only differences in the public surface, and each exists for a
concrete reason:

- **Helper endpoint defaults differ by release.** R 0.3.0 uses v2 for user-info,
  Registration helpers, and AMS mapping. Python 0.5.1 keeps unversioned defaults.
  Generic `make_request()` calls in both languages use the supplied path; see
  [R 0.3.0 migration](rest-api.md#r-030-api-v2-migration).
- **`global_wrapper()` is R-only.** It evaluates a code block in R's global
  environment so top-level objects are reachable from the `server` function — an
  R Shiny scoping concern. In Shiny for Python a module-level assignment is
  already captured by the server closure, so no equivalent is needed.
- **`flatten_profile()` is Python-only.** Shiny for Python's `render.data_frame`
  rejects the nested dicts `fetch_profiles()` returns, so this helper flattens
  one profile into scalar fields for a table. R users flatten inline with
  `data.frame()` / `do.call(rbind, ...)`, so no dedicated helper ships in R.
- **Python splits the framework wrappers into a submodule + optional extra.**
  The optional-framework split began in Python 0.3.0. Current wrappers live in
  `csiapps.shiny` (Shiny), `csiapps.dash` (Dash), `csiapps.streamlit` (Streamlit), and
  `csiapps.quarto` (Quarto), each behind its own extra (`csiapps[shiny]` /
  `csiapps[dash]` / `csiapps[streamlit]` / `csiapps[quarto]`); the
  core imports no web framework. R keeps `ui_wrapper()` /
  `server_wrapper()` on the package namespace, since R has no equivalent notion of
  optional install extras. See [Migrating Python apps](migrating.md).

Beyond the public surface, a few behaviours differ by language idiom or as a
deliberate hardening — same capability, adapted shape:

- **Sandbox toggle mechanism.** R uses the `csiapps.sandbox` **option**
  (`options(csiapps.sandbox = FALSE)`); Python has no options system, so it uses
  the `set_sandbox_mode()` function. Both also respect `CSIAPPS_ENV=production`.
- **`fetch_org_options()` return shape.** R returns `label`/`value` pairs for
  `selectInput()`; Python returns a `{value: label}` dict for
  `ui.input_select(choices = )`. Same data, framework-native shape.
- **`fetch_profile()` argument order.** R is `fetch_profile(token, profile_id)`;
  Python puts the required argument first: `fetch_profile(profile_id, token)`.
  Equivalent when called by keyword.
- **Schema validator engine.** Sandbox ingestion validates with Ajv (via
  `jsonvalidate`) in R and `jsonschema` (Draft 7) in Python. Error wording and
  some `format`-keyword edge cases differ.
- **`fetch_profiles()` pagination guard.** Python 0.5.1 raises an error if a
  page limit, repeated URL, or premature empty page would return incomplete
  results. R 0.2.1 follows `next` links or count/offset responses; its profile
  helper has no user-configurable page bound. Both generic `make_request()`
  clients raise an error when their configured page bound would truncate data.
- **Per-session token storage.** Both packages store the logged-in user's access
  token per session (never a process-global) and resolve it reactively, so
  `make_request()` / `fetch_*()` gate themselves until login completes and
  re-run automatically once it does. R keeps the token in a `reactiveVal` on
  `session$userData`; Python Shiny keeps it in a `reactive.value` keyed on the
  session, and Streamlit keeps it in its server-side session, while Dash uses a
  signed, HTTP-only per-browser cookie. Streamlit's browser cookie contains only
  a short-lived OAuth nonce.
  R additionally seeds the `CSIAPPS_ACCESS_TOKEN` environment variable with a
  non-secret placeholder so older apps that guard on
  `nzchar(Sys.getenv("CSIAPPS_ACCESS_TOKEN"))` keep working; Python needs no such
  shim, as it never wrote the token to the environment. See
  [Authentication and data access](shiny-apps.md#authentication-and-data-access).

## Request compatibility: R 0.2.1 and Python 0.5.1 {#r-021-request-compatibility}

R 0.2.1 adds `query_multi`, `retry_max_tries` and
`retry_is_transient` options to `make_request()`. It supports count/offset
pagination when next links are absent or null and raises an error when
`max_pages` would truncate a response. Existing scalar-query and retry defaults
remain available; writes can opt out of automatic retries with
`retry_max_tries = 1`. Python 0.5.1 provides `retry_max_tries` and
`retry_is_transient` too; its predicate receives an `httpx.Response`. Python
uses native list-valued query arguments, such as `query={"subject": [1, 2]}`,
for repeated parameters, so it does not need R's `query_multi` option.

R browser sessions use their own token exclusively; the environment-token
fallback applies outside Shiny. Rejected session tokens clear authentication.
Public PKCE clients omit Basic authentication when no client secret is configured.
Python 0.5.1 applies the same session-token isolation and public PKCE behavior
across Shiny, Dash, Streamlit, and Quarto. Dash and Streamlit retain their
separate session-key requirement. Python also recognizes a 403 whose JSON
`detail` is exactly `Authentication credentials were not provided.` or
`Invalid token.` as authentication rejection; permission and active-profile
403 responses preserve the session. R's rejection handling currently uses 401.

## Function reference

- **R:** [R reference](https://csiontario.github.io/csiapps-r/reference/) (pkgdown)
- **Python:** [Python reference](api.md) (on this site)
