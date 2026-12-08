# Migrating Python apps

For the current release, start with [Updating to Python 0.5.1](#updating-to-python-051).
If your app uses a version before 0.3.0, also apply the install and import changes
below. The examples in the first sections explain that earlier transition.

Python **0.3.0** makes the web frameworks optional. Earlier versions installed
Shiny as a hard dependency and exported `ui_wrapper` / `server_wrapper` from the
top-level package, so a bare `pip install csiapps` was enough and
`from csiapps import ui_wrapper` worked. As of 0.3.0 the core (ingestion, auth,
the API client, and the sandbox) depends on **no** web framework, and each
framework's wrappers install and import separately.

!!! info "This page is Python-only"
    The **R** package is unaffected: `ui_wrapper()` and `server_wrapper()` are
    still exported directly, and there is no install extra to add. If your app is
    in R, there is nothing to change.

!!! warning "Breaking change"
    A pre-0.3 Shiny app will break on upgrade in two ways until you make the two
    edits below: `pip install csiapps` no longer installs Shiny, and
    `from csiapps import ui_wrapper, server_wrapper` no longer resolves.

## What you need to change

Exactly two things — the install, and the import. **Your app logic does not
change.**

| | Before (≤ 0.2.x) | After (0.3.0) |
|---|---|---|
| Install | `pip install csiapps` | `pip install 'csiapps[shiny]'` |
| Import the wrappers | `from csiapps import ui_wrapper, server_wrapper` | `from csiapps.shiny import ui_wrapper, server_wrapper` |
| Everything else (`make_request`, `fetch_*`, `token_ready`, sandbox helpers) | `from csiapps import ...` | **unchanged** |

### 1. Add the `shiny` extra to your dependencies

Wherever your app declares `csiapps`, add the `[shiny]` extra so Shiny is
installed alongside it.

=== "requirements.txt"

    ```diff
    - csiapps
    + csiapps[shiny]
    ```

    If you previously pinned Shiny yourself, you can drop that line and let the
    extra pull the right version:

    ```diff
    - csiapps
    - shiny
    + csiapps[shiny]
    ```

=== "pyproject.toml"

    ```diff
      dependencies = [
    -     "csiapps",
    +     "csiapps[shiny]",
      ]
    ```

=== "Posit Connect Cloud"

    Connect Cloud installs from your app's `requirements.txt` (or a pinned
    `manifest.json`). Update that file the same way — change `csiapps` to
    `csiapps[shiny]` — and redeploy so the build environment reinstalls with the
    extra.

### 2. Import the wrappers from `csiapps.shiny`

Only the two wrapper imports move. Change:

```diff
- from csiapps import ui_wrapper, server_wrapper
+ from csiapps.shiny import ui_wrapper, server_wrapper
```

If your code called them as attributes of the package
(`csiapps.ui_wrapper(...)`), import them from the submodule instead and call them
by name:

```diff
- app = App(csiapps.ui_wrapper(app_ui), csiapps.server_wrapper(server))
+ from csiapps.shiny import ui_wrapper, server_wrapper
+ app = App(ui_wrapper(app_ui), server_wrapper(server))
```

## Before and after

When deploying with the current package, set `CSIAPPS_INSTITUTE` in the app
environment before launch.

=== "Before (≤ 0.2.x)"

    ```python
    from shiny import App, reactive, render, ui
    import csiapps

    app_ui = csiapps.ui_wrapper(
        ui.input_select("org", "Organisation", choices={}),
        ui.output_ui("athletes"),
    )

    def server(input, output, session):
        @reactive.effect
        def _load_orgs():
            ui.update_select("org", choices=csiapps.fetch_org_options())

    app = App(app_ui, csiapps.server_wrapper(server))
    ```

=== "After (0.3.0)"

    ```python
    from shiny import App, reactive, render, ui
    import csiapps
    from csiapps.shiny import ui_wrapper, server_wrapper

    app_ui = ui_wrapper(
        ui.input_select("org", "Organisation", choices={}),
        ui.output_ui("athletes"),
    )

    def server(input, output, session):
        @reactive.effect
        def _load_orgs():
            ui.update_select("org", choices=csiapps.fetch_org_options())

    app = App(app_ui, server_wrapper(server))
    ```

Only the added import and the two call sites differ. The API client, the sandbox
helpers, the reactive login gating, and `token_ready()` all behave exactly as
before.

## What did not change in 0.3.0

- **The core API.** `make_request`, `fetch_org_options`, `fetch_profiles`,
  `fetch_profile`, `flatten_profile`, `token_ready`,
  `set_sandbox_mode`, `is_sandbox_mode`, and the sandbox CRUD helpers are all
  still imported from the top-level `csiapps` package, with identical behaviour.
- **Sandbox mode is still the default**, and the per-session token gating that
  lets `fetch_*()` wait for login is unchanged (see
  [Shiny apps → Authentication and data access](shiny-apps.md#authentication-and-data-access)).
- **`check_secrets()` and the OAuth2 environment variables** are the same.

## Bonus: pure-ingestion scripts get lighter

A script that only ingests or reads warehouse data — no UI at all — no longer
pulls in a web framework. Keep the bare install:

```bash
pip install csiapps        # no Shiny, Dash, or Streamlit
```

```python
import csiapps

csiapps.set_sandbox_mode(False)
records = csiapps.make_request("api/warehouse/data-records",
                               query={"source_uuid": "my-source"})
```

This is a strict improvement over ≤ 0.2.x, where every install dragged in Shiny.

## Building a Dash or Streamlit app instead?

Dash and Streamlit have their own symmetric extras and submodules. A Streamlit
app installs `csiapps[streamlit]` and imports `page_wrapper` from
`csiapps.streamlit`. Each app installs only its framework and none is required
by the core. See the [Dash apps](dash-apps.md) or
[Streamlit apps](streamlit-apps.md) tutorial.

## Updating to Python 0.5.1

For apps already using 0.3.0 or later, framework imports and install extras stay
the same. Pin the extra for the framework your app uses, for example
`csiapps[shiny]==0.5.1`; the other choices are `[dash]`, `[streamlit]`, and `[quarto]`.
See the [release notes](release-notes.md#python-051) for the published release.
Review these behavior changes when upgrading:

- A production browser uses its own token exclusively. Environment tokens no
  longer authenticate a signed-out browser; scripts and explicit sandbox
  seeding can still use `CSIAPPS_ACCESS_TOKEN`.
- API rejection clears only the matching session and offers sign-in again.
  Python recognizes 401 and the API's explicit authentication-related 403
  messages; ordinary permission and active-profile 403 responses preserve the
  session. Logout and failed login offer manual retry. Clear app-specific
  caches when authentication is lost and scope them to the current user.
- Pagination raises on incomplete results instead of returning a truncated
  list with a warning. Increase `max_pages` or handle the error explicitly.
  Use `query={"subject": [1, 2]}` for repeated filters and
  `retry_max_tries=1` for writes that must not be retried.
- Public PKCE clients may omit `CSIAPPS_CLIENT_SECRET`. Dash and Streamlit
  still require their independent `CSIAPPS_SECRET_KEY`.
- Shiny and Quarto login supports Shiny 1.9's concurrent reactive effects.
  Signing out also discards a token exchange that is still in flight, so a late
  response cannot sign the viewer back in.
- Refresh the shared Quarto extension and re-render documents for callback
  query cleanup. Python does not duplicate the extension's browser runtime.

## Checklist for apps using versions before 0.3.0 {#checklist}

- [ ] Changed `csiapps` → `csiapps[shiny]` in every dependency manifest
      (`requirements.txt`, `pyproject.toml`, and any deployment/`manifest.json`).
- [ ] Changed `from csiapps import ui_wrapper, server_wrapper` →
      `from csiapps.shiny import ui_wrapper, server_wrapper`.
- [ ] Replaced any `csiapps.ui_wrapper(...)` / `csiapps.server_wrapper(...)`
      attribute calls with the submodule imports.
- [ ] Reinstalled (`pip install -e .` or `pip install -r requirements.txt`) and
      confirmed the app starts.
- [ ] Redeployed so the build environment picks up the `[shiny]` extra.

## Validation when updating to 0.5.1

- [ ] Pin the matching framework extra to `0.5.1` and reinstall it in a clean
      environment matching your deployment Python version.
- [ ] Run existing app tests and sandbox checks without credentials. If a test
      sets only `CSIAPPS_ACCESS_TOKEN`, check whether it is simulating a script
      or a browser: production browsers require their own session token.
- [ ] Check sign-in, protected data, sign-out, and sign-in again in the deployed
      app. Verify session expiry recovery and ordinary permission-error handling.
- [ ] Handle incomplete-pagination errors and review retries on writes.
- [ ] Scope cached data to the current viewer and clear it when their identity
      is lost. Refresh the shared extension when updating a Quarto document.
