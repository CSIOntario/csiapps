# Python API reference

The framework-independent API exported from the top-level `csiapps` Python
package, plus the app wrappers in the `csiapps.shiny`, `csiapps.dash`,
`csiapps.streamlit`, and `csiapps.quarto` submodules (installed with the matching
optional extra).
For the R package, see the
[R reference](https://csiontario.github.io/csiapps-r/reference/) (pkgdown); for
how the two map onto each other, see the [parity checklist](parity.md).

## Configuration

Set `CSIAPPS_INSTITUTE` in the deployment or local process environment. The
accepted values are `csipacific`, `csiontario`, and `csiatlantic`. Set it before
starting the app or making live API calls.

::: csiapps.config.is_sandbox_mode
::: csiapps.config.set_sandbox_mode

## Authentication

::: csiapps.auth.check_secrets

## Client

::: csiapps.client.AuthenticationError
::: csiapps.client.make_request
    options:
      docstring_options:
        warn_missing_types: false
::: csiapps.client.fetch_ams_mapping
::: csiapps.client.fetch_org_options
::: csiapps.client.fetch_profiles
::: csiapps.client.fetch_profile
::: csiapps.client.flatten_profile
::: csiapps.client.token_ready

## Sandbox

::: csiapps.sandbox.register_sandbox_schema
::: csiapps.sandbox.create_sport_org
::: csiapps.sandbox.create_profile
::: csiapps.sandbox.clear_sandbox
::: csiapps.sandbox.browse_sandbox

## Shiny app wrappers

Import these from `csiapps.shiny` (requires the `csiapps[shiny]` extra).

::: csiapps.shiny.ui_wrapper
::: csiapps.shiny.server_wrapper

## Dash app wrappers

Import these from `csiapps.dash` (requires the `csiapps[dash]` extra). See the
[Dash apps](dash-apps.md) tutorial.

::: csiapps.dash.attach
::: csiapps.dash.layout_wrapper

## Streamlit app wrappers

Import these from `csiapps.streamlit` (requires the `csiapps[streamlit]` extra).
See the [Streamlit apps](streamlit-apps.md) tutorial.

::: csiapps.streamlit.page_wrapper


## Quarto document wrapper

Import this from `csiapps.quarto` (requires the `csiapps[quarto]` extra).
See [Quarto documents](quarto-docs.md).

::: csiapps.quarto.quarto_setup
    options:
      show_source: false
