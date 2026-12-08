# Release notes

## Institute configuration in R 0.3.1 and Python 0.6.1

- [R GitHub release v0.3.1](https://github.com/CSIOntario/csiapps-r/releases/tag/v0.3.1)
  pins the commit validated on the R canaries, `69cbc16`.
- [Python GitHub release v0.6.1](https://github.com/CSIOntario/csiapps-py/releases/tag/v0.6.1)
  pins the commit validated on the Python canaries, `d677708`.

Set `CSIAPPS_INSTITUTE` before starting an app. It selects the institute's
OAuth and API host and the app branding. The supported values are
`csipacific`, `csiontario`, and `csiatlantic`. If the package cannot resolve a
valid institute, it reports how to set the variable before making a request.

Match the institute to the app's existing OAuth registration before adopting
the release. Configure it separately for each deployment of shared source.
Authenticated Quarto documents should upgrade the package and the shared
extension together. See the [Quarto setup guide](quarto-docs.md) for the
required versions.

## R 0.3.0

Released December 7, 2026 as [GitHub release v0.3.0](https://github.com/CSIOntario/csiapps-r/releases/tag/v0.3.0).
The release tag and `main` point to the exact staging commit validated in both
R canaries: `e924260062c991d528b4b3fd9ab570b7ca6e0f4a`.

### CSI API v2 migration

- Organisation and profile helpers use the v2 Registration API; profile detail
  requests include the trailing slash.
- Authentication user-info reads use `api/csiauth/v2/me/`.
- `fetch_ams_mapping()` uses the v2 Warehouse records endpoint.
- The sandbox accepts v2 Warehouse routes and retains legacy aliases.
- `make_request()` continues to use the endpoint supplied by the application;
  upgrading the package does not rewrite an app's legacy request strings.

V2 Warehouse access requires the intended acting profile, an active enrollment,
and datasource and subject permissions. Legacy global access and Django staff
status alone do not provide v2 access. An inaccessible source can be absent from
listings and return 404 on a detail request. Review the
[R 0.3.0 migration guidance](rest-api.md#r-030-api-v2-migration) before upgrading.

### Validation and app upgrades

R CMD check passed on Linux, macOS, and Windows with current R and on Linux with
the previous R minor. The maintainer confirmed both deployed R Shiny and R
Quarto canaries showed the exact release commit and passed all required live
checks, including the Warehouse round-trip.

Pin an application to the release tag when it is ready to upgrade:

```r
remotes::install_github("CSIOntario/csiapps-r", ref = "v0.3.0")
```

Validate each app's API calls and v2 grants before regenerating and publishing
its manifest. Existing deployed apps keep their current pins until deliberately
updated; the canaries continue tracking exact staging commits through automation.

## Python 0.5.1

Released November 14, 2026. Available on
[PyPI](https://pypi.org/project/csiapps/0.5.1/) and as
[GitHub release v0.5.1](https://github.com/CSIOntario/csiapps-py/releases/tag/v0.5.1).
This release brings the applicable R 0.2.1 authentication and request
improvements to Python's Shiny, Dash, Streamlit, and Quarto integrations.

### Authentication

- Production browsers use their own session token. `CSIAPPS_ACCESS_TOKEN`
  remains available to scripts and optional sandbox seeding.
- HTTP 401, and HTTP 403 whose JSON `detail` is exactly
  `Authentication credentials were not provided.` or `Invalid token.`, clear
  only the matching rejected session and offer sign-in recovery. Ordinary
  permission and active-profile 403 responses preserve the session.
- Logout and failed authentication offer explicit sign-in/retry. Protected
  content is removed on expiry. Application caches must still be scoped to the
  viewer and cleared when that identity is lost.
- Shiny and Quarto support Shiny 1.9's concurrent asynchronous effects. Login
  publishes its token and successful state together; a late token exchange or
  user-info response cannot restore a signed-out session.
- Registered public PKCE clients may omit `CSIAPPS_CLIENT_SECRET`. Confidential
  clients keep their configured secret. Dash and Streamlit still require the
  separate `CSIAPPS_SECRET_KEY`.

### Requests and pagination

- List-valued query arguments produce repeated filters, for example
  `query={"subject": [1, 2]}`.
- Pagination follows `next` links or count/offset responses. Incomplete results,
  repeated page URLs, and premature empty pages raise an error. Callers that
  accepted truncated lists must handle the error or increase `max_pages`.
- Keyword-only `retry_max_tries` and `retry_is_transient` control retries.
  Authentication failures are not retried. Use `retry_max_tries=1` for a write
  that must not be repeated automatically.

See [request controls](rest-api.md#python-request-controls-051) for examples.

### Upgrading apps

Pin the extra matching your framework in its dependency file, for example:

```text
csiapps[shiny]==0.5.1
```

Use `[dash]`, `[streamlit]`, or `[quarto]` for those integrations; scripts that
need no web framework can use `csiapps==0.5.1`. Existing framework imports stay
the same for apps already on 0.3.0 or later. Apps on older versions also need
[the framework install/import migration](migrating.md).

For Quarto, refresh the shared extension with
`quarto add CSIOntario/csiapps-quarto` and re-render the document. Its browser
bridge removes OAuth `code` and `state` while preserving unrelated query
parameters.

Localhost apps can use production login when configured with
`CSIAPPS_ENV=production`; location does not select sandbox mode. The dummy apps'
`python selftest.py` command remains the credential-free sandbox gate, and the
in-app sandbox board preserves the viewer's login state. See
[sandbox and local test behavior](sandbox.md#local-apps-and-dummy-test-suites).

Review the [0.5.1 migration guidance](migrating.md#updating-to-python-051) and
validate each production app before redeploying it. Dummy apps keep tracking
exact staging commits for future release validation.
