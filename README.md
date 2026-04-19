# gitpulse <img src="man/figures/logo.png" align="right" height="139" />

> The missing glue between GitHub’s API, local Git history, CRAN
> statistics, and serverless Shiny deployment.

<!-- badges: start -->

[![R-CMD-check](https://github.com/your-org/gitpulse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/your-org/gitpulse/actions/workflows/R-CMD-check.yaml)
[![CRAN
status](https://www.r-pkg.org/badges/version/gitpulse)](https://CRAN.R-project.org/package=gitpulse)
<!-- badges: end -->

## The problem

Building a GitHub repository dashboard in R requires stitching together
five packages (`gh`, `gert`, `cranlogs`, `shiny`, `shinylive`), writing
hundreds of lines of boilerplate, and solving the hard problem of
authenticated API calls in a serverless Shiny app. Nobody has packaged
this workflow — until now.

## Installation

    # Development version
    remotes::install_github("your-org/gitpulse")

## The 5-minute dashboard

    library(gitpulse)

    # 1. Scaffold everything (run once)
    pulse_init("your-org/openafrR", pkg_name = "openafrR")

    # 2. Pre-fetch data snapshots (also runs automatically via GitHub Actions)
    pulse_prefetch("your-org/openafrR", outdir = "gitpulse/data")

    # 3. Preview locally
    pulse_deploy("gitpulse", preview = TRUE)

    # 4. Push to GitHub → live at https://your-org.github.io/openafrR-dashboard

## Core functions

<table>
<colgroup>
<col style="width: 50%" />
<col style="width: 50%" />
</colgroup>
<thead>
<tr class="header">
<th>Function</th>
<th>What it does</th>
</tr>
</thead>
<tbody>
<tr class="odd">
<td><code>pulse_get(repo, endpoint)</code></td>
<td>Fetch any GitHub endpoint as a tidy tibble</td>
</tr>
<tr class="even">
<td><code>pulse_cached(endpoint, ...)</code></td>
<td>Cache any <code>gh::gh()</code> call to avoid rate limits</td>
</tr>
<tr class="odd">
<td><code>pulse_cache_clear()</code></td>
<td>Clear the local cache</td>
</tr>
<tr class="even">
<td><code>pulse_collect(repo)</code></td>
<td>All metrics from all sources in one call</td>
</tr>
<tr class="odd">
<td><code>pulse_prefetch(repos, outdir)</code></td>
<td>Write static JSON snapshots for Shinylive</td>
</tr>
<tr class="even">
<td><code>pulse_read(repo, endpoint)</code></td>
<td>Read a pre-fetched snapshot back into a tibble</td>
</tr>
<tr class="odd">
<td><code>pulse_init(repo)</code></td>
<td>Scaffold a complete dashboard + GitHub Actions workflow</td>
</tr>
<tr class="even">
<td><code>pulse_deploy(app_dir)</code></td>
<td>Export Shinylive bundle and deploy to GitHub Pages</td>
</tr>
<tr class="odd">
<td><code>pulse_audit(app_file)</code></td>
<td>Check WebAssembly compatibility of your app’s dependencies</td>
</tr>
<tr class="even">
<td><code>pulse_timeline(repo, local_path)</code></td>
<td>Cross-reference Git commits × GitHub issues</td>
</tr>
<tr class="odd">
<td><code>pulse_issue_time(repo)</code></td>
<td>Median days from issue open → close</td>
</tr>
<tr class="even">
<td><code>pulse_velocity(repo)</code></td>
<td>Weekly/monthly commit and PR cadence</td>
</tr>
</tbody>
</table>

## The architecture

    ┌─────────────────────────────────────────────────────────┐
    │  GitHub Actions (scheduled daily)                        │
    │                                                          │
    │  pulse_prefetch() ──► data/repo_clones.json           │
    │                    ──► data/repo_issues.json            │
    │                    ──► data/repo_cran_daily.json        │
    │                                                          │
    │  pulse_deploy()  ──► docs/ (Shinylive bundle)         │
    └──────────────────────────────┬──────────────────────────┘
                                   │ git push
                                   ▼
    ┌─────────────────────────────────────────────────────────┐
    │  GitHub Pages (static hosting, free, unlimited)          │
    │                                                          │
    │  Shinylive app reads local JSON — no server, no auth    │
    │  https://your-org.github.io/openafrR-dashboard/         │
    └─────────────────────────────────────────────────────────┘

## Why not just use `gh` directly?

`gh` is a minimal client — it returns raw R lists and has no caching, no
tidy output, and no Shinylive compatibility layer. `gitpulse` adds:

-   **Tidy output** — every endpoint returns a tibble with consistent
    column names and correct types
-   **Caching** — disk-based cache with configurable TTL prevents
    rate-limit burnout
-   **Shinylive bridge** — the prefetch/read pattern solves
    authenticated API calls in serverless apps
-   **Multi-source fusion** — combines GitHub traffic + CRAN downloads +
    local Git history
-   **One-command scaffold** — from zero to live dashboard in one
    function call

## Contributing

Pull requests welcome. See [CONTRIBUTING.md](CONTRIBUTING.md) for
guidelines.
