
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

``` r
# Development version
remotes::install_github("laws2020/gitpulse")
```

## The 5-minute dashboard

``` r
library(gitpulse)

# 1. Scaffold everything (run once)
pulse_init("your-org/openafrR", pkg_name = "openafrR")

# 2. Pre-fetch data snapshots (also runs automatically via GitHub Actions)
pulse_prefetch("your-org/openafrR", outdir = "gitpulse/data")

# 3. Preview locally
pulse_deploy("gitpulse", preview = TRUE)

# 4. Push to GitHub → live at https://your-org.github.io/openafrR-dashboard
```

## Core functions

| Function                           | What it does                                               |
|------------------------------------|------------------------------------------------------------|
| `pulse_get(repo, endpoint)`        | Fetch any GitHub endpoint as a tidy tibble                 |
| `pulse_cached(endpoint, ...)`      | Cache any `gh::gh()` call to avoid rate limits             |
| `pulse_cache_clear()`              | Clear the local cache                                      |
| `pulse_collect(repo)`              | All metrics from all sources in one call                   |
| `pulse_prefetch(repos, outdir)`    | Write static JSON snapshots for Shinylive                  |
| `pulse_read(repo, endpoint)`       | Read a pre-fetched snapshot back into a tibble             |
| `pulse_init(repo)`                 | Scaffold a complete dashboard + GitHub Actions workflow    |
| `pulse_deploy(app_dir)`            | Export Shinylive bundle and deploy to GitHub Pages         |
| `pulse_audit(app_file)`            | Check WebAssembly compatibility of your app’s dependencies |
| `pulse_timeline(repo, local_path)` | Cross-reference Git commits × GitHub issues                |
| `pulse_issue_time(repo)`           | Median days from issue open → close                        |
| `pulse_velocity(repo)`             | Weekly/monthly commit and PR cadence                       |

## The architecture

    ┌─────────────────────────────────────────────────────────┐
    │  GitHub Actions (scheduled daily)                       │
    │                                                         │
    │  pulse_prefetch() ──► data/repo_clones.json             │
    │                    ──► data/repo_issues.json            │
    │                    ──► data/repo_cran_daily.json        │
    │                                                         │
    │  pulse_deploy()  ──► docs/ (Shinylive bundle)           │
    └──────────────────────────────┬──────────────────────────┘
                                   │ git push
                                   ▼
    ┌─────────────────────────────────────────────────────────┐
    │  GitHub Pages (static hosting, free, unlimited)         │
    │                                                         │
    │  Shinylive app reads local JSON — no server, no auth    │
    │  https://your-org.github.io/openafrR-dashboard/         │
    └─────────────────────────────────────────────────────────┘

## Why not just use `gh` directly?

`gh` is a minimal client — it returns raw R lists and has no caching, no
tidy output, and no Shinylive compatibility layer. `gitpulse` adds:

- **Tidy output** — every endpoint returns a tibble with consistent
  column names and correct types
- **Caching** — disk-based cache with configurable TTL prevents
  rate-limit burnout
- **Shinylive bridge** — the prefetch/read pattern solves authenticated
  API calls in serverless apps
- **Multi-source fusion** — combines GitHub traffic + CRAN downloads +
  local Git history
- **One-command scaffold** — from zero to live dashboard in one function
  call

## Contributing

Pull requests welcome. See [CONTRIBUTING.md](CONTRIBUTING.md) for
guidelines.
