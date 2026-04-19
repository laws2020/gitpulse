#' Collect all metrics for a repository from all sources
#'
#' The high-level data collection function. Makes one call and gets back a
#' named list of tidy tibbles covering GitHub traffic, CRAN downloads, local
#' Git history, and a fused weekly summary — all with consistent date columns
#' and no manual wrangling.
#'
#' @param repo Character. Repository in `"owner/repo"` format.
#' @param pkg_name Character (optional). The CRAN package name, if the repo
#'   is an R package on CRAN. Enables CRAN download metrics. If `NULL`,
#'   CRAN metrics are skipped.
#' @param local_path Character (optional). Path to a local clone of the
#'   repository on disk. Enables local Git commit history via `gert`. If
#'   `NULL`, Git metrics are skipped.
#' @param sources Character vector. Which data sources to include. Defaults to
#'   all available: `c("github", "cran", "git")`.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#' @param .cache Logical. Whether to use disk caching for GitHub API calls.
#'   Defaults to `FALSE`. Set to `TRUE` for repeated Shiny sessions.
#' @param .ttl_hours Numeric. Cache TTL in hours if `.cache = TRUE`. Default 24.
#'
#' @return A named list with the following tibbles (those not collected are
#'   `NULL`):
#' \describe{
#'   \item{`github_clones`}{Daily clone counts for the last 14 days.}
#'   \item{`github_views`}{Daily view counts for the last 14 days.}
#'   \item{`github_stars`}{One row per star with timestamp.}
#'   \item{`github_forks`}{One row per fork with timestamp.}
#'   \item{`github_issues`}{All open issues.}
#'   \item{`github_contributors`}{Contributors ranked by commit count.}
#'   \item{`github_releases`}{Release history.}
#'   \item{`github_referrers`}{Top traffic referrers.}
#'   \item{`github_paths`}{Most-visited content paths.}
#'   \item{`cran_daily`}{Daily CRAN download counts (last 90 days).}
#'   \item{`cran_monthly`}{Monthly CRAN download trend.}
#'   \item{`git_commits`}{Local commit history tibble.}
#'   \item{`summary`}{Fused weekly summary across all sources.}
#' }
#'
#' @examples
#' \dontrun{
#' # GitHub metrics only
#' m <- pulse_collect("tidyverse/dplyr")
#' m$github_clones
#' m$github_issues
#'
#' # GitHub + CRAN
#' m <- pulse_collect("tidyverse/dplyr", pkg_name = "dplyr")
#' m$cran_daily
#'
#' # Full collection with local git
#' m <- pulse_collect(
#'   repo       = "your-org/openafrR",
#'   pkg_name   = "openafrR",
#'   local_path = "~/projects/openafrR"
#' )
#' m$summary
#' }
#'
#' @export
pulse_collect <- function(repo,
                          pkg_name   = NULL,
                          local_path = NULL,
                          sources    = c("github", "cran", "git"),
                          .token     = NULL,
                          .cache     = FALSE,
                          .ttl_hours = 24) {

  r <- .repo_parse(repo)

  result <- list(
    github_clones       = NULL,
    github_views        = NULL,
    github_stars        = NULL,
    github_forks        = NULL,
    github_issues       = NULL,
    github_contributors = NULL,
    github_releases     = NULL,
    github_referrers    = NULL,
    github_paths        = NULL,
    cran_daily          = NULL,
    cran_monthly        = NULL,
    git_commits         = NULL,
    summary             = NULL
  )

  # ── GitHub ──────────────────────────────────────────────────────────────────
  if ("github" %in% sources) {
    cli::cli_alert_info("Collecting GitHub metrics for {repo}...")

    fetch <- if (.cache) {
      function(ep, ...) {
        raw <- pulse_cached(
          paste0("GET /repos/{owner}/{repo}/", .endpoint_to_path(ep)),
          owner = r$owner, repo = r$repo, ...,
          .ttl_hours = .ttl_hours, .token = .token
        )
        parser <- .endpoint_dispatch(ep)
        parser(raw, ep)
      }
    } else {
      function(ep, ...) pulse_get(repo, ep, ..., .token = .token)
    }

    result$github_clones       <- .safe_collect(fetch("clones"),       "clones")
    result$github_views        <- .safe_collect(fetch("views"),        "views")
    result$github_issues       <- .safe_collect(fetch("issues"),       "issues")
    result$github_contributors <- .safe_collect(fetch("contributors"), "contributors")
    result$github_releases     <- .safe_collect(fetch("releases"),     "releases")
    result$github_referrers    <- .safe_collect(fetch("referrers"),    "referrers")
    result$github_paths        <- .safe_collect(fetch("paths"),        "paths")

    # Stars and forks need authenticated + accept header — wrap separately
    result$github_stars <- tryCatch(
      pulse_get(repo, "stars", .limit = Inf, .token = .token),
      error = function(e) { rlang::warn("Could not fetch stars: ", conditionMessage(e)); NULL }
    )
    result$github_forks <- tryCatch(
      pulse_get(repo, "forks", .limit = Inf, .token = .token),
      error = function(e) { rlang::warn("Could not fetch forks: ", conditionMessage(e)); NULL }
    )

    cli::cli_alert_success("GitHub metrics collected.")
  }

  # ── CRAN ────────────────────────────────────────────────────────────────────
  if ("cran" %in% sources && !is.null(pkg_name)) {
    if (!requireNamespace("cranlogs", quietly = TRUE)) {
      rlang::warn("Package `cranlogs` is not installed. Skipping CRAN metrics. Install with: install.packages('cranlogs')")
    } else {
      cli::cli_alert_info("Collecting CRAN metrics for {pkg_name}...")
      result$cran_daily <- tryCatch(
        tibble::as_tibble(cranlogs::cran_downloads(pkg_name, when = "last-90-days")),
        error = function(e) { rlang::warn("CRAN daily fetch failed: ", conditionMessage(e)); NULL }
      )
      result$cran_monthly <- tryCatch({
        raw <- cranlogs::cran_downloads(pkg_name, from = "2020-01-01",
                                        to   = format(Sys.Date(), "%Y-%m-%d"))
        raw$month <- format(as.Date(raw$date), "%Y-%m")
        tibble::as_tibble(aggregate(count ~ month + package, data = raw, FUN = sum))
      }, error = function(e) { rlang::warn("CRAN monthly fetch failed: ", conditionMessage(e)); NULL })
      cli::cli_alert_success("CRAN metrics collected.")
    }
  }

  # ── Local Git ────────────────────────────────────────────────────────────────
  if ("git" %in% sources && !is.null(local_path)) {
    if (!requireNamespace("gert", quietly = TRUE)) {
      rlang::warn("Package `gert` is not installed. Skipping Git metrics. Install with: install.packages('gert')")
    } else {
      cli::cli_alert_info("Collecting local Git history from {local_path}...")
      result$git_commits <- tryCatch(
        .parse_commits_local(gert::git_log(repo = local_path, max = 500)),
        error = function(e) { rlang::warn("Git log failed: ", conditionMessage(e)); NULL }
      )
      cli::cli_alert_success("Git metrics collected.")
    }
  }

  # ── Fused weekly summary ────────────────────────────────────────────────────
  result$summary <- .build_summary(result)

  class(result) <- c("gitpulse_metrics", "list")
  result
}

# ── print method ─────────────────────────────────────────────────────────────
#' @export
print.gitpulse_metrics <- function(x, ...) {
  collected <- names(Filter(Negate(is.null), x))
  cli::cli_h1("gitpulse_metrics")
  cli::cli_ul(collected)
  invisible(x)
}

# ── internal helpers for pulse_collect ─────────────────────────────────────

#' Safely collect one endpoint, returning NULL with a warning on failure
#' @noRd
.safe_collect <- function(expr, label) {
  tryCatch(expr, error = function(e) {
    rlang::warn(glue::glue("Could not collect '{label}': {conditionMessage(e)}"))
    NULL
  })
}

#' Map endpoint name to its URL path fragment (for pulse_cached key building)
#' @noRd
.endpoint_to_path <- function(ep) {
  map <- c(
    clones = "traffic/clones", views = "traffic/views",
    issues = "issues", contributors = "contributors",
    releases = "releases", referrers = "traffic/popular/referrers",
    paths = "traffic/popular/paths"
  )
  map[[ep]] %||% ep
}

#' Build a fused weekly summary tibble from whatever sources were collected
#' @noRd
.build_summary <- function(result) {
  parts <- list()

  if (!is.null(result$github_clones) && nrow(result$github_clones) > 0) {
    df <- result$github_clones
    df$week <- format(df$date - as.integer(format(df$date, "%u")) + 1, "%Y-%m-%d")
    agg <- aggregate(cbind(gh_clones = count, gh_clones_unique = unique) ~ week, data = df, FUN = sum)
    parts$clones <- tibble::as_tibble(agg)
  }

  if (!is.null(result$github_views) && nrow(result$github_views) > 0) {
    df <- result$github_views
    df$week <- format(df$date - as.integer(format(df$date, "%u")) + 1, "%Y-%m-%d")
    agg <- aggregate(cbind(gh_views = count, gh_views_unique = unique) ~ week, data = df, FUN = sum)
    parts$views <- tibble::as_tibble(agg)
  }

  if (!is.null(result$cran_daily) && nrow(result$cran_daily) > 0) {
    df <- result$cran_daily
    df$week <- format(as.Date(df$date) - as.integer(format(as.Date(df$date), "%u")) + 1, "%Y-%m-%d")
    agg <- aggregate(cran_downloads ~ week, data = data.frame(week = df$week, cran_downloads = df$count), FUN = sum)
    parts$cran <- tibble::as_tibble(agg)
  }

  if (length(parts) == 0) return(NULL)

  # Full join all parts on `week`
  merged <- Reduce(function(a, b) merge(a, b, by = "week", all = TRUE), parts)
  merged$week <- as.Date(merged$week)
  tibble::as_tibble(merged[order(merged$week), ])
}
