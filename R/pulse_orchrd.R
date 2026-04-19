# ─────────────────────────────────────────────────────────────────────────────
# pulse_orchrd.R
# gitpulse functions that read orchrd task logs generically.
#
# Works for ANY package that uses orchrd for task orchestration.
# No openafrR-specific logic lives here.
#
# orchrd log schema (newline-delimited JSON, one entry per task run):
#   {
#     "task_id"    : "uuid or sequential id",
#     "task_name"  : "human-readable name, e.g. 'fetch' or 'warm_cache'",
#     "fn"         : "the actual function called, e.g. 'fetch'",
#     "args"       : { ... }          -- task arguments (optional)
#     "status"     : "success" | "error" | "retry" | "skipped",
#     "started_at" : "2025-04-10T08:23:11Z",
#     "ended_at"   : "2025-04-10T08:23:14Z",
#     "duration_ms": 3021,
#     "error_msg"  : null | "string",
#     "pkg"        : "opennaijR",     -- the calling package (optional)
#     "session_id" : "uuid"           -- groups tasks in one R session
#   }
# ─────────────────────────────────────────────────────────────────────────────


# ── 1. Read & parse ───────────────────────────────────────────────────────────

#' Read and parse an orchrd task log
#'
#' Parses the newline-delimited JSON log written by orchrd into a tidy tibble.
#' This is the foundation function — all other `pulse_orchrd_*` functions
#' call this internally.
#'
#' @param log_path Path to the orchrd `.ndjson` log file.
#'   If `NULL`, searches the default orchrd log locations.
#' @param since Filter to entries on or after this date. Default `NULL` (all).
#' @param pkg Filter to a specific calling package name. Default `NULL` (all).
#'
#' @return A tibble with columns:
#'   `task_id`, `task_name`, `fn`, `args`, `status`, `started_at`,
#'   `ended_at`, `duration_ms`, `error_msg`, `pkg`, `session_id`, `date`.
#'   Returns an empty tibble (with correct schema) if the log is missing.
#'
#' @export
pulse_orchrd_read <- function(log_path = NULL, since = NULL, pkg = NULL) {
  path <- log_path %||% orchrd_default_log()

  if (!file.exists(path)) {
    message(
      "[gitpulse] orchrd log not found at: ", path, "\n",
      "  Check your orchrd log path with: orchrd::orchrd_log_path()\n",
      "  Or pass log_path explicitly to pulse_orchrd_read()"
    )
    return(empty_orchrd_tbl())
  }

  raw <- tryCatch(
    jsonlite::stream_in(file(path), verbose = FALSE, simplifyDataFrame = TRUE),
    error = function(e) {
      message("[gitpulse] Failed to parse orchrd log: ", conditionMessage(e))
      return(NULL)
    }
  )
  if (is.null(raw) || nrow(raw) == 0L) return(empty_orchrd_tbl())

  # Normalise columns — log entries may not have every field
  required_cols <- c(
    "task_id", "task_name", "fn", "status",
    "started_at", "ended_at", "duration_ms", "error_msg", "pkg", "session_id"
  )
  for (col in setdiff(required_cols, names(raw))) raw[[col]] <- NA_character_

  out <- raw |>
    dplyr::mutate(
      started_at  = as.POSIXct(started_at, tz = "UTC"),
      ended_at    = as.POSIXct(ended_at,   tz = "UTC"),
      duration_ms = as.numeric(duration_ms),
      date        = as.Date(started_at)
    ) |>
    dplyr::select(dplyr::all_of(required_cols), date) |>
    dplyr::arrange(started_at)

  # Optional filters
  if (!is.null(since))
    out <- dplyr::filter(out, date >= as.Date(since))
  if (!is.null(pkg))
    out <- dplyr::filter(out, .data$pkg == !!pkg)

  out
}


# ── 2. Summary ───────────────────────────────────────────────────────────────

#' Summarise orchrd log activity
#'
#' Returns high-level KPIs from an orchrd task log: total runs, success rate,
#' median duration, error count, active sessions, and date range.
#'
#' @inheritParams pulse_orchrd_read
#' @return A named list of summary statistics.
#' @export
pulse_orchrd_summary <- function(log_path = NULL, since = NULL, pkg = NULL) {
  d <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(empty_orchrd_summary())

  list(
    total_runs     = nrow(d),
    success_rate   = round(mean(d$status == "success", na.rm = TRUE) * 100, 1),
    error_count    = sum(d$status == "error",   na.rm = TRUE),
    retry_count    = sum(d$status == "retry",   na.rm = TRUE),
    median_ms      = median(d$duration_ms, na.rm = TRUE),
    p95_ms         = quantile(d$duration_ms, 0.95, na.rm = TRUE),
    active_sessions= dplyr::n_distinct(d$session_id, na.rm = TRUE),
    date_from      = min(d$date, na.rm = TRUE),
    date_to        = max(d$date, na.rm = TRUE),
    unique_tasks   = dplyr::n_distinct(d$task_name, na.rm = TRUE),
    unique_pkgs    = dplyr::n_distinct(d$pkg, na.rm = TRUE)
  )
}


# ── 3. Top tasks ─────────────────────────────────────────────────────────────

#' Rank tasks by call frequency from the orchrd log
#'
#' Returns the most frequently executed tasks, with call counts, success rates,
#' and median durations. This is the primary "what are users doing most"
#' signal for investor / grant dashboards.
#'
#' @inheritParams pulse_orchrd_read
#' @param top_n Number of top tasks to return. Default 15.
#' @param by One of `"calls"` (frequency), `"errors"` (failure count),
#'   `"duration"` (slowest tasks). Default `"calls"`.
#'
#' @return A tibble with columns:
#'   `task_name`, `fn`, `calls`, `success_rate`, `error_count`,
#'   `median_ms`, `pct_of_total`.
#'
#' @export
pulse_orchrd_tasks <- function(
    log_path = NULL,
    since    = NULL,
    pkg      = NULL,
    top_n    = 15L,
    by       = c("calls", "errors", "duration")
) {
  by <- match.arg(by)
  d  <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(empty_tasks_tbl())

  total <- nrow(d)
  out <- d |>
    dplyr::group_by(task_name, fn) |>
    dplyr::summarise(
      calls        = dplyr::n(),
      success_rate = round(mean(status == "success", na.rm = TRUE) * 100, 1),
      error_count  = sum(status == "error", na.rm = TRUE),
      median_ms    = median(duration_ms, na.rm = TRUE),
      .groups      = "drop"
    ) |>
    dplyr::mutate(pct_of_total = round(calls / total * 100, 1))

  out <- switch(by,
                calls    = dplyr::arrange(out, dplyr::desc(calls)),
                errors   = dplyr::arrange(out, dplyr::desc(error_count)),
                duration = dplyr::arrange(out, dplyr::desc(median_ms))
  )

  head(out, top_n)
}


# ── 4. Daily trend ───────────────────────────────────────────────────────────

#' Daily orchrd task call trend
#'
#' Returns a day-by-day count of task executions, optionally broken down
#' by task name or status. Useful for showing activity growth over time.
#'
#' @inheritParams pulse_orchrd_read
#' @param by_task If `TRUE`, returns one row per date × task_name.
#'   Default `FALSE` (aggregate across all tasks).
#' @param by_status If `TRUE`, returns one row per date × status.
#'   Default `FALSE`.
#'
#' @return A tibble with columns: `date`, (`task_name`), (`status`), `calls`.
#' @export
pulse_orchrd_trend <- function(
    log_path  = NULL,
    since     = NULL,
    pkg       = NULL,
    by_task   = FALSE,
    by_status = FALSE
) {
  d <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(tibble::tibble(date = as.Date(character()), calls = integer()))

  groups <- "date"
  if (by_task)   groups <- c(groups, "task_name")
  if (by_status) groups <- c(groups, "status")

  d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::summarise(calls = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(date)
}


# ── 5. Error report ──────────────────────────────────────────────────────────

#' Extract error details from the orchrd log
#'
#' Returns a table of all failed task runs with their error messages,
#' task names, timestamps, and durations. Useful for reliability reporting.
#'
#' @inheritParams pulse_orchrd_read
#' @param top_n Number of most recent errors to return. Default 20.
#'
#' @return A tibble with columns:
#'   `task_name`, `fn`, `error_msg`, `started_at`, `duration_ms`, `pkg`.
#' @export
pulse_orchrd_errors <- function(log_path = NULL, since = NULL, pkg = NULL,
                                top_n = 20L) {
  d <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(tibble::tibble())

  d |>
    dplyr::filter(status == "error") |>
    dplyr::select(task_name, fn, error_msg, started_at, duration_ms, pkg) |>
    dplyr::arrange(dplyr::desc(started_at)) |>
    head(top_n)
}


# ── 6. Duration profile ──────────────────────────────────────────────────────

#' Profile task execution durations from the orchrd log
#'
#' Returns duration statistics per task: median, p95, min, max.
#' Useful for identifying slow tasks that hurt user experience.
#'
#' @inheritParams pulse_orchrd_read
#' @return A tibble with columns:
#'   `task_name`, `calls`, `median_ms`, `p95_ms`, `min_ms`, `max_ms`.
#' @export
pulse_orchrd_durations <- function(log_path = NULL, since = NULL, pkg = NULL) {
  d <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(tibble::tibble())

  d |>
    dplyr::filter(!is.na(duration_ms)) |>
    dplyr::group_by(task_name) |>
    dplyr::summarise(
      calls     = dplyr::n(),
      median_ms = round(median(duration_ms), 0),
      p95_ms    = round(quantile(duration_ms, 0.95), 0),
      min_ms    = round(min(duration_ms), 0),
      max_ms    = round(max(duration_ms), 0),
      .groups   = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(median_ms))
}


# ── 7. Session activity ──────────────────────────────────────────────────────

#' Summarise orchrd activity by R session
#'
#' Each orchrd session gets a unique ID. This function shows how many tasks
#' each session ran, when it started/ended, and its success rate.
#' High session counts signal broad adoption across distinct users/machines.
#'
#' @inheritParams pulse_orchrd_read
#' @return A tibble with columns:
#'   `session_id`, `tasks_run`, `success_rate`, `started`, `ended`,
#'   `duration_mins`.
#' @export
pulse_orchrd_sessions <- function(log_path = NULL, since = NULL, pkg = NULL) {
  d <- pulse_orchrd_read(log_path, since = since, pkg = pkg)
  if (nrow(d) == 0L) return(tibble::tibble())

  d |>
    dplyr::group_by(session_id) |>
    dplyr::summarise(
      tasks_run    = dplyr::n(),
      success_rate = round(mean(status == "success", na.rm = TRUE) * 100, 1),
      started      = min(started_at, na.rm = TRUE),
      ended        = max(ended_at,   na.rm = TRUE),
      .groups      = "drop"
    ) |>
    dplyr::mutate(
      duration_mins = round(
        as.numeric(difftime(ended, started, units = "mins")), 1
      )
    ) |>
    dplyr::arrange(dplyr::desc(started))
}


# ── 8. Generic ecosystem CRAN downloads ──────────────────────────────────────

#' Fetch CRAN download counts for a set of related packages
#'
#' A general-purpose wrapper around `cranlogs::cran_downloads()` for any
#' collection of packages — a monorepo, an ecosystem, a meta-package family.
#' No openafrR-specific logic. Pass in whatever package names you want.
#'
#' @param packages Character vector of CRAN package names.
#' @param when Download window. One of `"last-day"`, `"last-week"`,
#'   `"last-month"`, `"last-3-months"`, `"last-year"`. Default `"last-month"`.
#' @param aggregate One of `"daily"`, `"weekly"`, `"monthly"`. Default `"monthly"`.
#' @param meta Optional named list mapping package → metadata columns
#'   (e.g. `list(opennaijR = list(label = "Nigeria", group = "West Africa"))`).
#'   Extra columns are joined to the result.
#'
#' @return A tibble with columns: `package`, `date`, `downloads`,
#'   plus any extra columns from `meta`.
#'
#' @examples
#' \dontrun{
#'   # Any collection of packages
#'   pulse_ecosystem_downloads(
#'     packages = c("ggplot2", "dplyr", "tidyr"),
#'     when     = "last-3-months"
#'   )
#'
#'   # With metadata labels
#'   pulse_ecosystem_downloads(
#'     packages = c("opennaijR", "openkenyaR"),
#'     meta = list(
#'       opennaijR  = list(country = "Nigeria",  region = "West Africa"),
#'       openkenyaR = list(country = "Kenya",    region = "East Africa")
#'     )
#'   )
#' }
#' @export
pulse_ecosystem_downloads <- function(
    packages,
    when      = "last-month",
    aggregate = c("monthly", "weekly", "daily"),
    meta      = NULL
) {
  if (length(packages) == 0L) {
    stop("[gitpulse] `packages` must be a non-empty character vector.")
  }
  aggregate <- match.arg(aggregate)
  dates     <- when_to_dates(when)

  raw <- tryCatch(
    cranlogs::cran_downloads(packages = packages, from = dates$from, to = dates$to),
    error = function(e) {
      message("[gitpulse] cranlog unavailable: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(raw) || nrow(raw) == 0L) {
    return(tibble::tibble(package = character(), date = as.Date(character()),
                          downloads = integer()))
  }

  out <- raw |>
    dplyr::rename(downloads = count) |>
    dplyr::mutate(date = as.Date(date))

  # Aggregate
  if (aggregate %in% c("weekly", "monthly")) {
    unit <- if (aggregate == "weekly") "week" else "month"
    out  <- out |>
      dplyr::mutate(date = lubridate::floor_date(date, unit)) |>
      dplyr::group_by(package, date) |>
      dplyr::summarise(downloads = sum(downloads, na.rm = TRUE), .groups = "drop")
  }

  # Join optional metadata
  if (!is.null(meta)) {
    meta_tbl <- purrr::imap_dfr(meta, function(cols, pkg) {
      tibble::as_tibble(c(list(package = pkg), cols))
    })
    out <- dplyr::left_join(out, meta_tbl, by = "package")
  }

  dplyr::arrange(out, package, date)
}


# ── 9. Generic GitHub traffic ────────────────────────────────────────────────

#' Fetch GitHub traffic for a set of repositories
#'
#' Queries the GitHub Traffic API for views, clones, and referrers across
#' any list of repos. Works for a single repo, a monorepo org, or a scattered
#' collection of repos across multiple orgs.
#'
#' @param repos Named character vector: names are `"owner/repo"` strings,
#'   values are human-readable labels. E.g.:
#'   `c("tidyverse/ggplot2" = "ggplot2", "tidyverse/dplyr" = "dplyr")`.
#' @param token GitHub PAT. Falls back to `GITHUB_PAT` env var.
#'
#' @return A list:
#'   - `views`     – tibble: repo, label, date, views, unique_visitors
#'   - `clones`    – tibble: repo, label, date, clones, unique_cloners
#'   - `referrers` – tibble: repo, label, referrer, count, unique_visitors
#'
#' @export
pulse_ecosystem_traffic <- function(
    repos,
    token = Sys.getenv("GITHUB_PAT")
) {
  if (!nzchar(token)) {
    message(
      "[gitpulse] GITHUB_PAT not set.\n",
      "  GitHub traffic endpoints require authentication.\n",
      "  Set it with: Sys.setenv(GITHUB_PAT = 'ghp_...')"
    )
    return(empty_traffic_list())
  }

  fetch_endpoint <- function(full_repo, endpoint) {
    url  <- paste0("https://api.github.com/repos/", full_repo, "/traffic/", endpoint)
    resp <- httr2::request(url) |>
      httr2::req_auth_bearer_token(token) |>
      httr2::req_headers(Accept = "application/vnd.github+json") |>
      httr2::req_error(is_error = \(r) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) != 200L) return(NULL)
    httr2::resp_body_json(resp, simplifyVector = TRUE)
  }

  repo_names  <- names(repos)
  repo_labels <- unname(repos)

  parse_views <- function(r, repo, label) {
    if (is.null(r) || length(r$views) == 0) return(NULL)
    tibble::as_tibble(r$views) |>
      dplyr::mutate(repo = repo, label = label, date = as.Date(timestamp)) |>
      dplyr::select(repo, label, date, views = count, unique_visitors = uniques)
  }

  parse_clones <- function(r, repo, label) {
    if (is.null(r) || length(r$clones) == 0) return(NULL)
    tibble::as_tibble(r$clones) |>
      dplyr::mutate(repo = repo, label = label, date = as.Date(timestamp)) |>
      dplyr::select(repo, label, date, clones = count, unique_cloners = uniques)
  }

  parse_referrers <- function(r, repo, label) {
    if (is.null(r) || length(r) == 0) return(NULL)
    tibble::as_tibble(r) |>
      dplyr::mutate(repo = repo, label = label) |>
      dplyr::select(repo, label, referrer, count, unique_visitors = uniques)
  }

  views_list    <- mapply(fetch_endpoint, repo_names, "views",              SIMPLIFY = FALSE)
  clones_list   <- mapply(fetch_endpoint, repo_names, "clones",             SIMPLIFY = FALSE)
  referrer_list <- mapply(fetch_endpoint, repo_names, "popular/referrers",  SIMPLIFY = FALSE)

  list(
    views     = purrr::pmap_dfr(
      list(views_list, repo_names, repo_labels), parse_views),
    clones    = purrr::pmap_dfr(
      list(clones_list, repo_names, repo_labels), parse_clones),
    referrers = purrr::pmap_dfr(
      list(referrer_list, repo_names, repo_labels), parse_referrers)
  )
}


# ─────────────────────────────────────────────────────────────────────────────
# Internal helpers
# ─────────────────────────────────────────────────────────────────────────────

#' Find the orchrd log path via orchrd if available, else fallback
#' @noRd
orchrd_default_log <- function() {
  # Prefer orchrd's own function if the package is loaded
  if (requireNamespace("orchrd", quietly = TRUE) &&
      exists("orchrd_log_path", where = asNamespace("orchrd"))) {
    return(orchrd::orchrd_log_path())
  }
  # Fallback: standard R user data dir
  base <- tryCatch(
    tools::R_user_dir("orchrd", which = "data"),
    error = function(e) path.expand("~/.orchrd")
  )
  file.path(base, "orchrd_tasks.ndjson")
}

#' Date range from 'when' string
#' @noRd
when_to_dates <- function(when) {
  to   <- Sys.Date() - 1L
  from <- switch(when,
                 "last-day"      = to,
                 "last-week"     = to - 6L,
                 "last-month"    = to - 29L,
                 "last-3-months" = to - 89L,
                 "last-year"     = to - 364L,
                 to - 29L
  )
  list(from = from, to = to)
}

# Empty sentinels with correct schema
empty_orchrd_tbl <- function() {
  tibble::tibble(
    task_id = character(), task_name = character(), fn = character(),
    status = character(), started_at = as.POSIXct(character()),
    ended_at = as.POSIXct(character()), duration_ms = numeric(),
    error_msg = character(), pkg = character(),
    session_id = character(), date = as.Date(character())
  )
}

empty_orchrd_summary <- function() {
  list(total_runs = 0L, success_rate = NA_real_, error_count = 0L,
       retry_count = 0L, median_ms = NA_real_, p95_ms = NA_real_,
       active_sessions = 0L, date_from = NA, date_to = NA,
       unique_tasks = 0L, unique_pkgs = 0L)
}

empty_tasks_tbl <- function() {
  tibble::tibble(
    task_name = character(), fn = character(), calls = integer(),
    success_rate = numeric(), error_count = integer(),
    median_ms = numeric(), pct_of_total = numeric()
  )
}

empty_traffic_list <- function() {
  list(
    views     = tibble::tibble(repo = character(), label = character(),
                               date = as.Date(character()), views = integer(),
                               unique_visitors = integer()),
    clones    = tibble::tibble(repo = character(), label = character(),
                               date = as.Date(character()), clones = integer(),
                               unique_cloners = integer()),
    referrers = tibble::tibble(repo = character(), label = character(),
                               referrer = character(), count = integer(),
                               unique_visitors = integer())
  )
}
