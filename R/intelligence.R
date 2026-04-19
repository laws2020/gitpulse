#' Cross-reference local Git commits with GitHub issues into a dev timeline
#'
#' Bridges the gap between `gert` (which knows your local commit history) and
#' `gh` (which knows about GitHub issues and PRs). Returns a single tidy tibble
#' showing the full lifecycle of development activity: when issues were opened,
#' when related commits were made, and when issues were closed.
#'
#' The linking heuristic looks for issue numbers (`#123`) in commit messages
#' and maps them to the corresponding GitHub issue. No perfect matching is
#' assumed — unlinked commits and issues are still included with `NA` in
#' the columns that don't apply.
#'
#' @param repo Character. Repository in `"owner/repo"` format.
#' @param local_path Character. Path to a local clone of the repository.
#' @param since Date or character. Only include activity on or after this date.
#'   Defaults to 90 days ago.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return A tibble with columns:
#' \describe{
#'   \item{`type`}{`"commit"` or `"issue"`.}
#'   \item{`date`}{Date of the event.}
#'   \item{`ref`}{Commit SHA (7 chars) or issue number as `#N`.}
#'   \item{`title`}{Commit message first line or issue title.}
#'   \item{`author`}{GitHub login or Git author name.}
#'   \item{`state`}{`NA` for commits; `"open"` or `"closed"` for issues.}
#'   \item{`linked_issue`}{For commits: the issue number found in the message, or `NA`.}
#' }
#'
#' @examples
#' \dontrun{
#' tl <- pulse_timeline(
#'   repo       = "laws2020/openafrR",
#'   local_path = "~/projects/openafrR",
#'   since      = Sys.Date() - 60
#' )
#'
#' # Plot: commits and issue events on a single timeline
#' library(ggplot2)
#' ggplot(tl, aes(x = date, y = type, color = type)) +
#'   geom_point(size = 3, alpha = 0.7) +
#'   labs(title = "openafrR development timeline")
#' }
#'
#' @export
pulse_timeline <- function(repo,
                           local_path,
                           since  = Sys.Date() - 90,
                           .token = NULL) {

  since <- as.Date(since)
  r     <- .repo_parse(repo)

  if (!requireNamespace("gert", quietly = TRUE)) {
    rlang::abort("Package `gert` is required for pulse_timeline(). Install with: install.packages('gert')", call = NULL)
  }

  # ── Commits from local git ──────────────────────────────────────────────────
  cli::cli_alert_info("Reading local Git history...")
  commits_raw <- tryCatch(
    gert::git_log(repo = local_path, max = 2000),
    error = function(e) rlang::abort(glue::glue("Could not read git log from {local_path}: {conditionMessage(e)}"), call = NULL)
  )

  commits <- .parse_commits_local(commits_raw)
  commits <- commits[commits$date >= since, ]

  # Extract issue references from commit messages (#N)
  commits$linked_issue <- regmatches(
    commits$message,
    regexpr("#\\d+", commits$message)
  )
  commits$linked_issue[commits$linked_issue == ""] <- NA

  commits_tbl <- tibble::tibble(
    type         = "commit",
    date         = commits$date,
    ref          = commits$sha,
    title        = commits$message,
    author       = commits$author,
    state        = NA_character_,
    linked_issue = commits$linked_issue
  )

  # ── Issues from GitHub API ──────────────────────────────────────────────────
  cli::cli_alert_info("Fetching GitHub issues...")
  issues_raw <- tryCatch(
    .gh_paginate(
      "/repos/{owner}/{repo}/issues",
      owner = r$owner, repo = r$repo,
      state = "all", since = format(since, "%Y-%m-%dT00:00:00Z"),
      .limit = Inf, .token = .token
    ),
    error = function(e) {
      rlang::warn(glue::glue("Could not fetch issues: {conditionMessage(e)}"))
      list()
    }
  )

  issues <- .parse_issues(issues_raw)
  if (nrow(issues) > 0) {
    issues <- issues[issues$created_at >= since | (!is.na(issues$closed_at) & issues$closed_at >= since), ]
  }

  issues_tbl <- if (nrow(issues) > 0) {
    tibble::tibble(
      type         = "issue",
      date         = issues$created_at,
      ref          = paste0("#", issues$number),
      title        = issues$title,
      author       = issues$author,
      state        = issues$state,
      linked_issue = paste0("#", issues$number)
    )
  } else {
    tibble::tibble(
      type = character(), date = as.Date(character()), ref = character(),
      title = character(), author = character(), state = character(),
      linked_issue = character()
    )
  }

  # ── Combine and sort ────────────────────────────────────────────────────────
  out <- bind_rows(commits_tbl, issues_tbl)
  out[order(out$date), ]
}


#' Calculate issue resolution time by label and period
#'
#' Answers the question: "How fast do we close issues?" Returns median and mean
#' days from issue open to close, broken down by label and (optionally) quarter.
#' Useful for identifying which types of issues (bugs, data-updates, docs) take
#' the longest to resolve.
#'
#' @param repo Character. Repository in `"owner/repo"` format.
#' @param by Character. Grouping variable. One of `"label"`, `"quarter"`,
#'   `"author"`, or `"none"`. Defaults to `"label"`.
#' @param since Date or character. Only include issues closed on or after this
#'   date. Defaults to 1 year ago.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return A tibble with columns `group`, `n_issues`, `median_days`, `mean_days`,
#'   `min_days`, `max_days`.
#'
#' @examples
#' \dontrun{
#' # Resolution time by label
#' pulse_issue_time("your-org/openafrR")
#'
#' # By quarter
#' pulse_issue_time("your-org/openafrR", by = "quarter")
#'
#' # Overall (no grouping)
#' pulse_issue_time("your-org/openafrR", by = "none")
#' }
#'
#' @export
pulse_issue_time <- function(repo,
                             by    = "label",
                             since = Sys.Date() - 365,
                             .token = NULL) {

  since <- as.Date(since)
  r     <- .repo_parse(repo)

  by <- match.arg(by, c("label", "quarter", "author", "none"))

  cli::cli_alert_info("Fetching closed issues for {repo}...")

  raw <- tryCatch(
    .gh_paginate(
      "/repos/{owner}/{repo}/issues",
      owner = r$owner, repo = r$repo,
      state = "closed", since = format(since, "%Y-%m-%dT00:00:00Z"),
      .limit = Inf, .token = .token
    ),
    error = function(e) rlang::abort(glue::glue("Could not fetch issues: {conditionMessage(e)}"), call = NULL)
  )

  issues <- .parse_issues(raw)

  if (nrow(issues) == 0) {
    cli::cli_alert_warning("No closed issues found for {repo} since {since}.")
    return(tibble::tibble(group = character(), n_issues = integer(),
                  median_days = numeric(), mean_days = numeric(),
                  min_days = numeric(), max_days = numeric()))
  }

  # Filter to issues that have both dates
  issues <- issues[!is.na(issues$created_at) & !is.na(issues$closed_at), ]
  issues$days_open <- as.numeric(difftime(issues$closed_at, issues$created_at, units = "days"))
  issues <- issues[issues$days_open >= 0, ]

  if (nrow(issues) == 0) {
    cli::cli_alert_warning("No issues with valid open/close dates found.")
    return(tibble::tibble(group = character(), n_issues = integer(),
                  median_days = numeric(), mean_days = numeric(),
                  min_days = numeric(), max_days = numeric()))
  }

  # ── Grouping ────────────────────────────────────────────────────────────────
  if (by == "none") {
    return(tibble::tibble(
      group       = "all",
      n_issues    = nrow(issues),
      median_days = round(median(issues$days_open), 1),
      mean_days   = round(mean(issues$days_open),   1),
      min_days    = min(issues$days_open),
      max_days    = max(issues$days_open)
    ))
  }

  if (by == "quarter") {
    issues$group <- paste0(format(issues$closed_at, "%Y"), " Q",
                           ceiling(as.integer(format(issues$closed_at, "%m")) / 3))
  } else if (by == "author") {
    issues$group <- issues$author
  } else {  # label
    # Expand: one row per label per issue
    expanded <- do.call(rbind, lapply(seq_len(nrow(issues)), function(i) {
      lbls <- trimws(strsplit(issues$labels[i], ",")[[1]])
      if (length(lbls) == 0 || all(nchar(lbls) == 0)) lbls <- "(no label)"
      data.frame(group = lbls, days_open = issues$days_open[i], stringsAsFactors = FALSE)
    }))
    issues <- expanded
  }

  # Aggregate
  groups <- split(issues$days_open, issues$group)
  out <- do.call(rbind, lapply(names(groups), function(g) {
    x <- groups[[g]]
    data.frame(
      group       = g,
      n_issues    = length(x),
      median_days = round(median(x), 1),
      mean_days   = round(mean(x),   1),
      min_days    = min(x),
      max_days    = max(x),
      stringsAsFactors = FALSE
    )
  }))

  tibble::as_tibble(out[order(out$median_days), ])
}


#' Calculate development velocity over time
#'
#' Returns weekly commit counts and PR merge counts, optionally broken down by
#' author. Useful for spotting slowdowns, sprint bursts, or contributor churn.
#'
#' @param repo Character. Repository in `"owner/repo"` format.
#' @param local_path Character (optional). Path to a local clone. If supplied,
#'   uses `gert` for richer local history. If `NULL`, uses the GitHub API.
#' @param since Date. Start date. Defaults to 6 months ago.
#' @param by Character. `"week"` or `"month"`. Defaults to `"week"`.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return A tibble with columns `period`, `commits`, `authors`, `prs_merged`.
#'
#' @examples
#' \dontrun{
#' pulse_velocity("your-org/openafrR", local_path = "~/projects/openafrR")
#'
#' # Monthly view
#' pulse_velocity("your-org/openafrR", by = "month")
#' }
#'
#' @export
pulse_velocity <- function(repo,
                           local_path = NULL,
                           since      = Sys.Date() - 180,
                           by         = "week",
                           .token     = NULL) {

  since <- as.Date(since)
  by    <- match.arg(by, c("week", "month"))
  r     <- .repo_parse(repo)

  # ── Get commits ──────────────────────────────────────────────────────────────
  if (!is.null(local_path) && requireNamespace("gert", quietly = TRUE)) {
    cli::cli_alert_info("Reading local Git history...")
    raw_log <- tryCatch(
      gert::git_log(repo = local_path, max = 2000),
      error = function(e) NULL
    )
    commits <- if (!is.null(raw_log)) .parse_commits_local(raw_log) else .empty_commits_tbl()
  } else {
    cli::cli_alert_info("Fetching commits from GitHub API...")
    raw <- tryCatch(
      .gh_paginate("/repos/{owner}/{repo}/commits",
                   owner = r$owner, repo = r$repo,
                   since = format(since, "%Y-%m-%dT00:00:00Z"),
                   .limit = 500, .token = .token),
      error = function(e) list()
    )
    commits <- .parse_commits_gh(raw)
  }

  if (nrow(commits) == 0) {
    cli::cli_alert_warning("No commits found.")
    return(tibble::tibble(period = character(), commits = integer(), authors = integer()))
  }

  commits <- commits[commits$date >= since, ]

  # ── Period bucket ────────────────────────────────────────────────────────────
  if (by == "week") {
    commits$period <- format(commits$date - as.integer(format(commits$date, "%u")) + 1, "%Y-%m-%d")
  } else {
    commits$period <- format(commits$date, "%Y-%m")
  }

  groups    <- split(seq_len(nrow(commits)), commits$period)
  out_rows  <- lapply(names(groups), function(p) {
    idx <- groups[[p]]
    data.frame(
      period  = p,
      commits = length(idx),
      authors = length(unique(commits$author[idx])),
      stringsAsFactors = FALSE
    )
  })

  out <- tibble::as_tibble(do.call(rbind, out_rows))
  out[order(out$period), ]
}
