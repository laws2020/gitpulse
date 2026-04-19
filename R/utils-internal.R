# ── Internal utilities ────────────────────────────────────────────────────────
# These functions are never exported. They are the shared foundation used by
# all public-facing functions. Prefixed with . to signal internal use.

# ── API & HTTP ────────────────────────────────────────────────────────────────

#' Thin wrapper around gh::gh() with consistent error handling
#' @noRd
.gh_call <- function(endpoint, ..., .token = NULL) {
  tryCatch(
    gh::gh(endpoint, ..., .token = .token),
    error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("404", msg)) {
        rlang::abort(glue::glue("Repository not found or you lack access. Check the repo name and your token.\n  Endpoint: {endpoint}"), call = NULL)
      } else if (grepl("401|403", msg)) {
        rlang::abort(glue::glue("Authentication failed. Run gh::gh_whoami() to check your token.\n  Endpoint: {endpoint}"), call = NULL)
      } else if (grepl("rate limit", msg, ignore.case = TRUE)) {
        rlang::abort("GitHub API rate limit exceeded. Wait an hour or use pulse_cached() to avoid repeated calls.", call = NULL)
      } else {
        rlang::abort(glue::glue("GitHub API error: {msg}"), call = NULL)
      }
    }
  )
}

#' Paginate a gh endpoint, returning all results as a flat list
#' @noRd
.gh_paginate <- function(endpoint, ..., .limit = Inf, .token = NULL) {
  gh::gh(endpoint, ..., .limit = .limit, .token = .token)
}

#' Check remaining rate limit and warn if low
#' @noRd
.gh_rate_check <- function(.token = NULL) {
  tryCatch({
    limits <- gh::gh_rate_limit(.token = .token)
    remaining <- limits$resources$core$remaining
    if (remaining < 100) {
      rlang::warn(glue::glue("Only {remaining} GitHub API requests remaining this hour. Consider using pulse_cached()."))
    }
    invisible(remaining)
  }, error = function(e) invisible(NULL))
}

# ── Repo string parsing ───────────────────────────────────────────────────────

#' Split "owner/repo" into a named list
#' @noRd
.repo_parse <- function(repo) {
  parts <- strsplit(repo, "/", fixed = TRUE)[[1]]
  if (length(parts) != 2 || any(nchar(parts) == 0)) {
    rlang::abort(glue::glue('`repo` must be in "owner/repo" format. Got: "{repo}"'), call = NULL)
  }
  list(owner = parts[1], repo = parts[2])
}

# ── Type coercion helpers ─────────────────────────────────────────────────────

#' Replace NULL with NA safely, used before tibble construction
#' @noRd
.null_to_na <- function(x) {
  if (is.null(x)) NA else x
}

#' Consistent ISO 8601 timestamp → Date / POSIXct conversion
#' @noRd
.safe_date <- function(x, as_posix = FALSE) {
  if (is.null(x) || is.na(x) || !nzchar(x)) return(NA)
  tryCatch(
    if (as_posix) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    else as.Date(substr(x, 1, 10)),
    error = function(e) NA
  )
}

# ── Endpoint → parser dispatch ────────────────────────────────────────────────

#' Map a user-facing endpoint name to its parser function
#' @noRd
.endpoint_dispatch <- function(endpoint) {
  dispatch <- list(
    clones       = .parse_traffic,
    views        = .parse_traffic,
    stars        = .parse_stars,
    forks        = .parse_forks,
    issues       = .parse_issues,
    contributors = .parse_contributors,
    releases     = .parse_releases,
    commits      = .parse_commits_gh,
    referrers    = .parse_referrers,
    paths        = .parse_paths
  )
  fn <- dispatch[[endpoint]]
  if (is.null(fn)) {
    rlang::abort(glue::glue('Unknown endpoint: "{endpoint}". Valid options: {paste(names(dispatch), collapse = ", ")}'), call = NULL)
  }
  fn
}

# ── Parsers ───────────────────────────────────────────────────────────────────

#' Parse clones or views traffic response → tibble
#' @noRd
.parse_traffic <- function(raw, endpoint) {
  items <- raw[[endpoint]]   # raw$clones or raw$views
  if (length(items) == 0) return(.empty_traffic_tbl())
  tibble::tibble(
    date   = as.Date(sapply(items, function(x) substr(.null_to_na(x$timestamp), 1, 10))),
    count  = sapply(items, function(x) .null_to_na(x$count)),
    unique = sapply(items, function(x) .null_to_na(x$uniques))
  )
}

#' Parse stargazers response → tibble
#' @noRd
.parse_stars <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(tibble::tibble(user = character(), starred_at = as.Date(character())))
  tibble::tibble(
    user       = sapply(raw, function(x) .null_to_na(x$user$login)),
    starred_at = as.Date(sapply(raw, function(x) substr(.null_to_na(x$starred_at), 1, 10)))
  )
}

#' Parse forks response → tibble
#' @noRd
.parse_forks <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(tibble::tibble(user = character(), created_at = as.Date(character())))
  tibble::tibble(
    user       = sapply(raw, function(x) .null_to_na(x$owner$login)),
    created_at = as.Date(sapply(raw, function(x) substr(.null_to_na(x$created_at), 1, 10))),
    full_name  = sapply(raw, function(x) .null_to_na(x$full_name))
  )
}

#' Parse issues response → tibble
#' @noRd
.parse_issues <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(.empty_issues_tbl())
  tibble::tibble(
    number     = sapply(raw, function(x) .null_to_na(x$number)),
    title      = sapply(raw, function(x) .null_to_na(x$title)),
    state      = sapply(raw, function(x) .null_to_na(x$state)),
    author     = sapply(raw, function(x) .null_to_na(x$user$login)),
    labels     = sapply(raw, function(x) paste(sapply(x$labels, `[[`, "name"), collapse = ", ")),
    created_at = as.Date(sapply(raw, function(x) substr(.null_to_na(x$created_at), 1, 10))),
    closed_at  = as.Date(sapply(raw, function(x) substr(.null_to_na(x$closed_at), 1, 10))),
    is_pr      = sapply(raw, function(x) !is.null(x$pull_request))
  ) |>
    dplyr::filter(!is_pr)   # issues only, not PRs
}

#' Parse contributors response → tibble
#' @noRd
.parse_contributors <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(tibble::tibble(user = character(), contributions = integer()))
  tibble::tibble(
    user          = sapply(raw, function(x) .null_to_na(x$login)),
    contributions = as.integer(sapply(raw, function(x) .null_to_na(x$contributions))),
    profile_url   = sapply(raw, function(x) .null_to_na(x$html_url)),
    avatar_url    = sapply(raw, function(x) .null_to_na(x$avatar_url))
  ) |>
    arrange(desc(contributions))
}

#' Parse releases response → tibble
#' @noRd
.parse_releases <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(.empty_releases_tbl())
  tibble::tibble(
    tag         = sapply(raw, function(x) .null_to_na(x$tag_name)),
    name        = sapply(raw, function(x) .null_to_na(x$name)),
    author      = sapply(raw, function(x) .null_to_na(x$author$login)),
    published_at = as.Date(sapply(raw, function(x) substr(.null_to_na(x$published_at), 1, 10))),
    prerelease  = sapply(raw, function(x) isTRUE(.null_to_na(x$prerelease))),
    draft       = sapply(raw, function(x) isTRUE(.null_to_na(x$draft))),
    url         = sapply(raw, function(x) .null_to_na(x$html_url))
  )
}

#' Parse GitHub commits (from API) → tibble
#' @noRd
.parse_commits_gh <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(.empty_commits_tbl())
  tibble::tibble(
    sha       = sapply(raw, function(x) substr(.null_to_na(x$sha), 1, 7)),
    message   = sapply(raw, function(x) strsplit(.null_to_na(x$commit$message), "\n")[[1]][1]),
    author    = sapply(raw, function(x) .null_to_na(x$commit$author$name)),
    date      = as.Date(sapply(raw, function(x) substr(.null_to_na(x$commit$author$date), 1, 10)))
  )
}

#' Parse referrers response → tibble
#' @noRd
.parse_referrers <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(tibble::tibble(referrer = character(), count = integer(), unique = integer()))
  tibble::tibble(
    referrer = sapply(raw, function(x) .null_to_na(x$referrer)),
    count    = as.integer(sapply(raw, function(x) .null_to_na(x$count))),
    unique   = as.integer(sapply(raw, function(x) .null_to_na(x$uniques)))
  ) |>
    arrange(desc(count))
}

#' Parse popular paths response → tibble
#' @noRd
.parse_paths <- function(raw, endpoint = NULL) {
  if (length(raw) == 0) return(tibble::tibble(path = character(), title = character(), count = integer(), unique = integer()))
  tibble::tibble(
    path   = sapply(raw, function(x) .null_to_na(x$path)),
    title  = sapply(raw, function(x) .null_to_na(x$title)),
    count  = as.integer(sapply(raw, function(x) .null_to_na(x$count))),
    unique = as.integer(sapply(raw, function(x) .null_to_na(x$uniques)))
  ) |>
    arrange(desc(count))
}

#' Parse gert git_log() output → aligned tibble
#' @noRd
.parse_commits_local <- function(log_df) {
  if (is.null(log_df) || nrow(log_df) == 0) return(.empty_commits_tbl())
  tibble::tibble(
    sha     = substr(log_df$commit, 1, 7),
    message = sapply(strsplit(log_df$summary, "\n"), `[`, 1),
    author  = log_df$author,
    date    = as.Date(log_df$time)
  )
}

# ── Empty tibble constructors (type-stable fallbacks) ─────────────────────────

#' @noRd
.empty_traffic_tbl <- function() {
  tibble::tibble(date = as.Date(character()), count = integer(), unique = integer())
}

#' @noRd
.empty_issues_tbl <- function() {
  tibble::tibble(
    number = integer(), title = character(), state = character(),
    author = character(), labels = character(),
    created_at = as.Date(character()), closed_at = as.Date(character()),
    is_pr = logical()
  )
}

#' @noRd
.empty_releases_tbl <- function() {
  tibble::tibble(
    tag = character(), name = character(), author = character(),
    published_at = as.Date(character()), prerelease = logical(),
    draft = logical(), url = character()
  )
}

#' @noRd
.empty_commits_tbl <- function() {
  tibble::tibble(sha = character(), message = character(), author = character(), date = as.Date(character()))
}

# ── Cache internals ───────────────────────────────────────────────────────────

#' Resolve the cache file path for a given repo + endpoint
#' @noRd
.cache_path <- function(repo, endpoint, cache_dir = NULL) {
  cache_dir <- cache_dir %||% fs::path(fs::path_home(), ".pulse_cache")
  fs::dir_create(cache_dir, recurse = TRUE)
  safe_name <- gsub("/", "_", repo)
  fs::path(cache_dir, glue::glue("{safe_name}_{endpoint}.json"))
}

#' Read a cache file; returns NULL if missing or stale
#' @noRd
.cache_read <- function(cache_file, ttl_hours = 24) {
  if (!fs::file_exists(cache_file)) return(NULL)
  tryCatch({
    stored <- jsonlite::fromJSON(cache_file, simplifyVector = FALSE)
    written_at <- as.POSIXct(stored$written_at, tz = "UTC")
    age_hours <- as.numeric(difftime(Sys.time(), written_at, units = "hours"))
    if (age_hours > ttl_hours) return(NULL)
    stored$data
  }, error = function(e) NULL)
}

#' Write data to a cache file with timestamp metadata
#' @noRd
.cache_write <- function(cache_file, data) {
  tryCatch({
    payload <- list(written_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), data = data)
    write(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null"), cache_file)
    invisible(cache_file)
  }, error = function(e) {
    rlang::warn(glue::glue("Could not write cache file: {cache_file}\n  {conditionMessage(e)}"))
    invisible(NULL)
  })
}

#' Check if a cache file is stale
#' @noRd
.cache_is_stale <- function(cache_file, ttl_hours = 24) {
  if (!fs::file_exists(cache_file)) return(TRUE)
  tryCatch({
    stored <- jsonlite::fromJSON(cache_file, simplifyVector = FALSE)
    written_at <- as.POSIXct(stored$written_at, tz = "UTC")
    age_hours <- as.numeric(difftime(Sys.time(), written_at, units = "hours"))
    age_hours > ttl_hours
  }, error = function(e) TRUE)
}

# ── Scaffold helpers ──────────────────────────────────────────────────────────

#' Copy a template file, filling in {owner} and {repo} placeholders
#' @noRd
.copy_template <- function(template_name, dest_path, vars = list()) {
  src <- system.file("templates", template_name, package = "gitpulse")
  if (!nzchar(src) || !fs::file_exists(src)) {
    rlang::abort(glue::glue("Template not found: {template_name}"), call = NULL)
  }
  content <- paste(readLines(src, warn = FALSE), collapse = "\n")
  for (nm in names(vars)) {
    content <- gsub(paste0("\\{\\{", nm, "\\}\\}"), vars[[nm]], content)
  }
  fs::dir_create(dirname(dest_path), recurse = TRUE)
  writeLines(content, dest_path)
  invisible(dest_path)
}

#' Write the GitHub Actions workflow YAML with repo-specific values filled in
#' @noRd
.write_actions_yml <- function(dest_dir, owner, repo) {
  .copy_template(
    "gitpulse-deploy.yml",
    fs::path(dest_dir, ".github", "workflows", "gitpulse-deploy.yml"),
    vars = list(owner = owner, repo = repo)
  )
}

#' Check that gh credentials and git config are usable; abort with clear message if not
#' @noRd
.check_usethis <- function() {
  tryCatch({
    who <- gh::gh_whoami()
    if (is.null(who$login)) rlang::abort("gh token found but login is NULL. Re-run gh auth login.", call = NULL)
    invisible(who$login)
  }, error = function(e) {
    rlang::abort(
      c("No GitHub credentials found.",
        "i" = "Run `gh auth login` in your terminal, or set the GITHUB_PAT environment variable.",
        "i" = "Then restart R and try again."),
      call = NULL
    )
  })
}
