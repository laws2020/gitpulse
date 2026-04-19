#' Cache any gh() call to disk to avoid repeated API hits
#'
#' Wraps any `gh::gh()` call with a disk-based JSON cache. On the first call
#' the result is fetched from GitHub and written to `~/.pulse_cache/`. On
#' subsequent calls within `ttl_hours`, the cached result is returned instantly
#' without touching the API.
#'
#' This is especially useful inside Shiny apps where the same data would
#' otherwise be re-fetched on every user session.
#'
#' @param endpoint Character. A GitHub API endpoint path, e.g.
#'   `"GET /repos/{owner}/{repo}/traffic/clones"`.
#' @param ... Named arguments passed directly to `gh::gh()`, e.g.
#'   `owner = "tidyverse"`, `repo = "dplyr"`.
#' @param .ttl_hours Numeric. How many hours before the cache is considered
#'   stale and the API is re-hit. Defaults to `24`. GitHub traffic data only
#'   updates once per day, so 24 is sensible for most endpoints.
#' @param .cache_dir Character. Directory to store cache files. Defaults to
#'   `~/.pulse_cache`.
#' @param .force Logical. If `TRUE`, ignore any cached data and always fetch
#'   fresh from the API. Defaults to `FALSE`.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return The raw response from `gh::gh()` — a list, exactly as `gh` returns
#'   it. Pipe into `pulse_get()` or the appropriate parser if you need a tibble.
#'
#' @examples
#' \dontrun{
#' # Cached clone data — only hits the API once per 24 hours
#' pulse_cached(
#'   "GET /repos/{owner}/{repo}/traffic/clones",
#'   owner = "your-org",
#'   repo  = "openafrR"
#' )
#'
#' # Force a fresh fetch regardless of cache age
#' pulse_cached(
#'   "GET /repos/{owner}/{repo}/traffic/clones",
#'   owner  = "your-org",
#'   repo   = "openafrR",
#'   .force = TRUE
#' )
#'
#' # Cache for only 6 hours
#' pulse_cached(
#'   "GET /repos/{owner}/{repo}/issues",
#'   owner      = "your-org",
#'   repo       = "openafrR",
#'   state      = "open",
#'   .ttl_hours = 6
#' )
#' }
#'
#' @export
pulse_cached <- function(endpoint, ..., .ttl_hours = 24, .cache_dir = NULL,
                         .force = FALSE, .token = NULL) {
  # Build a cache key from the endpoint + all named args
  args     <- list(...)
  key_args <- args[!startsWith(names(args), ".")]  # exclude .token etc
  cache_key <- paste0(
    gsub("[^a-zA-Z0-9]", "_", endpoint), "__",
    paste(names(key_args), unlist(key_args), sep = "=", collapse = "__")
  )

  cache_file <- .cache_path(cache_key, "raw", cache_dir = .cache_dir)

  # Return cached data if fresh and not forced
  if (!.force) {
    cached <- .cache_read(cache_file, ttl_hours = .ttl_hours)
    if (!is.null(cached)) {
      cli::cli_alert_info("Using cached data (< {.ttl_hours}h old). Use `.force = TRUE` to refresh.")
      return(cached)
    }
  }

  # Fetch from API
  .gh_rate_check(.token)
  raw <- do.call(.gh_call, c(list(endpoint), args, list(.token = .token)))

  # Write to cache
  .cache_write(cache_file, raw)
  cli::cli_alert_success("Fetched from GitHub API and cached to {.path {cache_file}}")

  invisible(raw)
}


#' Clear the gitpulse local cache
#'
#' Deletes all cached files in `~/.pulse_cache` (or a custom directory).
#' Useful when you want to force a full refresh of all data.
#'
#' @param cache_dir Character. The cache directory to clear. Defaults to
#'   `~/.pulse_cache`.
#' @param repo Character (optional). If supplied, only files for this
#'   `"owner/repo"` are deleted. If `NULL` (default), all cached files
#'   are removed.
#'
#' @return Invisibly returns the number of files deleted.
#'
#' @examples
#' \dontrun{
#' # Clear everything
#' pulse_cache_clear()
#'
#' # Clear only one repo
#' pulse_cache_clear(repo = "your-org/openafrR")
#' }
#'
#' @export
pulse_cache_clear <- function(cache_dir = NULL, repo = NULL) {
  cache_dir <- cache_dir %||% fs::path(fs::path_home(), ".pulse_cache")
  if (!fs::dir_exists(cache_dir)) {
    cli::cli_alert_info("Cache directory does not exist: {.path {cache_dir}}")
    return(invisible(0L))
  }

  files <- fs::dir_ls(cache_dir, glob = "*.json")

  if (!is.null(repo)) {
    safe_name <- gsub("/", "_", repo)
    files <- files[startsWith(basename(files), safe_name)]
  }

  if (length(files) == 0) {
    cli::cli_alert_info("No cache files found to delete.")
    return(invisible(0L))
  }

  fs::file_delete(files)
  cli::cli_alert_success("Deleted {length(files)} cache file{?s}.")
  invisible(length(files))
}
