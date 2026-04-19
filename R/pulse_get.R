#' Fetch a single GitHub endpoint and return a tidy tibble
#'
#' The primary data-fetching function in gitpulse. Replaces the need to call
#' `gh::gh()` directly and manually wrangle the list response. Give it a repo
#' and an endpoint name, get back a clean tibble with correct column types.
#'
#' @param repo Character. Repository in `"owner/repo"` format.
#' @param endpoint Character. One of `"clones"`, `"views"`, `"stars"`,
#'   `"forks"`, `"issues"`, `"contributors"`, `"releases"`, `"commits"`,
#'   `"referrers"`, `"paths"`.
#' @param ... Additional arguments passed to the underlying `gh::gh()` call.
#'   For example `state = "closed"` when `endpoint = "issues"`.
#' @param .limit Maximum number of records to return. Defaults to `Inf`
#'   (all pages). Set to a number for faster exploratory calls.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return A tibble. Column names and types are consistent across calls.
#'
#' @examples
#' \dontrun{
#' # Clones over the last 14 days
#' pulse_get("tidyverse/dplyr", "clones")
#'
#' # All open issues
#' pulse_get("tidyverse/dplyr", "issues", state = "open")
#'
#' # Closed issues
#' pulse_get("tidyverse/dplyr", "issues", state = "closed")
#'
#' # Top contributors
#' pulse_get("tidyverse/dplyr", "contributors")
#'
#' # All releases
#' pulse_get("tidyverse/dplyr", "releases")
#' }
#'
#' @export
pulse_get <- function(repo, endpoint, ..., .limit = Inf, .token = NULL) {
  r <- .repo_parse(repo)
  .gh_rate_check(.token)

  endpoint_map <- list(
    clones = list(
      path = "/repos/{owner}/{repo}/traffic/clones",
      extra = list(.accept = "application/vnd.github.v3+json"),
      paginate = FALSE
    ),
    views = list(
      path = "/repos/{owner}/{repo}/traffic/views",
      extra = list(),
      paginate = FALSE
    ),
    stars = list(
      path = "/repos/{owner}/{repo}/stargazers",
      extra = list(.accept = "application/vnd.github.v3.star+json"),
      paginate = TRUE
    ),
    forks = list(
      path = "/repos/{owner}/{repo}/forks",
      extra = list(),
      paginate = TRUE
    ),
    issues = list(
      path = "/repos/{owner}/{repo}/issues",
      extra = list(state = "open", filter = "all"),
      paginate = TRUE
    ),
    contributors = list(
      path = "/repos/{owner}/{repo}/contributors",
      extra = list(),
      paginate = TRUE
    ),
    releases = list(
      path = "/repos/{owner}/{repo}/releases",
      extra = list(),
      paginate = TRUE
    ),
    commits = list(
      path = "/repos/{owner}/{repo}/commits",
      extra = list(),
      paginate = TRUE
    ),
    referrers = list(
      path = "/repos/{owner}/{repo}/traffic/popular/referrers",
      extra = list(),
      paginate = FALSE
    ),
    paths = list(
      path = "/repos/{owner}/{repo}/traffic/popular/paths",
      extra = list(),
      paginate = FALSE
    )
  )

  spec <- endpoint_map[[endpoint]]
  if (is.null(spec)) {
    rlang::abort(glue::glue('Unknown endpoint: "{endpoint}". Valid options: {paste(names(endpoint_map), collapse = ", ")}'), call = NULL)
  }

  # Merge user ... args over spec defaults (user wins)
  user_args <- list(...)
  call_args <- utils::modifyList(spec$extra, user_args)
  
  # Base request arguments
  call_args <- c(
    list(spec$path, owner = r$owner, repo = r$repo),
    call_args
  )
  
  # ONLY attach token if it exists
  if (!is.null(.token)) {
    call_args$.token <- .token
  }
  
  # Pagination control
  if (spec$paginate) {
    call_args[[".limit"]] <- .limit
  }
  if (spec$paginate) call_args[[".limit"]] <- .limit

  raw <- do.call(.gh_call, call_args)

  # Dispatch to the right parser
  parser <- .endpoint_dispatch(endpoint)
  parser(raw, endpoint)
}
