#' Pre-fetch and snapshot all metrics to static JSON files
#'
#' Solves the core Shinylive limitation: because Shinylive runs entirely in the
#' browser (WebAssembly), it cannot make authenticated GitHub API calls at
#' runtime. `pulse_prefetch()` is designed to be run in a GitHub Actions
#' workflow on a schedule (e.g. daily). It fetches all metrics server-side,
#' writes them as static JSON files, and commits them to the repository.
#'
#' @param repos Character vector. One or more repositories in "owner/repo"
#'   format.
#' @param outdir Character. Directory where JSON files will be written.
#' @param pkg_names Named character vector (optional). Maps repo names to CRAN
#'   package names.
#' @param metrics Character vector. Which metric files to generate.
#' @param .token GitHub PAT. Defaults to `gh::gh_token()`.
#'
#' @return Invisibly returns a character vector of the JSON files written.
#'
#' @export
pulse_prefetch <- function(repos,
                           outdir    = "dashboard/data",
                           pkg_names = NULL,
                           metrics   = c("clones", "views", "stars", "issues",
                                         "contributors", "releases",
                                         "referrers", "paths", "cran_daily"),
                           .token    = NULL) {

  fs::dir_create(outdir, recurse = TRUE)
  written <- character(0)

  # Fetch available packages once for the check
  cli::cli_alert_info("Checking CRAN availability...")
  avail <- as.data.frame(utils::available.packages(repos = "https://cran.rstudio.com"))

  for (repo in repos) {
    r        <- .repo_parse(repo)
    safe     <- gsub("/", "_", repo)
    pkg_name <- pkg_names[[repo]]

    cli::cli_alert_info("Pre-fetching metrics for {repo}...")

    # -- GitHub metrics --------------------------------------------------------
    gh_metrics <- intersect(metrics, c("clones", "views", "stars", "issues",
                                       "contributors", "releases", "referrers", "paths"))

    for (ep in gh_metrics) {
      tryCatch({
        tbl  <- pulse_get(repo, ep, .token = .token)
        dest <- fs::path(outdir, glue::glue("{safe}_{ep}.json"))
        .write_snapshot(tbl, dest, repo = repo, endpoint = ep)
        written <- c(written, dest)
        cli::cli_alert_success("{ep} -> {dest}")
      }, error = function(e) {
        cli::cli_alert_warning("Could not fetch '{ep}' for {repo}: {conditionMessage(e)}")
      })
    }

    # -- CRAN daily ------------------------------------------------------------
    if ("cran_daily" %in% metrics && !is.null(pkg_name)) {
      if (requireNamespace("cranlogs", quietly = TRUE)) {

        if (pkg_name %in% avail$Package) {
          tryCatch({
            # Using explicit dates to avoid "last-90-days" shorthand errors
            end_d   <- Sys.Date()
            start_d <- end_d - 90

            tbl <- tibble::as_tibble(
              cranlogs::cran_downloads(
                pkg_name,
                from = as.character(start_d),
                to = as.character(end_d)
              )
            )

            dest <- fs::path(outdir, glue::glue("{safe}_cran_daily.json"))
            .write_snapshot(tbl, dest, repo = repo, endpoint = "cran_daily")
            written <- c(written, dest)
            cli::cli_alert_success("cran_daily -> {dest}")
          }, error = function(e) {
            cli::cli_alert_warning("Could not fetch CRAN data for '{pkg_name}': {conditionMessage(e)}")
          })
        } else {
          cli::cli_alert_info("Skipping CRAN logs: {pkg_name} is not on CRAN.")
        }
      }
    }

    # -- Write a combined manifest ---------------------------------------------
    manifest_dest <- fs::path(outdir, glue::glue("{safe}_manifest.json"))
    manifest <- list(
      repo        = repo,
      fetched_at  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      metrics     = metrics,
      pkg_name    = pkg_name %||% NA
    )
    write(jsonlite::toJSON(manifest, auto_unbox = TRUE, null = "null"), manifest_dest)
    written <- c(written, manifest_dest)
  }

  cli::cli_alert_success("Pre-fetch complete. {length(written)} file(s) written to {.path {outdir}}")
  invisible(written)
}


#' Read a pre-fetched JSON snapshot back into a tibble
#'
#' @export
pulse_read <- function(repo, endpoint, data_dir = "data") {
  safe <- gsub("/", "_", repo)
  path <- fs::path(data_dir, glue::glue("{safe}_{endpoint}.json"))

  if (!fs::file_exists(path)) {
    rlang::warn(glue::glue("Snapshot not found: {path}\nRun pulse_prefetch() to generate it."))
    return(NULL)
  }

  tryCatch({
    stored <- jsonlite::fromJSON(path, simplifyVector = TRUE)
    tbl    <- tibble::as_tibble(stored$data)

    # Restore date columns
    date_cols <- names(tbl)[sapply(tbl, function(x) all(grepl("^\\d{4}-\\d{2}-\\d{2}$", stats::na.omit(x))))]
    for (col in date_cols) tbl[[col]] <- as.Date(tbl[[col]])
    tbl
  }, error = function(e) {
    rlang::warn(glue::glue("Could not read snapshot {path}: {conditionMessage(e)}"))
    NULL
  })
}

# -- Internal snapshot writer --------------------------------------------------
#' @noRd
.write_snapshot <- function(tbl, dest, repo, endpoint) {
  tbl_json <- tbl
  for (col in names(tbl_json)) {
    if (inherits(tbl_json[[col]], "Date")) {
      tbl_json[[col]] <- format(tbl_json[[col]], "%Y-%m-%d")
    }
  }
  payload <- list(
    repo       = repo,
    endpoint   = endpoint,
    fetched_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    nrow       = nrow(tbl),
    data       = tbl_json
  )
  write(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null"), dest)
  invisible(dest)
}
