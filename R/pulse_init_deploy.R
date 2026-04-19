#' Scaffold a complete, deployable GitHub Pages dashboard
#'
#' Creates everything needed to run and deploy a Shinylive-powered GitHub
#' repository dashboard, including the Shiny app, data directory, and a
#' GitHub Actions workflow for automated daily prefetch and deployment.
#'
#' After running this function, you only need to:
#' 1. Commit and push the created files
#' 2. Enable GitHub Pages in your repo settings (source: `main` / `/docs`)
#'
#' @param repo Character. Target repository in `"owner/repo"` format.
#' @param pkg_name Character (optional). CRAN package name if applicable.
#' @param outdir Character. Where to create the dashboard files. Defaults to
#'   `"gitpulse"` (a subfolder in your current working directory).
#' @param theme Character. A `bslib` Bootswatch theme name. One of `"darkly"`,
#'   `"flatly"`, `"cosmo"`, `"lux"`, `"minty"`, `"sandstone"`, etc.
#'   Defaults to `"darkly"`.
#' @param overwrite Logical. If `TRUE`, overwrite existing files. Defaults to
#'   `FALSE` to protect existing work.
#'
#' @return Invisibly returns the path to the created dashboard directory.
#'
#' @examples
#' \dontrun{
#' # Minimal setup
#' pulse_init("laws2020/openafrR")
#'
#' # With CRAN metrics and custom theme
#' pulse_init(
#'   repo     = "laws2020/openafrR",
#'   pkg_name = "openafrR",
#'   theme    = "flatly",
#'   outdir   = "dashboard"
#' )
#' }
#'
#' @export
pulse_init <- function(repo,
                       pkg_name  = NULL,
                       outdir    = "gitpulse",
                       theme     = "darkly",
                       overwrite = FALSE) {

  .check_usethis()
  r <- .repo_parse(repo)

  cli::cli_alert_info("Scaffolding gitpulse dashboard for {repo}...")

  # -- Directories -------------------------------------------------------------
  fs::dir_create(fs::path(outdir, "data"), recurse = TRUE)
  fs::dir_create(fs::path(outdir, "www"),  recurse = TRUE)
  fs::dir_create(".github/workflows", recurse = TRUE)

  # -- app.R -------------------------------------------------------------------
  app_dest <- fs::path(outdir, "app.R")
  if (!fs::file_exists(app_dest) || overwrite) {
    app_content <- .render_app_template(
      repo     = repo,
      owner    = r$owner,
      reponame = r$repo,
      pkg_name = pkg_name %||% "",
      theme    = theme
    )
    writeLines(app_content, app_dest)
    cli::cli_alert_success("Created {.path {app_dest}}")
  } else {
    cli::cli_alert_warning("Skipped {.path {app_dest}} (already exists). Use `overwrite = TRUE` to replace.")
  }

  # -- GitHub Actions workflow -------------------------------------------------
  yml_dest <- ".github/workflows/gitpulse-deploy.yml"
  if (!fs::file_exists(yml_dest) || overwrite) {
    .write_actions_yml(
      dest_dir = ".",
      owner    = r$owner,
      repo     = r$repo
    )
    cli::cli_alert_success("Created {.path {yml_dest}}")
  } else {
    cli::cli_alert_warning("Skipped {.path {yml_dest}} (already exists).")
  }

  # -- .gitignore entry for cache ----------------------------------------------
  gitignore_path <- ".gitignore"
  cache_line     <- "~/.pulse_cache"
  if (fs::file_exists(gitignore_path)) {
    existing <- readLines(gitignore_path, warn = FALSE)
    if (!any(grepl(".pulse_cache", existing, fixed = TRUE))) {
      write(cache_line, gitignore_path, append = TRUE)
    }
  }

  # -- Summary -----------------------------------------------------------------
  cli::cli_rule()
  cli::cli_h2("gitpulse scaffold complete")
  cli::cli_alert_info("Next steps:")
  cli::cli_ol(c(
    "Run {.code pulse_prefetch('{repo}', outdir = '{outdir}/data')} to generate initial data snapshots",
    "Run {.code pulse_deploy('{outdir}')} to build and preview the app locally",
    "Commit and push all files (including {.path {outdir}/} and {.path .github/})",
    "Enable GitHub Pages: Settings -> Pages -> Source: main / /docs"
  ))

  invisible(outdir)
}


#' Deploy the dashboard to GitHub Pages via Shinylive
#'
#' Exports the Shiny app to a Shinylive static bundle and optionally pushes
#' it to the `gh-pages` branch or the `docs/` folder used by GitHub Pages.
#'
#' @param app_dir Character. Path to the directory containing `app.R`. This is
#'   the `outdir` you passed to `pulse_init()`. Defaults to `"gitpulse"`.
#' @param deploy_to Character. Where to export the static bundle. One of
#'   `"docs"` (exports to `./docs/`, then you push manually) or `"gh-pages"`
#'   (exports and pushes to the `gh-pages` branch automatically using `gert`).
#'   Defaults to `"docs"`.
#' @param preview Logical. If `TRUE`, open a local preview of the exported app
#'   before deploying. Requires `httpuv`. Defaults to `FALSE`.
#' @param .token GitHub PAT for pushing. Defaults to `gh::gh_token()`. Only
#'   used when `deploy_to = "gh-pages"`.
#'
#' @return Invisibly returns the path to the exported bundle.
#'
#' @examples
#' \dontrun{
#' # Build to docs/ then push manually
#' pulse_deploy("gitpulse", deploy_to = "docs")
#'
#' # Preview locally before pushing
#' pulse_deploy("gitpulse", preview = TRUE)
#'
#' # Auto-push to gh-pages branch
#' pulse_deploy("gitpulse", deploy_to = "gh-pages")
#' }
#'
#' @export
pulse_deploy <- function(app_dir    = "gitpulse",
                         deploy_to  = "docs",
                         preview    = FALSE,
                         .token     = NULL) {

  if (!requireNamespace("shinylive", quietly = TRUE)) {
    rlang::abort(
      c("Package `shinylive` is required for pulse_deploy().",
        "i" = "Install it with: install.packages('shinylive')"),
      call = NULL
    )
  }

  deploy_to <- match.arg(deploy_to, c("docs", "gh-pages"))
  out_path  <- if (deploy_to == "docs") "docs" else tempfile("gitpulse_export")

  cli::cli_alert_info("Exporting Shinylive bundle from {.path {app_dir}}...")
  fs::dir_create(out_path, recurse = TRUE)

  tryCatch(
    shinylive::export(app_dir, out_path),
    error = function(e) rlang::abort(glue::glue("Shinylive export failed: {conditionMessage(e)}"), call = NULL)
  )
  cli::cli_alert_success("Bundle exported to {.path {out_path}}")

  # -- Local preview -----------------------------------------------------------
  if (preview) {
    if (!requireNamespace("httpuv", quietly = TRUE)) {
      rlang::warn("`httpuv` not installed: skipping preview. Install with: install.packages('httpuv')")
    } else {
      cli::cli_alert_info("Opening local preview... (press Ctrl+C to stop)")
      httpuv::runStaticServer(out_path)
    }
  }

  # -- Push to gh-pages --------------------------------------------------------
  if (deploy_to == "gh-pages") {
    if (!requireNamespace("gert", quietly = TRUE)) {
      rlang::abort("Package `gert` is required to push to gh-pages. Install with: install.packages('gert')", call = NULL)
    }
    cli::cli_alert_info("Pushing to gh-pages branch...")
    tryCatch({
      # Ensure branch exists
      branches <- gert::git_branch_list()
      if (!"gh-pages" %in% branches$name) {
        gert::git_branch_create("gh-pages")
      }
      gert::git_branch_checkout("gh-pages")

      # Copy bundle content to repo root
      bundle_files <- fs::dir_ls(out_path, recurse = TRUE, type = "file")
      for (f in bundle_files) {
        rel  <- fs::path_rel(f, out_path)
        dest <- fs::path(".", rel)
        fs::dir_create(dirname(dest), recurse = TRUE)
        file.copy(f, dest, overwrite = TRUE)
      }

      gert::git_add(".")
      gert::git_commit(glue::glue("deploy: gitpulse update {format(Sys.time(), '%Y-%m-%d %H:%M UTC')}"))
      gert::git_push()
      gert::git_branch_checkout("main")
      cli::cli_alert_success("Deployed to gh-pages branch.")
    }, error = function(e) {
      rlang::abort(glue::glue("Could not push to gh-pages: {conditionMessage(e)}"), call = NULL)
    })
  }

  invisible(out_path)
}


#' Audit a Shiny app for Shinylive WebAssembly compatibility
#'
#' Scans an `app.R` file for `library()` and `require()` calls, checks which
#' packages are available as WebAssembly binaries on the r-wasm repository,
#' and estimates the download bundle size. Helps you trim unnecessary
#' dependencies before deployment to keep load times fast.
#'
#' @param app_file Character. Path to the `app.R` file to audit.
#'   Defaults to `"gitpulse/app.R"`.
#'
#' @return A tibble with columns `package`, `available_wasm`, `size_mb` (where
#'   known), and `suggestion`.
#'
#' @examples
#' \dontrun{
#' pulse_audit("gitpulse/app.R")
#' }
#'
#' @export
pulse_audit <- function(app_file = "gitpulse/app.R") {
  if (!fs::file_exists(app_file)) {
    rlang::abort(glue::glue("File not found: {app_file}"), call = NULL)
  }

  lines <- readLines(app_file, warn = FALSE)
  # Extract package names from library() and require() calls
  matches <- regmatches(
    lines,
    gregexpr('(?:library|require)\\(["\'\\s]*(\\w+)', lines, perl = TRUE)
  )
  pkgs <- unique(unlist(lapply(matches, function(m) {
    sub('(?:library|require)\\(["\'\\s]*(\\w+)', "\\1", m, perl = TRUE)
  })))
  pkgs <- pkgs[nchar(pkgs) > 0]

  if (length(pkgs) == 0) {
    cli::cli_alert_warning("No library() calls found in {app_file}.")
    return(invisible(NULL))
  }

  # Known wasm-available packages (curated common list)
  wasm_available <- c(
    "shiny", "bslib", "ggplot2", "dplyr", "tidyr", "tibble", "purrr",
    "jsonlite", "htmltools", "DT", "plotly", "reactable", "bsicons",
    "lubridate", "stringr", "forcats", "scales", "rlang", "glue",
    "cli", "fs", "httr2", "curl", "openssl"
  )

  # Packages known to NOT work in wasm
  wasm_unavailable <- c(
    "gh", "gert", "cranlogs", "dlstats", "usethis", "devtools",
    "remotes", "pak", "xml2", "rvest", "httr"
  )

  result <- tibble::tibble(
    package        = pkgs,
    available_wasm = pkgs %in% wasm_available,
    suggestion     = dplyr::case_when(
      pkgs %in% wasm_unavailable ~ "Remove: use pulse_prefetch() to fetch data before deployment",
      pkgs %in% wasm_available   ~ "OK",
      TRUE                       ~ "Unknown: verify at https://repo.r-wasm.org"
    )
  )

  n_ok  <- sum(result$available_wasm)
  n_bad <- sum(pkgs %in% wasm_unavailable)
  n_unk <- nrow(result) - n_ok - n_bad

  cli::cli_rule("pulse_audit: {app_file}")
  cli::cli_alert_success("{n_ok} package{?s} confirmed available for WebAssembly")
  if (n_bad > 0) cli::cli_alert_danger("{n_bad} package{?s} will NOT work in Shinylive: see suggestions")
  if (n_unk > 0) cli::cli_alert_warning("{n_unk} package{?s} with unknown wasm status: verify manually")

  result
}

# -- Internal app template renderer --------------------------------------------
#' Build the app.R content string with user values substituted
#' @noRd
.render_app_template <- function(repo, owner, reponame, pkg_name, theme) {
  has_cran <- nzchar(pkg_name)
  cran_tab <- if (has_cran) {
    '  nav_panel("CRAN Downloads",
    layout_columns(
      card(card_header("Daily Downloads (last 90 days)"), plotOutput("cran_daily_plot")),
      card(card_header("Monthly Trend"), plotOutput("cran_monthly_plot"))
    )
  ),'
  } else ""

  cran_server <- if (has_cran) {
    glue::glue('
  output$cran_daily_plot <- renderPlot({{
    df <- pulse_read("{repo}", "cran_daily", data_dir = "data")
    if (is.null(df)) return(NULL)
    ggplot2::ggplot(df, ggplot2::aes(x = as.Date(date), y = count)) +
      ggplot2::geom_col(fill = "#006B3C") +
      ggplot2::labs(x = NULL, y = "Downloads") +
      ggplot2::theme_minimal()
  }})
  output$cran_monthly_plot <- renderPlot({{
    df <- pulse_read("{repo}", "cran_daily", data_dir = "data")
    if (is.null(df)) return(NULL)
    df$month <- format(as.Date(df$date), "%Y-%m")
    agg <- aggregate(count ~ month, data = df, FUN = sum)
    ggplot2::ggplot(agg, ggplot2::aes(x = month, y = count, group = 1)) +
      ggplot2::geom_line(color = "#CE1126", size = 1.2) +
      ggplot2::geom_point(color = "#CE1126") +
      ggplot2::labs(x = NULL, y = "Downloads") +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
  }})')
  } else ""

  glue::glue('# Generated by gitpulse::pulse_init()
# Repo: {repo}
# Do NOT add gh, gert, or cranlogs here: data is pre-fetched as static JSON

library(shiny)
library(bslib)
library(gitpulse)
library(ggplot2)

ui <- page_navbar(
  title = "{reponame} Dashboard",
  theme = bs_theme(bootswatch = "{theme}", primary = "#006B3C"),

  nav_panel("\\U0001F4CA Overview",
    layout_columns(
      fill = FALSE,
      value_box("Clones",       textOutput("total_clones"),   showcase = bsicons::bs_icon("download"),      theme = "success"),
      value_box("Views",        textOutput("total_views"),    showcase = bsicons::bs_icon("eye-fill"),       theme = "info"),
      value_box("Contributors", textOutput("n_contributors"), showcase = bsicons::bs_icon("people-fill"),   theme = "primary"),
      value_box("Open Issues",  textOutput("n_issues"),       showcase = bsicons::bs_icon("bug"),           theme = "warning")
    ),
    layout_columns(
      card(card_header("Clones: last 14 days"), plotOutput("clones_plot")),
      card(card_header("Views: last 14 days"),  plotOutput("views_plot"))
    )
  ),

  nav_panel("\\U0001F465 Community",
    layout_columns(
      card(card_header("Top Contributors"), tableOutput("contributors_tbl")),
      card(card_header("Top Referrers"),    tableOutput("referrers_tbl"))
    )
  ),

  nav_panel("\\U0001F680 Releases",
    card(tableOutput("releases_tbl"))
  ),
  {cran_tab}

  nav_panel("\\U0001F6A8 Issues",
    card(tableOutput("issues_tbl"))
  )
)

server <- function(input, output, session) {{

  clones      <- pulse_read("{repo}", "clones",       data_dir = "data")
  views       <- pulse_read("{repo}", "views",        data_dir = "data")
  contributors <- pulse_read("{repo}", "contributors", data_dir = "data")
  issues      <- pulse_read("{repo}", "issues",       data_dir = "data")
  releases    <- pulse_read("{repo}", "releases",     data_dir = "data")
  referrers   <- pulse_read("{repo}", "referrers",    data_dir = "data")

  output$total_clones   <- renderText(if (!is.null(clones))  sum(clones$count,              na.rm = TRUE) else "N/A")
  output$total_views    <- renderText(if (!is.null(views))   sum(views$count,               na.rm = TRUE) else "N/A")
  output$n_contributors <- renderText(if (!is.null(contributors)) nrow(contributors)                      else "N/A")
  output$n_issues       <- renderText(if (!is.null(issues))  nrow(issues)                                 else "N/A")

  output$clones_plot <- renderPlot({{
    if (is.null(clones)) return(NULL)
    ggplot(clones, aes(x = date, y = count)) +
      geom_col(fill = "#006B3C", alpha = 0.8) +
      geom_line(aes(y = unique), color = "#FCD116", size = 1.1) +
      labs(x = NULL, y = "Clones") + theme_minimal()
  }})

  output$views_plot <- renderPlot({{
    if (is.null(views)) return(NULL)
    ggplot(views, aes(x = date, y = count)) +
      geom_area(fill = "#CE1126", alpha = 0.4) +
      geom_line(color = "#CE1126", size = 1.1) +
      labs(x = NULL, y = "Views") + theme_minimal()
  }})

  output$contributors_tbl <- renderTable({{
    if (is.null(contributors)) return(NULL)
    contributors[, c("user", "contributions")]
  }})

  output$referrers_tbl <- renderTable(referrers)
  output$releases_tbl  <- renderTable(if (!is.null(releases)) releases[, c("tag", "name", "published_at", "prerelease")] else NULL)
  output$issues_tbl    <- renderTable(if (!is.null(issues))   issues[,   c("number", "title", "author", "labels", "created_at")] else NULL)
  {cran_server}
}}

shinyApp(ui, server)
')
}
