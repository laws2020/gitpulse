test_that("pulse_get validates repo format", {
  expect_error(pulse_get("nodash", "clones"), "owner/repo")
})

test_that("pulse_get rejects unknown endpoints", {
  expect_error(pulse_get("tidyverse/dplyr", "unicorns"), "Unknown endpoint")
})

test_that("pulse_cached returns cached data on second call", {
  withr::with_tempdir({
    # MOCK: Prevent pulse_cached from trying to reach GitHub to validate the repo
    local_mocked_bindings(
      .gh_call = function(...) list(count = 5L, uniques = 3L),
      .env = asNamespace("gitpulse")
    )

    # Write a fresh cache manually
    cache_dir  <- file.path(getwd(), "cache")
    dir.create(cache_dir)

    # The key must match exactly what pulse_cached generates
    key      <- "GET__repos__owner___repo__traffic_clones____owner=testorg__repo=testrepo"
    cache_f  <- file.path(cache_dir, paste0(key, "__raw.json"))
    payload  <- list(
      written_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      data = list(count = 5L, uniques = 3L)
    )
    write(jsonlite::toJSON(payload, auto_unbox = TRUE), cache_f)

    result <- pulse_cached(
      "GET /repos/{owner}/{repo}/traffic/clones",
      owner = "testorg", repo = "testrepo",
      .cache_dir = cache_dir
    )
    expect_equal(result$count, 5L)
  })
})

test_that("pulse_cache_clear removes files", {
  withr::with_tempdir({
    cache_dir <- file.path(getwd(), "testcache")
    dir.create(cache_dir)
    writeLines("test", file.path(cache_dir, "some_file.json"))
    n <- pulse_cache_clear(cache_dir = cache_dir)
    expect_equal(n, 1L)
    expect_equal(length(list.files(cache_dir)), 0)
  })
})

test_that("pulse_cache_clear handles missing directory gracefully", {
  # Standardizing path for cross-platform compatibility
  tmp_path <- file.path(tempdir(), "does_not_exist_gitpulse_xyz")
  n <- pulse_cache_clear(cache_dir = tmp_path)
  expect_equal(n, 0L)
})

test_that("pulse_prefetch writes JSON files", {
  withr::with_tempdir({
    # Mock pulse_get to avoid real API calls
    local_mocked_bindings(
      pulse_get = function(repo, endpoint, ...) {
        tibble::tibble(date = as.Date("2024-01-01"), count = 5L, unique = 3L)
      },
      .env = asNamespace("gitpulse")
    )
    written <- pulse_prefetch(
      repos   = "test/repo",
      outdir  = "data",
      metrics = c("clones")
    )
    expect_true(file.exists("data/test_repo_clones.json"))
    expect_true(file.exists("data/test_repo_manifest.json"))
  })
})

test_that("pulse_read returns NULL with warning for missing file", {
  withr::with_tempdir({
    expect_warning(
      result <- pulse_read("test/repo", "clones", data_dir = "."),
      "Snapshot not found"
    )
    expect_null(result)
  })
})

test_that("pulse_read round-trips a tibble", {
  withr::with_tempdir({
    # Write a snapshot manually using the internal helper
    tbl <- tibble::tibble(date = as.Date("2024-01-01"), count = 5L, unique = 3L)
    gitpulse:::`.write_snapshot`(tbl, "test_repo_clones.json", repo = "test/repo", endpoint = "clones")

    result <- pulse_read("test/repo", "clones", data_dir = ".")
    expect_s3_class(result, "tbl_df")
    expect_equal(nrow(result), 1)
  })
})

test_that("pulse_audit detects unavailable packages", {
  withr::with_tempfile("app_f", fileext = ".R", {
    writeLines(c(
      "library(shiny)",
      "library(ggplot2)",
      "library(gh)",
      "library(gert)"
    ), app_f)
    result <- pulse_audit(app_f)
    expect_s3_class(result, "tbl_df")

    gh_row   <- result[result$package == "gh",   ]
    gg_row   <- result[result$package == "ggplot2", ]

    # These expectations match current Shinylive limitations
    expect_false(gh_row$available_wasm)
    expect_true(gg_row$available_wasm)
  })
})

test_that("pulse_init creates expected files", {
  withr::with_tempdir({
    # Mocking internal setup helpers to avoid environment side-effects
    local_mocked_bindings(
      .check_usethis = function() invisible("testuser"),
      .write_actions_yml = function(...) invisible(NULL),
      .env = asNamespace("gitpulse")
    )

    pulse_init("test/repo", outdir = "board", theme = "flatly")

    expect_true(file.exists("board/app.R"))
    expect_true(dir.exists("board/data"))

    content <- readLines("board/app.R")
    expect_true(any(grepl("flatly", content)))
    expect_true(any(grepl("test/repo", content)))
  })
})
