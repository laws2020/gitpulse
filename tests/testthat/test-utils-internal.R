test_that(".repo_parse splits correctly", {
  r <- gitpulse:::.repo_parse("tidyverse/dplyr")
  expect_equal(r$owner, "tidyverse")
  expect_equal(r$repo,  "dplyr")
})

test_that(".repo_parse rejects bad format", {
  expect_error(gitpulse:::.repo_parse("nodash"),    "owner/repo")
  expect_error(gitpulse:::.repo_parse("a/b/c"),     "owner/repo")
  expect_error(gitpulse:::.repo_parse("/repo"),     "owner/repo")
})

test_that(".null_to_na returns NA for NULL", {
  expect_true(is.na(gitpulse:::.null_to_na(NULL)))
  expect_equal(gitpulse:::.null_to_na("hello"), "hello")
  expect_equal(gitpulse:::.null_to_na(42L), 42L)
})

test_that(".safe_date parses ISO 8601 correctly", {
  d <- gitpulse:::.safe_date("2024-03-15T12:00:00Z")
  expect_s3_class(d, "Date")
  expect_equal(d, as.Date("2024-03-15"))
})

test_that(".safe_date returns NA for bad input", {
  expect_true(is.na(gitpulse:::.safe_date(NULL)))
  expect_true(is.na(gitpulse:::.safe_date("")))
  expect_true(is.na(gitpulse:::.safe_date(NA)))
})

test_that(".parse_contributors returns correct tibble structure", {
  raw <- list(
    list(login = "alice", contributions = 50L, html_url = "https://github.com/alice", avatar_url = "https://avatars.example.com/alice"),
    list(login = "bob",   contributions = 20L, html_url = "https://github.com/bob",   avatar_url = "https://avatars.example.com/bob")
  )
  out <- gitpulse:::.parse_contributors(raw)
  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 2)
  expect_named(out, c("user", "contributions", "profile_url", "avatar_url"))
  expect_equal(out$user[1], "alice")   # sorted by contributions desc
})

test_that(".parse_contributors returns empty tibble for empty input", {
  out <- gitpulse:::.parse_contributors(list())
  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 0)
})

test_that(".parse_issues filters out pull requests", {
  raw <- list(
    list(number = 1L, title = "Real issue", state = "open",
         user = list(login = "alice"), labels = list(),
         created_at = "2024-01-01T00:00:00Z", closed_at = NULL,
         pull_request = NULL),
    list(number = 2L, title = "A PR",       state = "open",
         user = list(login = "bob"),   labels = list(),
         created_at = "2024-01-02T00:00:00Z", closed_at = NULL,
         pull_request = list(url = "https://api.github.com/repos/x/y/pulls/2"))
  )
  out <- gitpulse:::.parse_issues(raw)
  expect_equal(nrow(out), 1)
  expect_equal(out$number, 1L)
})

test_that(".parse_releases returns correct structure", {
  raw <- list(
    list(tag_name = "v1.0.0", name = "First release",
         author = list(login = "alice"),
         published_at = "2024-01-15T10:00:00Z",
         prerelease = FALSE, draft = FALSE,
         html_url = "https://github.com/x/y/releases/tag/v1.0.0")
  )
  out <- gitpulse:::.parse_releases(raw)
  expect_equal(nrow(out), 1)
  expect_equal(out$tag, "v1.0.0")
  expect_s3_class(out$published_at, "Date")
})

test_that(".cache_path creates directory and returns path", {
  withr::with_tempdir({
    p <- gitpulse:::.cache_path("org/repo", "clones", cache_dir = "test_cache")
    expect_true(dir.exists("test_cache"))
    expect_true(grepl("org_repo_clones\\.json$", p))
  })
})

test_that(".cache_write and .cache_read round-trip", {
  withr::with_tempdir({
    cache_file <- file.path(tempdir(), "test_cache.json")
    data       <- list(a = 1, b = "hello")
    gitpulse:::.cache_write(cache_file, data)
    result <- gitpulse:::.cache_read(cache_file, ttl_hours = 24)
    expect_equal(result$a, 1)
    expect_equal(result$b, "hello")
  })
})

test_that(".cache_read returns NULL for stale cache", {
  withr::with_tempdir({
    cache_file <- file.path(tempdir(), "stale_cache.json")
    # Write a cache with a timestamp 25 hours ago
    payload <- list(
      written_at = format(Sys.time() - 25 * 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      data = list(x = 1)
    )
    write(jsonlite::toJSON(payload, auto_unbox = TRUE), cache_file)
    result <- gitpulse:::.cache_read(cache_file, ttl_hours = 24)
    expect_null(result)
  })
})

test_that(".endpoint_dispatch returns a function for all valid endpoints", {
  valid <- c("clones", "views", "stars", "forks", "issues",
             "contributors", "releases", "commits", "referrers", "paths")
  for (ep in valid) {
    fn <- gitpulse:::.endpoint_dispatch(ep)
    expect_true(is.function(fn), info = paste("endpoint:", ep))
  }
})

test_that(".endpoint_dispatch errors on unknown endpoint", {
  expect_error(gitpulse:::.endpoint_dispatch("unicorns"), "Unknown endpoint")
})

test_that("pulse_issue_time handles no issues gracefully", {
  # This test mocks the gh call to return an empty list
  local_mocked_bindings(
    .gh_paginate = function(...) list(),
    .env = asNamespace("gitpulse")
  )
  result <- pulse_issue_time("test/repo", by = "none")
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})
