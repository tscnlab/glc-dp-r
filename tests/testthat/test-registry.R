test_that("registry is flattened without hiding failures", {
  path <- make_registry_fixture()
  registry <- glc_packages(path, refresh = TRUE)

  expect_s3_class(registry, "glc_registry")
  expect_equal(nrow(registry), 3)
  expect_equal(registry$current_status, c("pass", "fail", "fail"))
  expect_equal(registry$has_latest_pass, c(TRUE, TRUE, FALSE))
  expect_true(registry$attestation_verified[[1]])
  expect_equal(registry$current_errors, c(0L, 2L, 3L))
})

test_that("registry search filters text, status, and passing availability", {
  registry <- glc_packages(make_registry_fixture(), refresh = TRUE)

  expect_equal(glc_search_packages("older", registry)$id, "older-pass")
  expect_equal(
    glc_search_packages(packages = registry, status = "pass")$id,
    "passing"
  )
  expect_equal(
    glc_search_packages(packages = registry, has_pass = FALSE)$id,
    "no-pass"
  )
})

test_that("validation coverage, counts and dates belong to the reported revision", {
  path <- make_registry_fixture()
  raw <- jsonlite::read_json(path)
  current <- raw$datasets[[2]]$current
  current$schema_version <- "3.2.0"
  current$validation_scope <- "not_determined"
  current$timestamp_utc <- "2026-12-01T04:30:00Z"
  current$error_count <- 47L
  current$warning_count <- 9L
  latest <- raw$datasets[[2]]$latest_pass
  latest$schema_version <- "3.1.0"
  latest$validation_scope <- "metadata_only"
  latest$timestamp_utc <- "2026-11-26T04:30:00Z"
  raw$datasets[[2]]$current <- current
  raw$datasets[[2]]$latest_pass <- latest
  write_fixture_json(raw, path)

  packages <- glc_packages(path)
  row <- packages[2, ]
  expect_identical(row$current_errors, 47L)
  expect_identical(row$current_warnings, 9L)
  expect_identical(row$current_validated_at, current$timestamp_utc)
  expect_identical(row$latest_pass_validated_at, latest$timestamp_utc)
  expect_identical(row$current_schema_version, "3.2.0")
  expect_identical(row$latest_pass_schema_version, "3.1.0")
  expect_identical(row$current_validation_scope, "not_determined")
  expect_identical(row$latest_pass_validation_scope, "metadata_only")
  expect_true(is.na(packages$latest_pass_validation_scope[[1]]))
  expect_identical(
    glc_explorer_registry_table(packages)$metadata_only,
    c(FALSE, TRUE, FALSE)
  )
})

test_that("malformed registries fail clearly", {
  path <- tempfile(fileext = ".json")
  write_fixture_json(list(generated_at_utc = "now"), path)
  expect_error(
    glc_packages(path, refresh = TRUE),
    "datasets",
    class = "glcdp_registry_error"
  )
})

test_that("default registry points to the official endpoint", {
  expect_equal(
    glc_default_registry(),
    "https://globallightcommons.github.io/glc-framework/registry/registry.json"
  )
})

test_that("remote opening selects immutable registry revisions", {
  registry_path <- make_registry_fixture()
  descriptor <- charToRaw('{"schema_version":"2.0.0","resources":[]}')
  response <- httr2::response(status_code = 200, body = descriptor)
  httr2::local_mocked_responses(list(response))

  expect_message(
    package <- glc_open(
      "older-pass",
      registry = registry_path,
      quiet = FALSE
    ),
    "latest passing"
  )
  expect_equal(package$commit, paste(rep("c", 40), collapse = ""))
  expect_true(package$verified)
})

test_that("packages without passing revisions require an explicit ref", {
  registry_path <- make_registry_fixture()
  expect_error(
    glc_open("no-pass", registry = registry_path),
    "No passing revision",
    class = "glcdp_no_passing_revision"
  )
})

test_that("current failures warn and arbitrary commits remain unverified", {
  registry_path <- make_registry_fixture()
  descriptor <- charToRaw('{"schema_version":"2.0.0","resources":[]}')
  httr2::local_mocked_responses(list(
    httr2::response(status_code = 200, body = descriptor)
  ))
  expect_warning(
    current <- glc_open(
      "no-pass",
      ref = "current",
      registry = registry_path,
      quiet = TRUE
    ),
    "status is.*fail",
    class = "glcdp_nonpassing_revision"
  )
  expect_true(current$verified)

  httr2::local_mocked_responses(list(
    httr2::response(status_code = 200, body = descriptor)
  ))
  unverified <- glc_open(
    "example/passing",
    ref = paste(rep("e", 40), collapse = ""),
    registry = registry_path,
    quiet = TRUE
  )
  expect_false(unverified$verified)
})
