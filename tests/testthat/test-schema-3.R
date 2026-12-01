schema_fixture_manifest <- function(root) {
  write_fixture_json(
    list(
      manifest_version = "1.0",
      repository = "example/fixture",
      commit = strrep("a", 40L),
      registry_verified = TRUE
    ),
    file.path(root, "glcdp-manifest.json")
  )
}

test_that("recording metadata and calibration declarations survive import", {
  for (version in c("3.1.0", "3.2.0")) {
    root <- make_glc_fixture(version)
    datasets <- fixture_read_datasets(root)
    datasets[[1]]$dataset_recording_duration <- 1.5
    datasets[[1]]$dataset_recording_duration_unit <- "week"
    datasets[[1]]$dataset_recording_contiguity <- "noncontiguous"
    fixture_write_datasets(root, datasets)
    statistics <- list(
      list(
        variable = "age",
        statistic = "mean",
        value = 42.5,
        unit = "years",
        population = "study"
      ),
      list(
        variable = "age",
        statistic = "median",
        value = 41,
        unit = "years",
        population = "study_group",
        study_group_name = "main"
      )
    )
    study <- list(
      study_internal_id = "S1",
      study_groups = list(list(study_group_name = "main")),
      summary_statistics = statistics
    )
    write_fixture_json(list(study), file.path(root, "data", "study.json"))
    calibration <- if (version == "3.2.0") "uncalibrated" else "2025-02-14"
    devices <- list(list(
      device_internal_id = "D1",
      device_calibration_date = calibration
    ))
    write_fixture_json(devices, file.path(root, "data", "devices.json"))

    schema_fixture_manifest(root)
    package <- glc_open(root)
    inventory <- glc_datasets(package)
    expect_identical(inventory$recording_duration, 1.5)
    expect_identical(inventory$recording_duration_unit, "week")
    expect_identical(inventory$recording_contiguity, "noncontiguous")
    metadata <- glc_metadata(package, resources = c("study", "devices"))
    expect_identical(metadata$study$summary_statistics[[1]]$value, c(42.5, 41))
    expect_identical(
      metadata$study$summary_statistics[[1]]$study_group_name,
      c(NA, "main")
    )
    expect_identical(metadata$devices$device_calibration_date, calibration)
    plan <- glc_collection_plan(package, variable_scope = "all")
    expect_identical(plan$metadata$version, "1.0.0")
    expect_identical(plan$metadata$devices$calibration_date, calibration)
    extensions <- plan$metadata$extensions
    dataset <- extensions$metadata[[which(extensions$resource == "datasets")]]
    expect_identical(dataset$dataset_recording_duration, 1.5)
    study <- extensions$metadata[[which(extensions$resource == "study")]]
    expect_identical(
      vapply(study$summary_statistics, function(x) x$value, numeric(1)),
      c(42.5, 41)
    )
    expect_identical(study$summary_statistics[[2]]$study_group_name, "main")
    data <- glc_collect(glc_read(package, "all"))
    expect_identical(data$lux, c(12.5, 15))
    expect_s3_class(data$quality, "factor")
    expect_s3_class(data$Datetime, "POSIXct")
    expect_identical(attr(data$Datetime, "tzone"), "Europe/Berlin")
  }
})

test_that("metadata-only and mixed packages use only declared recordings", {
  root <- make_glc_fixture("3.2.0")
  descriptor_path <- file.path(root, "datapackage.json")
  descriptor <- jsonlite::read_json(descriptor_path)
  descriptor$resources <- Filter(
    function(r) r$name != "notes",
    descriptor$resources
  )
  write_fixture_json(descriptor, descriptor_path)
  recorded <- fixture_read_datasets(root)[[1]]
  omitted <- recorded
  omitted$dataset_internal_id <- "DS2"
  omitted$dataset_file <- omitted$dataset_variable_terms <- NULL
  empty <- omitted
  empty$dataset_internal_id <- "DS3"
  empty$dataset_file <- list()
  fixture_write_datasets(root, list(omitted, empty))
  schema_fixture_manifest(root)

  package <- glc_open(root)
  expect_identical(glc_datasets(package)$file_count, c(0L, 0L))
  expect_equal(glc_summary(package)$metadata_only_dataset_count, 2L)
  expect_equal(glc_summary(package)$missing_file_count, 0L)
  expect_equal(nrow(glc_files(package)), 0L)
  expect_equal(nrow(glc_variables(package)), 0L)
  expect_error(glc_read(package, "all"), class = "glcdp_no_recordings")
  plan <- glc_collection_plan(
    package,
    dataset_id = "DS2",
    variable_scope = "all"
  )
  expect_equal(nrow(plan$groups), 0L)
  expect_identical(plan$metadata$datasets$dataset_id, c("DS2", "DS3"))
  expect_error(
    glc_download(package, tempfile(), include = "data"),
    "no data files"
  )
  dest <- tempfile()
  downloaded <- glc_download(package, dest, include = "all")
  expect_false("data/files/light.csv" %in% downloaded$path)
  expect_identical(glc_datasets(glc_open(dest)), glc_datasets(package))

  fixture_write_datasets(root, list(recorded, omitted, empty))
  mixed <- glc_open(root)
  expect_silent(data <- glc_read(mixed, "all", progress = FALSE))
  expect_identical(data$dataset_id, "DS1")
  expect_equal(glc_summary(mixed)$metadata_only_dataset_count, 2L)
  expect_equal(glc_summary(mixed)$missing_file_count, 0L)
  expect_error(glc_read(mixed, "DS2"), class = "glcdp_no_recordings")
})

test_that("inline table schemas and JSON directories keep metadata downloads scoped", {
  root <- make_v3_contract_fixture("3.2.0")
  descriptor_path <- file.path(root, "datapackage.json")
  descriptor <- jsonlite::read_json(descriptor_path)
  resource_names <- vapply(
    descriptor$resources,
    function(r) r$name,
    character(1)
  )
  participants <- match("participants", resource_names)
  descriptor$resources[[participants]]$schema <- list(
    fields = list(
      list(
        name = "participant_internal_id",
        type = "string",
        description = "data/files/light.csv"
      ),
      list(name = "participant_age", type = "integer")
    )
  )
  datasets <- fixture_read_datasets(root)
  declared <- match("datasets", resource_names)
  descriptor$resources[[declared]]$path <- "data/records/"
  next_dataset <- datasets[[1]]
  next_dataset$dataset_internal_id <- "DS2"
  next_dataset$dataset_file <- NULL
  write_fixture_json(
    datasets[[1]],
    file.path(root, "data", "records", "ds1.json")
  )
  write_fixture_json(
    next_dataset,
    file.path(root, "data", "records", "ds2.json")
  )
  write_fixture_json(
    list(),
    file.path(root, "data", "records", "nested", "ignore.json")
  )
  writeLines("Ignore this file", file.path(root, "data", "records", "README"))
  descriptor$resources[[match(
    "devices",
    resource_names
  )]]$path <- "data/device-records"
  for (id in c("D1", "D2")) {
    write_fixture_json(
      list(
        device_internal_id = id,
        device_calibration_date = if (id == "D1") "uncalibrated" else
          "2025-02-14"
      ),
      file.path(root, "data", "device-records", paste0(id, ".json"))
    )
  }
  write_fixture_json(descriptor, descriptor_path)
  schema_fixture_manifest(root)
  package <- glc_open(root)

  resources <- glc_resources(package)
  expect_identical(
    resources$directory[match(c("datasets", "devices"), resources$resource)],
    c(TRUE, TRUE)
  )
  expect_identical(
    resources$schema_path[resources$resource == "participants"],
    NA_character_
  )
  expect_identical(glc_datasets(package)$dataset_id, c("DS1", "DS2"))
  expect_identical(glc_summary(package)$device_count, 2L)
  plan <- glc_collection_plan(package, variable_scope = "all")
  expect_identical(plan$metadata$devices$device_id, c("D1", "D2"))
  selected <- tibble::tibble(file_group_id = "DS1:1")
  calibration <- extract_metadata(selected, package, "device_calibration_date")
  expect_identical(calibration$device_calibration_date, "uncalibrated")
  timezone <- extract_metadata(
    selected,
    package,
    "dataset_timezone",
    resource = "datasets"
  )
  expect_identical(timezone$dataset_timezone, "Europe/Berlin")
  selection <- glcdp:::glc_explorer_load_selection(package)
  expect_identical(selection$devices$device_id, c("D1", "D2"))
  contents <- glcdp:::glc_explorer_load_contents(package)$metadata
  expect_setequal(
    contents$record_id[contents$resource == "devices"],
    c("D1", "D2")
  )
  dest <- tempfile()
  paths <- glc_download(package, dest)$path
  expect_true(all(
    c("data/records/ds1.json", "data/records/ds2.json") %in% paths
  ))
  expect_false(any(
    c(
      "data/files/light.csv",
      "data/records/README",
      "data/records/nested/ignore.json"
    ) %in%
      paths
  ))
  expect_identical(glc_datasets(glc_open(dest)), glc_datasets(package))
})

test_that("recordings resolve against declared directories and keep their relative path", {
  root <- make_glc_fixture("3.2.0")
  datasets <- fixture_read_datasets(root)
  group <- datasets[[1]]$dataset_file[[1]]
  group$dataset_file_names <- list("files/light.csv")
  datasets[[1]]$dataset_file[[1]] <- group
  fixture_write_datasets(root, datasets)
  package <- glc_open(root)
  expect_identical(glc_files(package)$path, "data/files/light.csv")
  expect_identical(glc_read(package, "DS1")$data[[1]]$lux, c(12.5, 15))

  datasets[[1]]$dataset_file[[1]]$dataset_file_names <- list(
    "missing/light.csv"
  )
  fixture_write_datasets(root, datasets)
  missing <- glc_open(root)
  expect_identical(glc_files(missing)$available, FALSE)
  expect_identical(glc_summary(missing)$missing_file_count, 1L)
  expect_identical(glc_summary(missing)$metadata_only_dataset_count, 0L)
  dest <- tempfile()
  expect_error(
    glc_download(missing, dest, include = "all"),
    class = "glcdp_missing_path"
  )
  expect_false(dir.exists(dest))
})
