make_temporal_fixture <- function(transform = identity) {
  root <- make_glc_fixture("3.2.0")
  path <- file.path(root, "datapackage.json")
  descriptor <- jsonlite::read_json(path)
  descriptor$profile <- "schemas/4.0.0/glc-dp-profile.json"
  descriptor$schema_version <- "4.0.0"
  write_fixture_json(descriptor, path)
  dataset <- fixture_read_datasets(root)[[1]]
  dataset$dataset_timezone <- NULL
  dataset$schema_version <- "4.0.0"
  group <- dataset$dataset_file[[1]]
  group$dataset_file_timezone <- NULL
  group$dataset_file_datetime$dataset_file_datetime_dateformat <- NULL
  variable <- function(name, type, ...) {
    fields <- list(name = name, type = type, ...)
    names(fields) <- paste0("dataset_file_variables_", names(fields))
    fields
  }
  group$dataset_file_variables <- list(
    variable(
      "timestamp",
      "datetime",
      format = "YYYY-MM-DDTHH:mm:ss%z",
      timezone = "UTC"
    ),
    group$dataset_file_variables[[2]],
    variable(
      "wake",
      "time",
      format = "HH:mm%z",
      time_standalone = FALSE,
      date_column = "day",
      timezone = "America/New_York"
    ),
    variable("day", "date", format = "YYYY-MM-DD"),
    variable(
      "bed",
      "time",
      format = "HH:mm",
      time_standalone = FALSE,
      date_column = "day",
      timezone = "Europe/Berlin"
    ),
    variable("usual", "time", format = "HH:mm", time_standalone = TRUE),
    variable("custom", "string")
  )
  dataset$dataset_file <- list(transform(group))
  fixture_write_datasets(root, list(dataset))
  writeLines(
    c(
      "timestamp,lux,wake,day,bed,usual,custom",
      "2026-07-14T03:00:00Z,10,07:00-04:00,2026-07-13,22:30,23:10,2026-07-13 22:30",
      "2026-12-01T22:00:00+0000,11,07:00-0500,2026-12-01,01:00,00:00,01:00",
      "2026-12-01T23:00:00+00:00,12,08:00-0500,,23:30,,",
      ",13,,2026-12-02,,12:00,"
    ),
    file.path(root, "data", "files", "light.csv")
  )
  schema_fixture_manifest(root)
  root
}

test_that("schema 4 uses each variable's own date, zone, format and type", {
  p <- glc_open(make_temporal_fixture())
  vars <- glc_variables(p)
  expect_identical(vars$date_column[vars$name == "wake"], "day")
  expect_equal(vars$time_standalone[vars$type == "time"], c(FALSE, FALSE, TRUE))
  expect_identical(glc_datasets(p)$timezone, NA_character_)
  expect_identical(glc_files(p)$timezone, "UTC")
  expect_setequal(
    glc_summary(p)$timezones[[1]],
    c("UTC", "Europe/Berlin", "America/New_York")
  )
  x <- glc_read(p, "all")
  df <- glc_collect(x, standardize = "none")
  expect_identical(df$.glc_datetime, df$timestamp)
  expect_s3_class(df$day, "Date")
  expect_s3_class(df$usual, "hms")
  expect_equal(as.numeric(df$usual), c(83400, 0, NA, 43200))
  expect_identical(attr(df$bed, "tzone"), "Europe/Berlin")
  expect_identical(attr(df$wake, "tzone"), "America/New_York")
  expect_identical(
    format(df$wake, tz = "UTC", format = "%F %R"),
    c("2026-07-13 11:00", "2026-12-01 12:00", NA, NA)
  )
  expect_identical(
    format(df$bed, tz = "UTC", format = "%F %R"),
    c("2026-07-13 20:30", "2026-12-01 00:00", NA, NA)
  )
  expect_identical(df$custom[1], "2026-07-13 22:30")
  expect_true(is.na(df$timestamp[4]))
  selected <- glc_collect(glc_read(p, "all", variables = "wake"))
  expect_identical(selected$wake, df$wake)
  expect_false("day" %in% names(selected))
  expect_identical(selected$Datetime, df$timestamp)
  plan <- glc_collection_plan(
    p,
    variable_scope = "selected",
    variables = "wake"
  )
  expect_setequal(plan$read_columns$name, c("wake", "timestamp", "day"))
  expect_identical(
    plan$output_columns$expected_type[plan$output_columns$name == "wake"],
    "datetime"
  )
  expect_identical(
    glc_collection_refine(
      plan,
      "DS1:1",
      plan$groups$compatibility_id
    )$groups$file_group_id,
    "DS1:1"
  )
  expect_equal(nrow(glc_collect(glc_read(p, "all", n_max = 0))), 0)
})

test_that("a saved full plan reports automatic inputs without package access", {
  p <- glc_open(make_temporal_fixture())
  plan <- glc_collection_plan(p, variable_scope = "all")
  saved <- serialize(plan, NULL)
  plan <- unserialize(saved)
  expected <- glc_collection_plan(
    p, variable_scope = "selected", variables = "wake"
  )$read_columns
  expected$unit_id[] <- plan$groups$unit_id
  forbidden <- function(...) stop("Unexpected package access or replanning")
  testthat::local_mocked_bindings(
    glc_open = forbidden, glc_variables = forbidden, glc_read = forbidden,
    glc_collection_plan = forbidden, glc_collection_refine = forbidden,
    glc_model = forbidden, glc_fetch_remote_raw = forbidden,
    .package = "glcdp"
  )

  expect_true("glc_collection_read_columns" %in% getNamespaceExports("glcdp"))
  wake <- glc_collection_read_columns(plan, "wake")
  expect_identical(wake, expected)
  expect_identical(wake$name, c("wake", "timestamp", "day"))
  expect_identical(wake$automatic, c(FALSE, TRUE, TRUE))
  both <- glc_collection_read_columns(plan, c("bed", "wake"))
  expect_identical(both$name, c("wake", "bed", "timestamp", "day"))
  expect_identical(both$position, 1:4)
  explicit <- glc_collection_read_columns(plan, c("day", "wake", "timestamp"))
  expect_false(any(explicit$automatic))
  expect_true(all(explicit$selected_for_output))
  standalone <- glc_collection_read_columns(plan, c("custom", "usual"))
  expect_identical(standalone$name, c("usual", "custom", "timestamp"))
  expect_identical(serialize(plan, NULL), saved)
})

test_that("each group keeps its own date dependencies and parent unit", {
  root <- make_temporal_fixture()
  ds <- fixture_read_datasets(root)
  second <- ds[[1]]$dataset_file[[1]]
  second$dataset_file_variables[[4]]$dataset_file_variables_name <- "day2"
  for (i in c(3, 5)) {
    second$dataset_file_variables[[i]]$dataset_file_variables_date_column <- "day2"
  }
  ds[[1]]$dataset_file[[2]] <- second
  fixture_write_datasets(root, ds)
  p <- glc_open(root)
  plan <- glc_collection_plan(p, variable_scope = "all")
  inputs <- glc_collection_read_columns(plan, "wake", c("DS1:2", "DS1:1"))
  expect_identical(inputs, glc_collection_read_columns(plan, "wake"))
  expect_identical(
    inputs$name, c("wake", "timestamp", "day", "wake", "timestamp", "day2")
  )
  expect_identical(inputs$unit_id, rep(plan$groups$unit_id, each = 3))
  expect_identical(
    glc_collection_read_columns(plan, "wake", "DS1:2"),
    inputs[inputs$file_group_id == "DS1:2", ]
  )
  expect_error(glc_collection_read_columns(plan, "day"), "DS1:2")
  restricted <- glc_collection_plan(
    p, variable_scope = "all", file_group = "DS1:1"
  )
  expect_error(
    glc_collection_read_columns(restricted, "wake", "DS1:2"),
    class = "glcdp_unknown_file_group"
  )
})

test_that("main dates, pairs and collection values retain their precision", {
  for (kind in c("date", "pair", "fixed-date", "fixed-datetime")) {
    root <- make_temporal_fixture(function(g) {
      main <- list(
        dataset_file_datetime_source = "column",
        dataset_file_datetime_date = "day"
      )
      if (kind == "pair") main$dataset_file_datetime_time <- "wake"
      if (startsWith(kind, "fixed")) {
        main <- list(
          dataset_file_datetime_source = "collection",
          dataset_file_datetime_date = "2026-01-03",
          dataset_file_datetime_dateformat = "YYYY-MM-DD",
          dataset_file_datetime_type = "date"
        )
        if (kind == "fixed-datetime") {
          main$dataset_file_datetime_date <- "2026-01-03 14:30"
          main$dataset_file_datetime_dateformat <- "YYYY-MM-DD hh:mm"
          main$dataset_file_datetime_type <- "datetime"
          main$dataset_file_datetime_timezone <- "Asia/Tokyo"
        }
      }
      g$dataset_file_datetime <- main
      g
    })
    p <- glc_open(root)
    plan <- glc_collection_plan(p, variable_scope = "all")
    expect_identical(plan$groups$status, "included")
    expected <- switch(kind, date = "day", pair = c("day", "wake"), character())
    expect_identical(
      glc_collection_read_columns(plan, "lux")$name, c("lux", expected)
    )
    expect_identical(
      glc_collection_read_columns(plan, "wake")$name, c("wake", "day")
    )
    groups <- glcdp:::glc_explorer_group_inventory(p)
    expect_true(
      glcdp:::glc_explorer_selection_compatibility(
        groups,
        variable_names = character(),
        package = p
      )$ok
    )
    x <- glc_read(p, "all")
    df <- glc_collect(x, standardize = "none")
    value <- glc_collect(x)$Datetime
    if (kind %in% c("date", "fixed-date")) {
      expect_identical(x$timezone, NA_character_)
      expect_s3_class(value, "Date")
      expected <- if (kind == "date") df$day else rep(as.Date("2026-01-03"), 4)
      expect_identical(df$.glc_datetime, expected)
      expect_identical(
        plan$output_columns$expected_type[
          plan$output_columns$name == "Datetime"
        ],
        "date"
      )
    } else if (kind == "pair") {
      expect_identical(df$.glc_datetime, df$wake)
      expect_identical(x$timezone, "America/New_York")
    } else {
      expect_identical(attr(value, "tzone"), "Asia/Tokyo")
      expect_equal(
        unique(format(value, tz = "UTC", format = "%F %R")),
        "2026-01-03 05:30"
      )
    }
  }
})

test_that("invalid declarations and zone disagreements fail explicitly", {
  wrong <- make_temporal_fixture(function(g) {
    g$dataset_file_variables[[
      3
    ]]$dataset_file_variables_date_column <- "timestamp"
    g
  })
  expect_error(
    glc_variables(glc_open(wrong)),
    class = "glcdp_datetime_metadata"
  )
  bad <- function(...) glcdp:::glc_temporal_spec(list(...), "time", "wake")
  expect_error(bad(format = "HH:mm"), "boolean")
  expect_error(
    bad(format = "HH:mm", time_standalone = TRUE, date_column = "date"),
    "paired time"
  )
  expect_error(bad(format = "HH", time_standalone = TRUE), "format")
  expect_error(bad(format = "HH:mm%Z", time_standalone = TRUE), "%z")
  expect_error(
    bad(format = "HH:mm", time_standalone = FALSE, date_column = "date"),
    class = "glcdp_timezone_error"
  )
  root <- make_temporal_fixture()
  path <- file.path(root, "data", "files", "light.csv")
  writeLines(sub("-04:00", "-05:00", readLines(path)), path)
  p <- glc_open(root)
  expect_error(glc_read(p, "all"), class = "glcdp_datetime_parse")
  expect_warning(
    x <- glc_read(p, "all", problems = "warn"),
    class = "glcdp_datetime_parse"
  )
  expect_true(is.na(x$data[[1]]$wake[1]))
  expect_false(is.na(x$data[[1]]$wake[2]))
})

test_that("calendar and offset checks distinguish both sides of daylight saving", {
  parse <- function(
    x,
    fmt,
    type = "datetime",
    zone = "Europe/Berlin",
    standalone = FALSE
  ) {
    v <- list(
      name = "timestamp",
      type = type,
      temporal = list(
        format = fmt,
        timezone = zone,
        time_standalone = standalone
      )
    )
    glcdp:::glc_parse_temporal(x, v, "error")
  }
  fmt <- "YYYY-MM-DD HH:mm:ss"
  repeated <- parse(
    c("2026-10-25 02:15:00+02:00", "2026-10-25 02:15:00+0100"),
    paste0(fmt, "%z")
  )
  expect_equal(as.numeric(diff(repeated), units = "secs"), 3600)
  expect_identical(parse("2026-10-25 02:15:00", fmt), repeated[1])
  expect_error(
    parse("2026-03-29 02:15:00", fmt),
    class = "glcdp_datetime_parse"
  )
  expect_error(
    parse("2026-04-04 24:00:00", fmt),
    class = "glcdp_datetime_parse"
  )
  expect_error(
    parse("2026-04-04 00:00:00x", fmt),
    class = "glcdp_datetime_parse"
  )
  expect_error(
    parse("2025-366", "%Y-%j", "date"),
    class = "glcdp_datetime_parse"
  )
  expect_identical(parse("2024-366", "%Y-%j", "date"), as.Date("2024-12-31"))
  expect_equal(
    as.numeric(parse("2026-10-25 02:15:00.123456+0200", paste0(fmt, ".%f%z"))) -
      as.numeric(repeated[1]),
    0.123456,
    tolerance = 1e-6
  )
  expect_identical(
    parse("14:05+07:00", "HH:mm%z", "time", standalone = TRUE),
    "14:05+07:00"
  )
})

test_that("collection and planning check secondary temporal declarations", {
  root <- make_temporal_fixture()
  ds <- fixture_read_datasets(root)
  other <- ds[[1]]
  other$dataset_internal_id <- "DS2"
  other$dataset_file[[1]]$dataset_file_variables[[
    5
  ]]$dataset_file_variables_timezone <- "Europe/London"
  fixture_write_datasets(root, c(ds, list(other)))
  p <- glc_open(root)
  plan <- glc_collection_plan(p, variable_scope = "all")
  expect_equal(length(unique(plan$groups$compatibility_id)), 2)
  expect_error(
    glc_collect(glc_read(p, "all")),
    class = "glcdp_incompatible_collection"
  )
  groups <- glcdp:::glc_explorer_group_inventory(p)
  expect_false(
    glcdp:::glc_explorer_selection_compatibility(
      groups,
      variable_names = character(),
      package = p
    )$ok
  )
  x <- glc_read(p, "all", variables = "wake")
  expect_equal(nrow(glc_collect(x)), 8)
  attr(x$data[[1]]$wake, "tzone") <- "UTC"
  expect_error(glc_collect(x), class = "glcdp_factor_contract_tampered")
})

test_that("schema 4 preserves reported ages, calibration and metadata-only records", {
  root <- make_temporal_fixture()
  descriptor_path <- file.path(root, "datapackage.json")
  descriptor <- jsonlite::read_json(descriptor_path)
  descriptor$resources[[2]] <- list(
    name = "participants",
    format = "csv",
    path = "data/participants.csv"
  )
  write_fixture_json(descriptor, descriptor_path)
  writeLines(
    c(
      "participant_internal_id,participant_age",
      "P1,56- 60",
      "P2,65-inf",
      "P3,35"
    ),
    file.path(root, "data", "participants.csv")
  )
  write_fixture_json(
    list(
      list(device_internal_id = "D1", device_calibration_date = "uncalibrated"),
      list(device_internal_id = "D2", device_calibration_date = "2026-03-03")
    ),
    file.path(root, "data", "devices.json")
  )
  ds <- fixture_read_datasets(root)
  empty <- ds[[1]]
  empty$dataset_internal_id <- "DS2"
  empty$dataset_file <- NULL
  fixture_write_datasets(root, c(ds, list(empty)))
  p <- glc_open(root)
  expect_equal(glc_summary(p)$metadata_only_dataset_count, 1)
  expect_error(glc_read(p, "DS2"), class = "glcdp_no_recordings")
  data <- glc_collect(glc_read(p, "all"))
  linked <- extract_metadata(
    data,
    p,
    fields = c("participant_age", "device_calibration_date")
  )
  expect_identical(linked$participant_age, "56- 60")
  expect_identical(linked$device_calibration_date, "uncalibrated")
  plan <- glc_collection_plan(p, variable_scope = "all")
  expect_identical(
    plan$metadata$devices$calibration_date,
    c("uncalibrated", "2026-03-03")
  )
  expect_identical(plan$metadata$participants$age, c(NA_real_, NA_real_, 35))
  ext <- plan$metadata$extensions
  expect_identical(
    vapply(
      ext$metadata[ext$resource == "participants"],
      function(m) m$participant_age,
      character(1)
    ),
    c("56- 60", "65-inf")
  )
  participants <- glcdp:::glc_explorer_load_selection(p)$participants
  spec <- glcdp:::glc_explorer_age_filter_spec(participants$age)
  expect_setequal(spec$choices, c("56- 60", "65-inf", "35"))
  expect_identical(
    glcdp:::glc_explorer_filter_participant_ids(
      participants,
      tibble::tibble(),
      list(reported_age = "65-inf")
    ),
    "P2"
  )
  fixture_write_datasets(root, list(empty))
  only <- glc_open(root)
  expect_identical(nrow(glc_variables(only)), 0L)
  empty_plan <- glc_collection_plan(only, variable_scope = "all")
  expect_equal(nrow(empty_plan$groups), 0)
  expect_identical(
    glc_collection_read_columns(empty_plan, "wake"), empty_plan$read_columns
  )
  expect_error(glc_read(only, "all"), class = "glcdp_no_recordings")
})
