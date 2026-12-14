test_that("a schema 3 plan can supply implicit timestamp columns", {
  root <- make_glc_fixture("3.2.0")
  schema_fixture_manifest(root)
  p <- glc_open(root)
  plan <- glc_collection_plan(p, variable_scope = "all", standardize = "none")
  inputs <- glc_collection_read_columns(plan, "lux")
  expect_identical(inputs$name, c("lux", "timestamp"))
  expect_identical(inputs$origin, c("selected_name", "datetime_required"))
  expect_identical(inputs$declared_type, c("numeric", "string"))
  expect_identical(inputs$selected_for_output, c(TRUE, FALSE))
})

test_that("projecting source columns checks the parent plan and selectors", {
  root <- make_glc_fixture("3.2.0")
  schema_fixture_manifest(root)
  p <- glc_open(root)
  full <- glc_collection_plan(p, variable_scope = "all")
  selected <- glc_collection_plan(
    p, variable_scope = "selected", variables = "lux"
  )
  expect_error(
    glc_collection_read_columns(selected, "lux"),
    class = "glcdp_collection_plan_scope"
  )
  expect_error(
    glc_collection_read_columns(p, "lux"),
    class = "glcdp_collection_refine_plan"
  )
  for (invalid in list(character(), NA_character_, "", 1L, c("lux", "lux"))) {
    expect_error(glc_collection_read_columns(full, invalid), "variables")
    expect_error(glc_collection_read_columns(full, "lux", invalid), "file_group")
  }
  expect_error(
    glc_collection_read_columns(full, "unknown"),
    class = "glcdp_unknown_variable"
  )
  expect_error(
    glc_collection_read_columns(full, "lux", "DS1:99"),
    class = "glcdp_unknown_file_group"
  )
  changed <- full
  changed$refinement_input$groups[[1]]$declared_compatibility$variables <- list()
  expect_error(
    glc_collection_read_columns(changed, "lux"),
    class = "glcdp_collection_refine_tampered"
  )
  changed <- full
  changed$groups$unit_id[1] <- "changed"
  expect_error(
    glc_collection_read_columns(changed, "lux"),
    class = "glcdp_collection_refine_tampered"
  )
})
