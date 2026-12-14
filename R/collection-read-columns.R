#' Find the source columns needed for a selection in a full plan
#'
#' Use the declarations in a saved [glc_collection_plan()] to distinguish
#' requested outputs from the extra columns needed to construct timestamps.
#' This works offline and leaves the plan and its compatibility sets intact.
#'
#' @param plan A collection plan built with `variable_scope = "all"`.
#' @param variables Unique, non-empty source names. Every chosen file group
#'   must declare all of them. Use source names before standardization.
#' @param file_group Optional unique, stable `file_group_id` values from
#'   included groups. The default uses every included group in the plan.
#' @return A tibble with the same columns as `plan$read_columns`. Each group
#'   keeps its original `unit_id`. Requested columns appear in declaration
#'   order with `selected_for_output = TRUE`. Additional inputs follow with
#'   `automatic = TRUE` and `origin = "datetime_required"`. Each source name
#'   appears once per group. An empty plan gives a zero-row tibble.
#' @details
#' A main timestamp may require one or two source columns. Fixed collection
#' values require none. A selected paired time also needs its own date
#' column. A date shared by several times is listed once. If you request
#' that date explicitly, it remains a selected output.
#'
#' This function checks the saved refinement input and works entirely in
#' memory. It reports dependencies for the chosen outputs without recomputing
#' compatibility or validating measurement values. Use [glc_collection_refine()]
#' to recompute units for a subset of groups. Use [glc_collection_plan()] again
#' if compatibility should be based on a different set of variables.
#' @seealso [glc_read()], [glc_collect()]
#' @export
#' @examplesIf interactive()
#' pkg <- glc_open("tscnlab/melidos-iztech-glc-dataset", quiet = TRUE)
#' plan <- glc_collection_plan(
#'   pkg, variable_scope = "all", file_group = "MELIDOS_IZTECH_S001:14"
#' )
#' columns <- glc_collection_read_columns(plan, variables = "wake")
#' columns[, c("name", "selected_for_output", "automatic")]
glc_collection_read_columns <- function(plan, variables, file_group = NULL) {
  input <- glc_collection_refine_validate_plan(plan)
  if (!identical(input$request$variable_scope, "all")) {
    glc_abort(
      'Create {.arg plan} with {.code variable_scope = "all"} to select outputs.',
      class = "glcdp_collection_plan_scope"
    )
  }
  variables <- glc_plan_character_argument(
    variables, "variables", required = TRUE
  )
  groups <- input$groups
  ids <- input$membership$file_group_id[input$membership$status == "included"]
  if (!is.null(file_group)) {
    file_group <- glc_plan_character_argument(
      file_group, "file_group", required = TRUE
    )
    unavailable <- setdiff(file_group, ids)
    if (length(unavailable)) {
      glc_abort(
        "{.arg plan} does not include {.val {unavailable}}.",
        class = "glcdp_unknown_file_group"
      )
    }
    keep <- ids %in% file_group
    groups <- groups[keep]
    ids <- ids[keep]
  }
  if (!length(groups)) {
    return(glc_plan_empty_read_columns())
  }

  # Unit IDs live outside the fingerprinted refinement input.
  units <- plan$units
  unit_ids <- plan$groups$unit_id[match(ids, plan$groups$file_group_id)]
  unit_rows <- match(unit_ids, units$unit_id)
  if (
    length(unit_ids) != length(ids) || anyNA(unit_ids) || anyNA(unit_rows) ||
      !all(vapply(seq_along(ids), function(i) {
        ids[[i]] %in% units$file_group_ids[[unit_rows[[i]]]]
      }, logical(1)))
  ) {
    glc_collection_refine_abort(
      "{.arg plan} has inconsistent file-group and unit identifiers.",
      "glcdp_collection_refine_tampered"
    )
  }

  # Use each group's own declarations, even when several groups share a unit.
  records <- lapply(seq_along(groups), function(i) {
    group <- groups[[i]]
    contract <- group$declared_compatibility
    declared <- vapply(contract$variables, function(v) v$name, character(1))
    missing_names <- setdiff(variables, declared)
    if (length(missing_names)) {
      glc_abort(
        paste0(
          "File group {.val {group$file_group_id}} does not declare ",
          "{.val {missing_names}}. Choose groups with {.arg file_group}."
        ),
        class = "glcdp_unknown_variable"
      )
    }
    list(
      status = "included",
      unit_id = unit_ids[[i]],
      dataset_id = group$dataset_id,
      file_group_id = group$file_group_id,
      datetime = contract$datetime,
      variables = contract$variables,
      selected_variables = contract$variables[declared %in% variables]
    )
  })
  glc_plan_read_columns_table(records, "selected")
}
