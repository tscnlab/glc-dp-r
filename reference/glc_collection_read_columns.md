# Find the source columns needed for a selection in a full plan

Use the declarations in a saved
[`glc_collection_plan()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collection_plan.md)
to distinguish requested outputs from the extra columns needed to
construct timestamps. This works offline and leaves the plan and its
compatibility sets intact.

## Usage

``` r
glc_collection_read_columns(plan, variables, file_group = NULL)
```

## Arguments

- plan:

  A collection plan built with `variable_scope = "all"`.

- variables:

  Unique, non-empty source names. Every chosen file group must declare
  all of them. Use source names before standardization.

- file_group:

  Optional unique, stable `file_group_id` values from included groups.
  The default uses every included group in the plan.

## Value

A tibble with the same columns as `plan$read_columns`. Each group keeps
its original `unit_id`. Requested columns appear in declaration order
with `selected_for_output = TRUE`. Additional inputs follow with
`automatic = TRUE` and `origin = "datetime_required"`. Each source name
appears once per group. An empty plan gives a zero-row tibble.

## Details

A main timestamp may require one or two source columns. Fixed collection
values require none. A selected paired time also needs its own date
column. A date shared by several times is listed once. If you request
that date explicitly, it remains a selected output.

This function checks the saved refinement input and works entirely in
memory. It reports dependencies for the chosen outputs without
recomputing compatibility or validating measurement values. Use
[`glc_collection_refine()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collection_refine.md)
to recompute units for a subset of groups. Use
[`glc_collection_plan()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collection_plan.md)
again if compatibility should be based on a different set of variables.

## See also

[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md),
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md)

## Examples

``` r
if (FALSE) { # interactive()
pkg <- glc_open("tscnlab/melidos-iztech-glc-dataset", quiet = TRUE)
plan <- glc_collection_plan(
  pkg, variable_scope = "all", file_group = "MELIDOS_IZTECH_S001:14"
)
columns <- glc_collection_read_columns(plan, variables = "wake")
columns[, c("name", "selected_for_output", "automatic")]
}
```
