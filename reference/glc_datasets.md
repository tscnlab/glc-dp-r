# Inventory datasets

Inventory datasets

## Usage

``` r
glc_datasets(x, dataset_id = NULL)
```

## Arguments

- x:

  A package opened with
  [`glc_open()`](https://tscnlab.github.io/glc-dp-r/reference/glc_open.md).

- dataset_id:

  Optional dataset id or ids.

## Value

A tibble with one row per dataset, including those with no recordings.
`recording_duration`, `recording_duration_unit` and
`recording_contiguity` give the submitted values when supplied. Schema 4
has no dataset time zone, so `timezone` is missing. See
[`glc_files()`](https://tscnlab.github.io/glc-dp-r/reference/glc_files.md)
for the primary time zone and
[`glc_variables()`](https://tscnlab.github.io/glc-dp-r/reference/glc_variables.md)
for each column.

## Examples

``` r
if (FALSE) { # interactive()
iztech <- glc_open("tscnlab/melidos-iztech-glc-dataset")
glc_datasets(iztech)
}
```
