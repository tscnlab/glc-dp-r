# Load metadata resources

Loads core metadata by default. Additional descriptor resources can be
requested explicitly by name. A participant age can be an exact age or,
from 3.2.0, a published range such as `"26-30"` or `"65-inf"`. Columns
containing age ranges retain them as text. Study records can include
submitted `summary_statistics` from GLC 3.1.0. Device records preserve a
calibration date or, from 3.2.0, the literal `"uncalibrated"`.

## Usage

``` r
glc_metadata(x, resources = NULL)
```

## Arguments

- x:

  A package opened with
  [`glc_open()`](https://tscnlab.github.io/glc-dp-r/reference/glc_open.md).

- resources:

  Optional resource names. The default selects declared core metadata
  resources.

## Value

A named list with one element per requested resource. Tabular resources
are returned as tibbles; directory resources contain named sub-lists.

## Examples

``` r
if (FALSE) { # interactive()
iztech <- glc_open("tscnlab/melidos-iztech-glc-dataset")
glc_metadata(iztech, resources = "study")
}
```
