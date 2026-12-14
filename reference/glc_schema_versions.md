# Report supported GLC schema versions

Report supported GLC schema versions

## Usage

``` r
glc_schema_versions()
```

## Value

A tibble describing support status for each schema version.

## Examples

``` r
glc_schema_versions()
#> # A tibble: 8 × 3
#>   version status notes                                                          
#>   <chr>   <chr>  <chr>                                                          
#> 1 1.0.0   legacy Barebones support for recognizable packages without a root ver…
#> 2 2.0.0   legacy Barebones compatibility for the unimplemented legacy schema.   
#> 3 3.0.0   stable Compatible stable predecessor using the typed import contract. 
#> 4 3.0.1   stable Compatible stable predecessor using the typed import contract. 
#> 5 3.0.2   stable Compatible stable predecessor using the typed import contract. 
#> 6 3.1.0   stable Supports metadata-only datasets, recording duration and study …
#> 7 3.2.0   stable Device calibration can be a date or 'uncalibrated'. Participan…
#> 8 4.0.0   stable Current default schema. Dates, times and datetimes have variab…
```
