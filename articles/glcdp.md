# Get started with glcdp

How do you get from a Global Light Commons (GLC) registry entry to a
table of light readings for one participant? We will find the chest
sensor in the MELIDOS IZTECH study, import a short sample and check
which rows contain a measurement. Along the way we will see how the
package identifies a recording, its units and its time zone.

The examples use `glcdp` 1.3.0 and the schema 4.0.0 IZTECH revision. The
website runs the remote examples. Offline package builds show the code
so you can run it in order with an internet connection.

## Which packages can I open?

These examples require `glcdp` 1.3.0 or later. If
`install.packages("glcdp")` gives you an older version, install `pak`
with `install.packages("pak")` and run `pak::pak("tscnlab/glc-dp-r")` in
a fresh R session. Check that the list of supported schemas includes
4.0.0.

``` r

library(glcdp)
glc_schema_versions()[, c("version", "status")]
#> # A tibble: 8 × 2
#>   version status
#>   <chr>   <chr> 
#> 1 1.0.0   legacy
#> 2 2.0.0   legacy
#> 3 3.0.0   stable
#> 4 3.0.1   stable
#> 5 3.0.2   stable
#> 6 3.1.0   stable
#> 7 3.2.0   stable
#> 8 4.0.0   stable
```

Schema 4 lets authors declare the format and time zone of individual
timestamps. Older packages still use their original import rules.

Each registry row represents one repository. Look for IZTECH and check
whether it has a passing revision.

``` r

packages <- glc_packages()
matches <- glc_search_packages("iztech", packages, has_pass = TRUE)
as.data.frame(matches)[, c("repository", "latest_pass_schema_version")]
#>                           repository latest_pass_schema_version
#> 1 tscnlab/melidos-iztech-glc-dataset                      4.0.0
```

## Which recording do I need?

Open the matching repository. By default
[`glc_open()`](https://tscnlab.github.io/glc-dp-r/reference/glc_open.md)
chooses the latest passing revision. The printed commit identifies the
exact files used in this session. Record it if you want to repeat the
import later.

``` r

iztech <- glc_open(matches$repository[[1]])
iztech
#> <GLC data package>
#> Source: tscnlab/melidos-iztech-glc-dataset@1ded4b274407
#> Schema: 4.0.0
#> Registry revision: verified
```

A dataset can include diaries, questionnaires and several sensors. Check
the package totals before choosing a dataset.

``` r

glc_summary(iztech)
#> <GLC package summary>
#> Schema: 4.0.0
#> Studies: 1 | Datasets: 17 | Participants: 17
#> File groups: 323 | Files: 323 | Variables: 5554
```

The IZTECH study groups recordings by participant. The dataset ID
identifies the package record and the participant ID links it to
personal metadata. Inspect the first few links.

``` r

datasets <- glc_datasets(iztech)
head(datasets[, c("dataset_id", "participant_id", "file_count")], 3)
#> # A tibble: 3 × 3
#>   dataset_id          participant_id file_count
#>   <chr>               <chr>               <int>
#> 1 MELIDOS_IZTECH_S001 IZTECH_S001            19
#> 2 MELIDOS_IZTECH_S002 IZTECH_S002            19
#> 3 MELIDOS_IZTECH_S003 IZTECH_S003            19
```

For the first participant, restrict the file list to light measurements.
Each row now describes one file. The location tells us which sensor to
use.

``` r

iztech_dataset <- "MELIDOS_IZTECH_S001"
sensors <- glc_files(iztech, dataset_id = iztech_dataset, modality = "light")
sensors[, c("file_group_id", "device_location", "timezone")]
#> # A tibble: 3 × 3
#>   file_group_id          device_location timezone       
#>   <chr>                  <chr>           <chr>          
#> 1 MELIDOS_IZTECH_S001:17 chest           Europe/Istanbul
#> 2 MELIDOS_IZTECH_S001:18 eye level       Europe/Istanbul
#> 3 MELIDOS_IZTECH_S001:19 wrist           Europe/Istanbul
```

S001 has separate chest, eye-level and wrist recordings. Choosing one
location keeps them distinct. The file’s time zone applies to its main
timestamp. Inspect the chest sensor’s variables to find the source name
and unit for photopic illuminance.

``` r

chest <- sensors$file_group_id[sensors$device_location == "chest"]
variables <- glc_variables(iztech, file_group = chest)
variables[variables$name %in% c("Datetime", "LIGHT"),
          c("name", "type", "unit", "timezone")]
#> # A tibble: 2 × 4
#>   name     type     unit  timezone       
#>   <chr>    <chr>    <chr> <chr>          
#> 1 Datetime datetime NA    Europe/Istanbul
#> 2 LIGHT    numeric  lx    NA
```

`LIGHT` holds illuminance in lux. `Datetime` supplies the time of each
reading in `Europe/Istanbul`. These declarations tell
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
how to interpret the source columns.

## Which columns does the import need?

Suppose we want only `LIGHT` from the chest sensor. Build a plan with
all the sensor’s variables, then check which columns the reader needs
for this selection. The plan uses metadata. Once you have it, you can
check other selections offline.

``` r

chest_plan <- glc_collection_plan(
  iztech, variable_scope = "all", file_group = chest
)
inputs <- glc_collection_read_columns(chest_plan, variables = "LIGHT")
inputs[, c("name", "selected_for_output", "automatic")]
#> # A tibble: 2 × 3
#>   name     selected_for_output automatic
#>   <chr>    <lgl>               <lgl>    
#> 1 LIGHT    TRUE                FALSE    
#> 2 Datetime FALSE               TRUE
```

`LIGHT` is the requested measurement. The reader also needs `Datetime`
to place each reading in time. Pass just `"LIGHT"` to
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
and the reader will include the timestamp automatically.

## How many rows contain a reading?

Read the first 10,000 rows from the chest file. This is a preview of one
recording. The row limit applies after the file downloads. Interactive
sessions show progress unless you set `progress = FALSE`.

``` r

light_collection <- glc_read(
  iztech,
  dataset_id = iztech_dataset,
  file_group = chest,
  variables = "LIGHT",
  n_max = 10000
)
light_collection[, c("file_group_id", "device_id", "timezone")]
#> <GLC data collection>
#> File groups: 1
#> # A tibble: 1 × 3
#>   file_group_id          device_id   timezone       
#>   <chr>                  <chr>       <chr>          
#> 1 MELIDOS_IZTECH_S001:17 IZTECH_AL02 Europe/Istanbul
```

The collection has one row per file group. Each group holds its own data
table.
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md)
checks that the groups have compatible columns, time zones and recording
metadata before combining them. Here we have one group, and each row in
the combined table represents one timestamp.

``` r

light_data <- glc_collect(light_collection)
with_reading <- sum(!is.na(light_data$LIGHT))
c(rows = nrow(light_data), with_reading = with_reading)
#>         rows with_reading 
#>        10000         4876
```

Of the first 10,000 timestamps, 4,876 have a reading. A missing value
leaves the light level unknown. A recorded zero is still a measurement.
The next step displays only rows with a reading and leaves the original
table intact.

``` r

recorded <- light_data[!is.na(light_data$LIGHT), ]
head(recorded[, c("Id", "Datetime", "LIGHT")], 3)
#> # A tibble: 3 × 3
#> # Groups:   Id [1]
#>   Id                  Datetime            LIGHT
#>   <fct>               <dttm>              <dbl>
#> 1 MELIDOS_IZTECH_S001 2024-12-23 14:14:06  114.
#> 2 MELIDOS_IZTECH_S001 2024-12-23 14:14:16  115.
#> 3 MELIDOS_IZTECH_S001 2024-12-23 14:14:26  121.
```

The first readings belong to the same dataset (`Id`). `Datetime` is
ready for time-based operations. These rows describe only the beginning
of one recording, so they cannot establish a typical day’s exposure.

## How can I trace a row back to its file?

The default output also includes `participant_Id`, `file_group_id` and
`file.name`. To inspect the internal source information, collect the
same import with `standardize = "none"`.

``` r

source_data <- glc_collect(light_collection, standardize = "none")
source_data$.glc_file_group[1]
#> [1] "MELIDOS_IZTECH_S001:17"
source_data$.glc_source_file[1]
#> [1] "data/files/sensor/IZTECH_S001_light_chest.csv"
```

The group and source path identify the original file. Even though we
selected only `LIGHT`, the reader used the timestamp column to construct
`.glc_datetime`.

## Where to go next

- [Discover and inspect data
  packages](https://tscnlab.github.io/glc-dp-r/articles/discover-and-inspect.md)
  explains how to check the revision, metadata and available files.
- [Import and download
  data](https://tscnlab.github.io/glc-dp-r/articles/import-and-download.md)
  covers diary timestamps, factors, metadata joins and reproducible
  local subsets.
- [Explore and hand off data with the Shiny
  app](https://tscnlab.github.io/glc-dp-r/articles/glc-data-explorer.md)
  shows the same selection in the browser.
- For a full recording, see LightLogR’s guides to [visualizing logger
  data](https://tscnlab.github.io/LightLogR/articles/Visualizations.html)
  and [calculating light exposure
  metrics](https://tscnlab.github.io/LightLogR/articles/Metrics.html).
