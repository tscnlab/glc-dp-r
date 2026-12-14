# Import and download data

Can you use a sleep diary’s wake time directly in R? Which device
recorded the light measurements, and can you reproduce the same import
offline? We will answer these questions for one participant in the
MELIDOS IZTECH package. Each step uses the same schema 4.0.0 revision
and `glcdp` 1.3.0.

The website runs the remote examples. Ordinary package builds show the
code without downloading study data. Run the chunks in order with an
internet connection to reproduce the results.

``` r

library(glcdp)
```

## Keep the revision and participant fixed

Pin the published revision so the file-group IDs and variable
declarations stay the same when you repeat the example.

``` r

iztech_repository <- "tscnlab/melidos-iztech-glc-dataset"
revision <- "1ded4b274407dae9111f3103ae86797760bf7437"
iztech <- glc_open(iztech_repository, ref = revision)
iztech
#> <GLC data package>
#> Source: tscnlab/melidos-iztech-glc-dataset@1ded4b274407
#> Schema: 4.0.0
#> Registry revision: verified
```

A dataset can include questionnaires, diary entries and several sensor
streams. Locate the three files we will use for S001.

``` r

iztech_dataset <- "MELIDOS_IZTECH_S001"
iztech_demographics <- "MELIDOS_IZTECH_S001:4"
iztech_diary <- "MELIDOS_IZTECH_S001:14"
iztech_chest_light <- "MELIDOS_IZTECH_S001:17"

file_inventory <- glc_files(iztech, dataset_id = iztech_dataset)
selected <- c(iztech_demographics, iztech_diary, iztech_chest_light)
files <- file_inventory[file_inventory$file_group_id %in% selected, ]
data.frame(group = files$file_group_id, file = basename(files$path))
#>                    group                         file
#> 1  MELIDOS_IZTECH_S001:4 IZTECH_S001_demographics.csv
#> 2 MELIDOS_IZTECH_S001:14 IZTECH_S001_sleepdiaries.csv
#> 3 MELIDOS_IZTECH_S001:17  IZTECH_S001_light_chest.csv
```

The files describe different things. A diary row describes a sleep
episode, a sensor row represents a point in time and the demographics
file describes the person. We will import them separately.

## Check the sleep diary timestamps

A diary can record several times in one row. Inspect the declared type,
format and zone of each timestamp before reading the file.

``` r

diary_vars <- glc_variables(iztech, file_group = iztech_diary)
timestamps <- diary_vars[diary_vars$type == "datetime", ]
timestamps[, c("name", "format", "timezone")]
#> # A tibble: 5 × 3
#>   name      format              timezone       
#>   <chr>     <chr>               <chr>          
#> 1 bedtime   YYYY-MM-DD HH:mm:ss Europe/Istanbul
#> 2 sleepprep YYYY-MM-DD HH:mm:ss Europe/Istanbul
#> 3 wake      YYYY-MM-DD HH:mm:ss Europe/Istanbul
#> 4 out_ofbed YYYY-MM-DD HH:mm:ss Europe/Istanbul
#> 5 sleep     YYYY-MM-DD HH:mm:ss Europe/Istanbul
```

All five events in this diary use `Europe/Istanbul`. The main event is
bedtime. Select the declared timestamps and inspect the first few
episodes.

``` r

diary_collection <- glc_read(
  iztech, dataset_id = iztech_dataset, file_group = iztech_diary,
  variables = timestamps$name
)
diary <- glc_collect(diary_collection)
head(diary[, c("bedtime", "sleep", "wake")], 3)
#> # A tibble: 3 × 3
#>   bedtime             sleep               wake               
#>   <dttm>              <dttm>              <dttm>             
#> 1 2024-12-23 01:00:00 2024-12-23 02:00:00 2024-12-23 05:00:00
#> 2 2024-12-24 04:30:00 2024-12-24 04:35:00 2024-12-24 08:50:00
#> 3 2024-12-25 05:00:00 2024-12-25 05:20:00 2024-12-25 08:00:00
```

The first episode illustrates why the distinction matters. The
participant reported going to bed before falling asleep. Subtracting
bedtime from wake time would include that interval. Before doing any
time arithmetic, check which event supplies `Datetime` and which zone R
uses for `wake`.

``` r

identical(diary$Datetime, diary$bedtime)
#> [1] TRUE
inherits(diary$wake, "POSIXct")
#> [1] TRUE
attr(diary$wake, "tzone")
#> [1] "Europe/Istanbul"
```

The first check confirms that `Datetime` comes from bedtime. Wake time
is already a `POSIXct` in the declared zone, so there is no need to
convert it again. A column declared as a custom string stays text, even
if the values resemble timestamps. This matters when reusing an older
teaching copy of a package.

Other schema 4 packages can describe times in several ways.

- A calendar date imports as `Date`. A date-only main reference keeps
  that class in `Datetime`.
- A paired clock time uses the date named in `date_column` on the same
  row. A missing date or time produces a missing timestamp. An overnight
  diary needs the correct wake date in the source.
- A standalone clock time such as a usual bedtime has no date. It
  imports as `hms`, or as text if the source includes a numeric UTC
  offset.
- A fixed collection date or timestamp applies to all rows in that file
  group. Other temporal columns still use their own declarations.

The reader checks numeric offsets against the declared zone when a date
is available. A zone can vary between columns in the same file. Use the
zone of the event you are analysing.

## Choose a measurement and check its units

For the chest sensor, inspect the primary variable. The semantic term
identifies the quantity and the name identifies the source column.

``` r

primary <- glc_variables(iztech, file_group = iztech_chest_light, primary = TRUE)
primary[, c("name", "term", "unit")]
#> # A tibble: 1 × 3
#>   name  term          unit 
#>   <chr> <chr>         <chr>
#> 1 MEDI  melanopic_edi lx
```

Here `MEDI` is melanopic equivalent daylight illuminance (EDI) in lux.
We can select it by name, by `terms = "melanopic_edi"` or, for this
particular group, with `primary_only = TRUE`. Use the file name as an
additional selector and limit the preview to the first 10,000 rows.

``` r

source_file <- basename(files$path[files$file_group_id == iztech_chest_light])
light_collection <- glc_read(
  iztech, dataset_id = iztech_dataset, file_group = iztech_chest_light,
  files = source_file, variables = "MEDI", n_max = 10000
)
light_collection[, c("file_group_id", "device_id", "timezone", "datetime_date")]
#> <GLC data collection>
#> File groups: 1
#> # A tibble: 1 × 4
#>   file_group_id          device_id   timezone        datetime_date
#>   <chr>                  <chr>       <chr>           <chr>        
#> 1 MELIDOS_IZTECH_S001:17 IZTECH_AL02 Europe/Istanbul Datetime
```

The collection has one row per file group. The `data` list-column holds
the measurements. `n_max` limits rows parsed per file after download.
Use `dataset_id = "all"` only if you intend to read every available
dataset. Set `progress = FALSE` to suppress interactive progress.

Check the first source row and how many rows have a measurement.

``` r

source_data <- glc_collect(light_collection, standardize = "none")
head(source_data[, c(".glc_file_group", ".glc_datetime", "MEDI")], 1)
#> # A tibble: 1 × 3
#>   .glc_file_group        .glc_datetime        MEDI
#>   <chr>                  <dttm>              <dbl>
#> 1 MELIDOS_IZTECH_S001:17 2024-12-23 00:00:06    NA
c(rows = nrow(source_data), measured = sum(!is.na(source_data$MEDI)))
#>     rows measured 
#>    10000     4876
```

The first timestamp has no recorded value. Treating every timestamp as a
light reading would overstate the available measurements.
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
used the source timestamp to create `.glc_datetime` even though the
selection requested only `MEDI`.

## Collect the readings for LightLogR

The default
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md)
output is grouped by dataset (`Id`) and ordered by `Id` and `Datetime`.
It includes `file_group_id`, `participant_Id` and `file.name`. Display
just the first three observed values.

``` r

light_data <- glc_collect(light_collection)
observed <- light_data[!is.na(light_data$MEDI), ]
head(observed[, c("Id", "Datetime", "MEDI")], 3)
#> # A tibble: 3 × 3
#> # Groups:   Id [1]
#>   Id                  Datetime             MEDI
#>   <fct>               <dttm>              <dbl>
#> 1 MELIDOS_IZTECH_S001 2024-12-23 14:14:06  65.9
#> 2 MELIDOS_IZTECH_S001 2024-12-23 14:14:16  65.9
#> 3 MELIDOS_IZTECH_S001 2024-12-23 14:14:26  68.6
```

Each row now shows a light measurement in lux and its local timestamp.
The full `light_data` table still contains the gaps. Check data quality
and coverage before using the [LightLogR metrics
guide](https://tscnlab.github.io/LightLogR/articles/Metrics.html).

For multiple groups,
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md)
checks the columns, declared types, factor levels, temporal
declarations, modalities, roles and data states. Separate groups can use
different devices. Their file-group IDs preserve the individual links.

## Link the recording to a participant and device

Which device recorded these observations?
[`extract_metadata()`](https://tscnlab.github.io/glc-dp-r/reference/extract_metadata.md)
follows the file group to its device and dataset, then the dataset to
its participant. Request only the fields needed to identify the
recording.

``` r

fields <- c("participant_age", "device_model", "device_calibration_date")
dataset_metadata <- extract_metadata(light_data, iztech, fields = fields)
dataset_metadata[, c("file_group_id", fields)]
#> # A tibble: 1 × 4
#>   file_group_id          participant_age device_model    device_calibration_date
#>   <chr>                            <dbl> <chr>           <chr>                  
#> 1 MELIDOS_IZTECH_S001:17              27 ActLumus AL0101 2024-09-20
```

The result has one row for this file group. A calibration declaration
can be an ISO date or the text `"uncalibrated"`. Keep the original text
if you derive a separate date column. Likewise, a participant age band
such as `26-30` gives a range of possible ages.

Use
[`add_metadata()`](https://tscnlab.github.io/glc-dp-r/reference/add_metadata.md)
when the same fields need to appear beside each measurement.

``` r

enriched <- add_metadata(light_data, iztech, fields = fields)
head(enriched[, c("Datetime", "participant_age", "device_model")], 2)
#> # A tibble: 2 × 3
#>   Datetime            participant_age device_model   
#>   <dttm>                        <dbl> <chr>          
#> 1 2024-12-23 00:00:06              27 ActLumus AL0101
#> 2 2024-12-23 00:00:16              27 ActLumus AL0101
identical(nrow(enriched), nrow(light_data))
#> [1] TRUE
```

The row count stays the same. The repeated age describes a single
participant. Averaging this column over recordings from several people
would give more weight to people with more rows. For a participant
summary, start with one record per person in
`glc_metadata(iztech, "participants")`.

Both helpers also accept a data frame or a local CSV or TSV file with a
matching key. The default key is `file_group_id`. Use `by = "Id"` for
dataset-level fields or `resource` to resolve ambiguous field names.

## Check categorical data before saving a subset

The demographics questionnaire is small enough to use for a complete
download and reimport. Compare its declared types with the imported
categories.

``` r

declarations <- glc_variables(iztech, file_group = iztech_demographics)
declarations[, c("name", "type")]
#> # A tibble: 8 × 2
#>   name                   type   
#>   <chr>                  <chr>  
#> 1 Id                     string 
#> 2 age                    numeric
#> 3 sex                    factor 
#> 4 gender                 factor 
#> 5 native_language        boolean
#> 6 language_specification factor 
#> 7 employment_status      factor 
#> 8 comments               boolean
```

Age is numeric and sex is a factor. A single respondent can supply only
one response, but the schema defines the complete set of response
levels.

``` r

demographics <- glc_read(
  iztech, dataset_id = iztech_dataset, file_group = iztech_demographics
)
demographic_data <- demographics$data[[1]]
c(rows = nrow(demographic_data), levels = nlevels(demographic_data$sex))
#>   rows levels 
#>      1      4
levels(demographic_data$sex)
#> [1] "Female"            "Male"              "Intersex"         
#> [4] "Prefer not to say"
```

These levels describe the response options available to the respondent.
An unknown level or an invalid timestamp stops the import by default.
With `problems = "warn"`, invalid values become missing and the reader
reports a warning. Inspect these cases before analysing the data.

## Reproduce the import offline

A remote read uses temporary storage. To keep a portable copy, choose a
project directory in place of
[`tempfile()`](https://rdrr.io/r/base/tempfile.html) below. The default
[`glc_download()`](https://tscnlab.github.io/glc-dp-r/reference/glc_download.md)
saves metadata and schemas. Request `include = "data"` to include the
demographics file.

``` r

data_dir <- tempfile("iztech-s001-demographics-")
downloads <- glc_download(
  iztech, data_dir, include = "data",
  dataset_id = iztech_dataset, file_group = iztech_demographics
)
```

The manifest (`glcdp-manifest.json`) records the source commit,
selection and file hashes. Reopen the local subset and check which
recording is available.

``` r

local <- glc_open(data_dir, quiet = TRUE)
available <- glc_files(local, available = TRUE)
available[, c("file_group_id", "available")]
#> # A tibble: 1 × 2
#>   file_group_id         available
#>   <chr>                 <lgl>    
#> 1 MELIDOS_IZTECH_S001:4 TRUE
identical(local$commit, iztech$commit)
#> [1] TRUE
```

The descriptor still lists the whole study. Only the selected
questionnaire was downloaded, so a message about a partial local package
is expected. Compare the complete imported tables, including the factor
levels.

``` r

local_collection <- glc_read(
  local, dataset_id = iztech_dataset, file_group = iztech_demographics
)
local_data <- glc_collect(local_collection)
identical(local_data, glc_collect(demographics))
#> [1] TRUE
```

A result of `TRUE` confirms that this local copy reproduces the remote
import. To reuse files between sessions without creating a portable
subset, set `cache_dir` in
[`glc_open()`](https://tscnlab.github.io/glc-dp-r/reference/glc_open.md).
Choose `include = "all"` in
[`glc_download()`](https://tscnlab.github.io/glc-dp-r/reference/glc_download.md)
only when you need every declared resource.
