# Discover and inspect data packages

Which recording contains eye-level light measurements, and can you tell
which person and time zone it belongs to before downloading it? We will
use the MELIDOS IZTECH package to follow a registry entry down to an
individual variable. The examples use `glcdp` 1.3.0 and schema 4.0.0.
The website runs the remote examples. Offline builds show the code for
you to run in order with an internet connection.

``` r

library(glcdp)
```

## Choose a revision

Each registry row represents one repository. A repository’s current
revision can fail validation while an earlier passing revision remains
available. Check both before choosing a revision.

``` r

packages <- glc_packages()
registry_row <- glc_search_packages("melidos-iztech", packages)
as.data.frame(registry_row)[, c(
  "repository", "current_status", "has_latest_pass",
  "latest_pass_schema_version", "attestation_verified"
)]
#>                           repository current_status has_latest_pass
#> 1 tscnlab/melidos-iztech-glc-dataset           pass            TRUE
#>   latest_pass_schema_version attestation_verified
#> 1                      4.0.0                 TRUE
```

`has_latest_pass` tells you whether a passing revision is available.
`attestation_verified` tells you whether the registry verified the
validation evidence. To look beyond IZTECH, use
`glc_search_packages(packages = packages, has_pass = TRUE)`. Registry
results are cached for the R session. Use `glc_packages(refresh = TRUE)`
to fetch a new snapshot.

Open IZTECH and compare the selected commit with the registry entry.

``` r

iztech_repository <- registry_row$repository[[1]]
iztech <- glc_open(iztech_repository)
iztech$commit
#> [1] "1ded4b274407dae9111f3103ae86797760bf7437"
identical(iztech$commit, registry_row$latest_pass_commit[[1]])
#> [1] TRUE
```

A match means the handle points to the exact passing revision in this
registry snapshot. The default can change after the next validation.
Save the full commit identifier in your analysis script to reproduce
this choice. For example, the following identifier pins the schema 4.0.0
revision used for this walkthrough.

``` r

pinned <- glc_open(
  iztech_repository,
  ref = "1ded4b274407dae9111f3103ae86797760bf7437"
)
pinned
#> <GLC data package>
#> Source: tscnlab/melidos-iztech-glc-dataset@1ded4b274407
#> Schema: 4.0.0
#> Registry revision: verified
```

You can still inspect an older commit after it leaves the registry’s
current and latest passing entries. In that case the handle reports the
revision as unverified. Use `ref = "current"` to inspect the current
revision, including a failed one. For private repositories, supply a
token through `GITHUB_PAT` or `GITHUB_TOKEN` and keep it out of scripts.

## Follow one dataset to the eye-level sensor

The summary distinguishes datasets from measurement files. A
metadata-only dataset can describe a study participant or planned
recording even when it has no files to import.

``` r

glc_summary(pinned)
#> <GLC package summary>
#> Schema: 4.0.0
#> Studies: 1 | Datasets: 17 | Participants: 17
#> File groups: 323 | Files: 323 | Variables: 5554
```

IZTECH has more files than datasets. To see why, start with the dataset
for S001 and check its participant link and file count.

``` r

iztech_dataset <- "MELIDOS_IZTECH_S001"
dataset <- glc_datasets(pinned, dataset_id = iztech_dataset)
dataset[, c("dataset_id", "participant_id", "file_group_count", "file_count")]
#> # A tibble: 1 × 4
#>   dataset_id          participant_id file_group_count file_count
#>   <chr>               <chr>                     <int>      <int>
#> 1 MELIDOS_IZTECH_S001 IZTECH_S001                  19         19
```

One participant can contribute several recordings. The file inventory
has one row per file. Limit it to light recordings for S001 and compare
their sensor locations.

``` r

light_files <- glc_files(
  pinned, dataset_id = iztech_dataset, modality = "light", available = TRUE
)
light_files[, c("file_group_id", "device_location", "device_id", "timezone")]
#> # A tibble: 3 × 4
#>   file_group_id          device_location device_id   timezone       
#>   <chr>                  <chr>           <chr>       <chr>          
#> 1 MELIDOS_IZTECH_S001:17 chest           IZTECH_AL02 Europe/Istanbul
#> 2 MELIDOS_IZTECH_S001:18 eye level       IZTECH_AL03 Europe/Istanbul
#> 3 MELIDOS_IZTECH_S001:19 wrist           IZTECH_AL01 Europe/Istanbul
```

The chest, eye-level and wrist sensors have different group IDs. Select
the eye-level group by location, then check whether it reports melanopic
equivalent daylight illuminance (EDI) and in what units.

``` r

eye <- light_files$file_group_id[light_files$device_location == "eye level"]
edi <- glc_variables(pinned, file_group = eye, term = "melanopic_edi")
edi[, c("file_group_id", "name", "term", "type", "unit")]
#> # A tibble: 1 × 5
#>   file_group_id          name  term          type    unit 
#>   <chr>                  <chr> <chr>         <chr>   <chr>
#> 1 MELIDOS_IZTECH_S001:18 MEDI  melanopic_edi numeric lx
```

The semantic term `melanopic_edi` identifies the quantity. `MEDI` is its
name in this file, in lux. You can pass either `terms = "melanopic_edi"`
or `variables = "MEDI"` to
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
for this group.

Schema 4 describes time zones on variables.
[`glc_files()`](https://tscnlab.github.io/glc-dp-r/reference/glc_files.md)
shows the zone of the primary timestamp. Inspect individual declarations
to see whether a group includes additional timestamps or dates.

``` r

columns <- glc_variables(pinned, file_group = eye)
columns[columns$type %in% c("datetime", "date", "time"),
        c("name", "type", "format", "timezone")]
#> # A tibble: 1 × 4
#>   name     type     format              timezone       
#>   <chr>    <chr>    <chr>               <chr>          
#> 1 Datetime datetime YYYY-MM-DD HH:mm:ss Europe/Istanbul
```

The timestamp uses `Europe/Istanbul`. A missing dataset-level time zone
in
[`glc_datasets()`](https://tscnlab.github.io/glc-dp-r/reference/glc_datasets.md)
is expected with this schema. A date by itself also has no time zone.

## Check the participant link

The descriptor lists the resources available for this revision. Identify
the participant resource and its storage format.

``` r

resources <- glc_resources(pinned)
resources[resources$resource %in% c("study", "participants"),
          c("resource", "path", "format")]
#> # A tibble: 2 × 3
#>   resource     path                  format
#>   <chr>        <chr>                 <chr> 
#> 1 study        data/study.json       NA    
#> 2 participants data/participants.csv csv
```

Use
[`glc_metadata()`](https://tscnlab.github.io/glc-dp-r/reference/glc_metadata.md)
to load just those resources. JSON records can be lists, tabular
resources become tibbles and directory resources are named lists keyed
by package-relative path. Match the participant using the ID from the
dataset.

``` r

metadata <- glc_metadata(pinned, resources = c("study", "participants"))
people <- metadata$participants
people[people$participant_internal_id == dataset$participant_id,
       c("participant_internal_id", "participant_age")]
#> # A tibble: 1 × 2
#>   participant_internal_id participant_age
#>   <chr>                             <dbl>
#> 1 IZTECH_S001                          27
```

This is one reported age for the participant. It applies to all three
sensor locations. Other packages may report an inclusive band such as
`26-30` or an open-ended band such as `65-inf`. Preserve the reported
precision when joining participant information to recordings.

When the field name is unknown, search for it first. Here we look for
participant fields containing the word “age”.

``` r

hits <- glc_search_metadata(
  pinned, "age", resources = "participants", search_in = "fields"
)
head(hits[, c("resource", "record", "field", "value")], 3)
#> # A tibble: 3 × 4
#>   resource     record field           value
#>   <chr>         <int> <chr>           <chr>
#> 1 participants      1 participant_age 27   
#> 2 participants      2 participant_age 24   
#> 3 participants      3 participant_age 23
```

Each result is a field match. The record number locates the entry in its
resource. Use participant IDs to link records between resources.

## Distinguish a local subset from a metadata-only dataset

Download just the eye-level file and its metadata to a temporary
directory. Substitute a project directory to keep the subset after R
exits.

``` r

subset_dir <- tempfile("iztech-subset-")
downloaded <- glc_download(
  pinned, subset_dir, include = "data", file_group = eye
)
```

Compare the local files with the full set of declarations for S001.

``` r

local <- glc_open(subset_dir, quiet = TRUE)
local_files <- glc_files(local, dataset_id = iztech_dataset)
c(declared = nrow(local_files), available = sum(local_files$available))
#>  declared available 
#>        19         1
```

Only the eye-level recording is available locally. Other files are still
declared because the subset retains the original metadata. A
metadata-only dataset has zero declared files. You can inspect its
metadata, but there are no measurements to read.

Continue with [Import and download
data](https://tscnlab.github.io/glc-dp-r/articles/import-and-download.md)
for timestamp conversion, metadata joins and a check of the reopened
data.
