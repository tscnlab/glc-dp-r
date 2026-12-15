# glcdp

`glcdp` discovers, inspects, downloads, and imports Global Light Commons
data packages. It is designed as infrastructure for packages such as
[LightLogR](https://tscnlab.github.io/LightLogR/) and LightLogWeb while
remaining independent of their analysis interfaces.

## Installation

Install `glcdp` from [CRAN](https://CRAN.R-project.org/package=glcdp).
The schema 4 examples require version 1.3.0 or later.

``` r

install.packages("glcdp")
```

If your platform still offers an older binary, you can install the CRAN
source release with `install.packages("glcdp", type = "source")`.

For the development version, install from GitHub.

``` r

# install.packages("pak")
pak::pak("tscnlab/glc-dp-r")
```

`glcdp` 1.3.0 supports GLC 4.0.0, 3.2.0, 3.1.0 and 3.0.0 through 3.0.2.
Schemas 1.0.0 and 2.0.0 retain limited legacy support.

In schema 4,
[`glc_variables()`](https://tscnlab.github.io/glc-dp-r/reference/glc_variables.md)
shows each temporal column’s format, time zone and date pairing.
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
imports declared datetimes and paired times as `POSIXct` in the relevant
zone, including secondary sleep diary events. Calendar dates stay
`Date`. Standalone clock times use `hms` or retain their original text
if they include a UTC offset. Custom strings remain text.
[`glc_files()`](https://tscnlab.github.io/glc-dp-r/reference/glc_files.md)
reports the zone of the primary timestamp.

From schema 3.1.0, a dataset can publish metadata without recordings.
[`glc_datasets()`](https://tscnlab.github.io/glc-dp-r/reference/glc_datasets.md)
lists these datasets and any declared recording duration, unit and
contiguity.
[`glc_metadata()`](https://tscnlab.github.io/glc-dp-r/reference/glc_metadata.md)
gives access to reported study summary statistics. From 3.2.0, a
device’s `device_calibration_date` can be a date or the literal
`"uncalibrated"` when an applicable date is unavailable. Both values are
preserved as text during metadata extraction. Participant ages can also
be published as bands such as `26-30` and `65-inf`.

## Read one light recording

Find the primary chest measurement for S001 and preview the first 10,000
timestamps. The count of non-missing values shows how many of those rows
contain a measurement.

``` r

melidos <- glcdp::glc_open("tscnlab/melidos-iztech-glc-dataset")
group <- "MELIDOS_IZTECH_S001:17"
primary <- glcdp::glc_variables(melidos, file_group = group, primary = TRUE)
primary[, c("name", "term", "unit")]

collection <- glcdp::glc_read(
  melidos, dataset_id = "MELIDOS_IZTECH_S001", file_group = group,
  variables = "MEDI", n_max = 10000
)
light_data <- glcdp::glc_collect(collection)
c(rows = nrow(light_data), measured = sum(!is.na(light_data$MEDI)))
```

Remote reads use temporary session storage unless a cache directory is
explicitly supplied. Persistent downloads are made only through
[`glc_download()`](https://tscnlab.github.io/glc-dp-r/reference/glc_download.md)
or an explicit cache directory.

## Interactive data explorer

Install the optional dependencies and launch the local explorer.

``` r

install.packages(c("shiny", "bslib"))
glcdp::glc_explore()
```

The app browses passing registry revisions, summarizes package contents,
and filters participants, devices, datasets, file groups, semantic
terms, and source variables. The completed summary can start the larger
contents load in place and reports its progress, completion, or retry
action centrally. Repeated participant-specific file groups can be
narrowed by device, wearing position, modality, role, state, contained
variable, or semantic term. Numeric participant characteristics use
range filters, and the metadata hierarchy loads complete records
incrementally while the table view retains full paging. Repeated
metadata fields are folded with their record counts, and large
file-group, variable, and handoff inventories use paging and server-side
search choices to keep browser interaction responsive. A page-level busy
indicator remains visible while reactive filtering or rendering is in
progress. It builds a small configurable preview before exporting an
annotated R script that downloads and imports the exact selection.
Package data remain on the machine running the app.

## Documentation

The [package website](https://tscnlab.github.io/glc-dp-r/) includes a
complete function reference and workflow articles.

- [Get started with
  glcdp](https://tscnlab.github.io/glc-dp-r/articles/glcdp.html)
- [Explore and hand off data with the Shiny
  app](https://tscnlab.github.io/glc-dp-r/articles/glc-data-explorer.html)
- [Discover and inspect data
  packages](https://tscnlab.github.io/glc-dp-r/articles/discover-and-inspect.html)
- [Import and download
  data](https://tscnlab.github.io/glc-dp-r/articles/import-and-download.html)

LightLogR-standardized data returned by
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md)
use the dataset id as `Id`, retain the participant id as
`participant_Id`, provide `Datetime` and `file.name`, and omit internal
`.glc_*` provenance columns. The result follows the conventions used by
[LightLogR’s analysis and visualization
functions](https://tscnlab.github.io/LightLogR/reference/index.html).
