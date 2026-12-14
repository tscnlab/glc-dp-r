# Explore and hand off data with the Shiny app

Which chest-sensor files can you import together? We will use the GLC
data explorer to find compatible recordings in the MELIDOS IZTECH study,
preview one and export a script that reproduces the selection. You can
also use the Explorer to download metadata alone.

The selections below use schema 4.0.0 and `glcdp` 1.3.0. The screenshots
show the same workflow with the earlier IZTECH 3.0.2 revision. Commit
identifiers and some metadata fields have changed. The final R example
runs on the website and is shown as code in offline builds.

Install the optional dependencies once with
`install.packages(c("shiny", "bslib"))`. Then start the app.

``` r

glcdp::glc_explore()
```

The app opens in a browser. It runs in the current R session, and
package data are not uploaded to another service.

## 1. Open the validated IZTECH revision

The **Registry** starts with packages whose current validation status is
`pass`. Search for `iztech` to isolate the MELIDOS IZTECH package. The
status message still reports the complete registry count, while the
table shows the matching repository, validation state, and abbreviated
latest-passing SHA.

Only rows with a latest passing revision have an **Open** button.
Opening the IZTECH row pins its exact passing commit.

![GLC data explorer Registry filtered to iztech, showing the passing
MELIDOS IZTECH package and its latest validated
revision](figures/explorer-registry.png)

## 2. Understand the IZTECH package at a glance

After the package opens, the app moves directly to **Package summary**.
The validated revision contains 1 study, 17 datasets, 17 participants,
12 devices, 323 files, and 5,554 variable declarations. Each value box
is a shortcut to the corresponding inventory or metadata view.

Package details below the boxes pin the source repository, complete
revision SHA, schema version, registry verification, modalities, and
`Europe/Istanbul` time zone.

![MELIDOS IZTECH package summary with counts of 1 study, 17 datasets, 17
participants, 12 devices, 323 files, and 5,554
variables](figures/explorer-package-summary.png)

The central success message also offers **Load package contents**, which
starts the larger inventory load while the summary remains visible. The
same central box confirms completion and offers **Open package
contents**. You can retry a failed load there. Opening the completed
contents starts on **Metadata**, the first Package contents view.

## 3. Inspect schema-defined variables

Start in **Package contents**. The **Datasets** view links participants
to recordings. The **File groups** view shows the sensor location,
device, modality and time zone of the main timestamp. **Variables**
shows what each column measures. **Metadata** gives the study context.

In **File groups**, filter the wearing position to `chest`. A green
transfer action means that the groups have compatible declarations. An
orange action explains which fields differ. Resolve those differences
before combining measurements. The app still checks the values when it
reads the files.

The filtered state below confirms that all 17 IZTECH chest-sensor groups
are compatible for a direct handoff and offers the green transfer action
above the filters.

![MELIDOS IZTECH Package contents file-group view filtered to chest
position, showing 17 compatible groups across 17 datasets and the direct
Select and hand off action](figures/explorer-file-groups.png)

To check the meaning of individual columns, open **Variables**. The
example below shows the questionnaire’s acceptability items. Each
`factor` has a fixed set of possible responses.

In the schema 4 revision, try filtering to the diary group
`MELIDOS_IZTECH_S001:14`. The format and time zone appear next to the
timestamp declarations. Bedtime and wake time both use
`Europe/Istanbul`. A date by itself has no zone.

![MELIDOS IZTECH variable inventory filtered to S001 acceptability
variables, showing their declared factor type and semantic
term](figures/explorer-package-contents.png)

The focused metadata view below searches for `VLSQ8`. Opening the
matching participant-characteristics resource renders all 17 complete
records, while opening one record shows its five fields directly.

![MELIDOS IZTECH metadata hierarchy filtered to VLSQ8, with the
participant-characteristics resource and the compact five-field record
for participant S001 expanded](figures/explorer-metadata.png)

## 4. Choose a handoff and follow the guided steps

Open **Select & hand off**. First decide what the exported R script
should load. This choice determines whether the app needs a recording
selection and preview.

Choose **Package and metadata only** to work with study details or a
dataset that has no recordings. Select resources under **1. Package &
metadata** and choose **Review metadata export**. The script reopens the
downloaded metadata locally and returns `local_package` and
`glc_metadata`. This path skips the measurement preview.

Choose **Import matching data** for the chest recordings.

1.  In **2. File groups**, use the groups transferred from Package
    contents or filter by `chest` and the variable `MEDI`. Leave **Exact
    file groups (advanced)** empty to keep all matching groups.
2.  In **3. Participants & devices**, leave all participants selected
    for this comparison. You can later narrow the sample by participant
    or device. Exact ages use a slider. When the package includes age
    bands, choose the published labels directly.
3.  In **4. Variables & rows**, select the term `melanopic_edi` and the
    source column `MEDI`. Choose **LightLogR-compatible** output.
4.  In **5. Review**, check both the included groups and any exclusions.
    The app checks whether the selected variables can be combined. If
    there are incompatible groups it retains a compatible subset. Check
    that the remaining participants still answer your question.

You can clear a participant or variable filter to return to the original
file-group selection.

The screenshot starts with all 17 datasets, filters the file groups to
the `chest` wearing position and groups containing `MEDI`, and requests
source variable `MEDI` with semantic term `melanopic_edi`. The field
filters retain 17 of 323 groups and explain that 306 were excluded. The
variable filters retain all 17 compatible groups, so the selection stays
ready instead of producing a long incompatibility error.

![Compatible MELIDOS IZTECH handoff for all 17 datasets, showing
melanopic EDI and MEDI filters plus concise counts of 17 included and
306 structurally excluded file groups](figures/explorer-selection.png)

## 5. Preview a small sample

For the smaller preview and export walkthrough, narrow the selection to
`MELIDOS_IZTECH_S001:17` and click **Use all variables**. The resulting
summary contains participant `IZTECH_S001`, device `IZTECH_AL02`, 1
dataset, 1 file group, all 37 source variables, 1 file, and an estimated
transfer of 11.4 MB. The collection mode remains
**LightLogR-compatible**.

Open **6. Preview** and keep the default limit of 10 rows. The preview
can sample two files, but only one is selected here. The app transfers
the whole file before limiting the number of rows. The separate
**Maximum rows per file** setting determines how many rows the exported
script reads.

Choose **Build preview**. Each row represents a sensor timestamp. The
first rows have missing light values and the `is.implicit` flag marks
timestamps before measurements began. A missing value leaves the light
level unknown. Increase the preview limit or inspect the full recording
before drawing conclusions about the data available.

![MELIDOS IZTECH preview step with separate file and row limits, the
collected chest-sensor table directly below the full-width Build preview
action, and fixed equal-width Review and Export
navigation](figures/explorer-preview.png)

## 6. Export the reproducible R workflow

Open **7. Export to R**. Check the revision, group, variables and row
limit in the displayed script before downloading it. The script reuses a
matching local copy or downloads the selection, opens it with
[`glc_open()`](https://tscnlab.github.io/glc-dp-r/reference/glc_open.md),
and runs
[`glc_read()`](https://tscnlab.github.io/glc-dp-r/reference/glc_read.md)
and
[`glc_collect()`](https://tscnlab.github.io/glc-dp-r/reference/glc_collect.md).
It leaves the package handle in `local_package` and the combined table
in `glc_data`.

![Export step for the MELIDOS IZTECH chest-sensor selection, with the
annotated R script directly below its download button, a fixed Preview
button, and the exact passing revision described beside
it](figures/explorer-export.png)

Save `melidos-iztech-glc-dataset-selection.R` with the analysis. Run the
downloaded script in R to recreate the selection. The preview limit does
not restrict this import.

![R script downloaded dialog naming the MELIDOS IZTECH selection script
and offering to continue
exploring](figures/explorer-download-complete.png)

## Check the preview in R

To check the preview independently of the app, repeat its ten-row import
for the same group. The exported script also handles the local download.

``` r

iztech <- glcdp::glc_open(
  "tscnlab/melidos-iztech-glc-dataset",
  ref = "1ded4b274407dae9111f3103ae86797760bf7437"
)
preview <- glcdp::glc_read(
  iztech, dataset_id = "MELIDOS_IZTECH_S001",
  file_group = "MELIDOS_IZTECH_S001:17", n_max = 10
)
preview_data <- glcdp::glc_collect(preview)
head(preview_data[, c("Datetime", "is.implicit", "MEDI")], 3)
#> # A tibble: 3 × 3
#>   Datetime            is.implicit  MEDI
#>   <dttm>              <lgl>       <dbl>
#> 1 2024-12-23 00:00:06 TRUE           NA
#> 2 2024-12-23 00:00:16 TRUE           NA
#> 3 2024-12-23 00:00:26 TRUE           NA
```

The timestamps have a zone even when there is no sensor value. Compare
the number of preview rows with the number containing a measurement.

``` r

c(rows = nrow(preview_data), measured = sum(!is.na(preview_data$MEDI)))
#>     rows measured 
#>       10        0
```

The first ten timestamps have no recorded melanopic EDI values. To see
where measurements begin, use the larger sample in [Get started with
glcdp](https://tscnlab.github.io/glc-dp-r/articles/glcdp.md).
