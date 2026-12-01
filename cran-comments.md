## Update

glcdp 1.2.0 adds support for GLC schemas 3.1.0 and 3.2.0, including
metadata-only datasets, recording duration and study summary statistics.
It preserves calibration dates and the new "uncalibrated" value as character
data. Registry discovery uses the active GLC framework feed.

## R CMD check

The source archive passed R CMD check --as-cran --run-donttest on macOS
27.0.1 arm64 with R 4.6.1. There were 0 errors, 0 warnings and 0 notes.
The check built the PDF and HTML manuals and rebuilt all four vignettes.

The optional network checks were run separately. All 19 reference examples,
including their interactive branches, ran successfully. The Shiny launch
example served the Explorer over HTTP. All four vignettes rendered with
their network examples enabled. Documentation URL checks passed.

GitHub Actions covers R release on macOS, Windows and Ubuntu, with R-devel
and oldrel-1 on Ubuntu. The optional schema integration test exercises a
published package at a fixed commit.
[Platform checks](https://github.com/tscnlab/glc-dp-r/actions/runs/46670028246)
and [live integration](https://github.com/tscnlab/glc-dp-r/actions/runs/46670119742).

## Reverse dependencies

The CRAN package index listed no reverse dependencies in Depends, Imports,
LinkingTo, Suggests or Enhances on 1 December 2026.
