## Update

glcdp 1.3.0 adds support for Global Light Commons schemas 3.1.0, 3.2.0
and 4.0.0 since the previous CRAN release (1.1.0). It reads temporal
columns using their declared formats, time zones and date references.
glc_collection_read_columns() identifies the inputs needed for a selection
from a saved full plan, including automatically required dates and times.
It supports metadata-only datasets, preserves reported age bands and
calibration status, and uses the active GLC registry.

## Checks

R CMD check --as-cran --run-donttest completed with 0 errors, 0 warnings
and 0 notes on macOS 27.0.1 arm64 with R 4.6.1. This included rebuilding
all four vignettes and the PDF and HTML manuals.

The tests and vignettes skip remote data by default. I also ran the live
tests, all 20 documented examples including the interactive branches, and
all four vignettes with network examples enabled. The Shiny example served
the Explorer successfully. The documentation URL check passed.

## Reverse dependencies

On 14 December 2026 the CRAN source package index listed no reverse
dependencies in Depends, Imports, LinkingTo, Suggests or Enhances.
