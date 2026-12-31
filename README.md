PlateMeta
================
Jason T. Serviss
2026-12-30

<!-- README.md is generated from README.Rmd. Please edit that file -->

<!-- badges: start -->

[![R-CMD-check](https://github.com/jasonserviss/PlateMeta/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jasonserviss/PlateMeta/actions/workflows/R-CMD-check.yaml)

[![Codecov test
coverage](https://codecov.io/gh/jasonserviss/PlateMeta/graph/badge.svg)](https://app.codecov.io/gh/jasonserviss/PlateMeta)
<!-- badges: end -->

`PlateMeta` parses, validates, and resolves plate-based metadata for
high-throughput genomics assays (including RNA-seq, scRNA-seq, ChIP-seq,
and DNA-seq). It reads 3-sheet plate layouts from Google Drive / Google
Sheets (via `googledrive` and `googlesheets4`) or local `.xlsx` files
into a unified tibble.

## Installation

Install the development version from
[GitHub](https://github.com "PlateMeta GitHub repository"):

``` r
# install.packages("remotes")
remotes::install_github("jasonserviss/PlateMeta")
```

## Authentication & Token Caching (`.secrets/`)

`PlateMeta` uses `googledrive` and `googlesheets4` for cloud access.
Because `googledrive`’s default scope covers Drive file discovery and
Google Sheets reading, you can authenticate once and share the cached
token across both packages:

``` r
library(googledrive)
library(googlesheets4)

# One-time interactive login (ensure .secrets/ is in .gitignore)
drive_auth(cache = ".secrets")

# Reuse cached token in non-interactive sessions
drive_auth(cache = ".secrets", email = TRUE)
gs4_auth(token = drive_token())
```

## Template setup

Sheet names and column keys are **case- and number-sensitive** (for
example, `Well` differs from `well` and `Wells`). Metadata resolves
hierarchically with precedence **Wells \> Columns \> Plate**, meaning
values in `Wells` override `Columns`, and `Columns` override `Plate`
when keys overlap.

### Workbook

- Must contain 3 plural-named sheets: **`Plate`**, **`Columns`**, and
  **`Wells`**.

### Plate sheet

- Must contain exactly 2 columns: **`Key`** and **`Value`**.
- **`unique_key`** (mandatory): Unique plate identifier matching the
  file/sheet name.
- **`wells_in_plate`** (mandatory): Number of wells on the plate
  (typically `96` or `384`; see *Adding non-standard metadata* for
  custom counts).
- **`Missing`** (optional): Set to `TRUE` in `Columns` or `Wells` to
  exclude empty columns or wells from the final metadata table;
  otherwise, all wells defined by `wells_in_plate` are retained.

### Columns sheet

- **`Column`** (mandatory, singular): Must list every column for the
  plate format specified in `wells_in_plate`.
- Zero-pad single-digit columns (use `"01"` rather than `"1"`).

### Wells sheet

- **`Well`** (mandatory, singular): Must list every well coordinate for
  the plate format specified in `wells_in_plate`.
- Zero-pad single-digit column coordinates (use `"A01"` rather than
  `"A1"`).

### Dates

- Include `"date"` in any date key name.
- Format dates compactly as `YYYYMMDD` or `YYMMDD` with zero-padded
  months and days (for example, `20181201` or `181201`).

## Importing metadata into R

Use `metadata()` to fetch, validate, resolve precedence, and expand
plate metadata into one row per sample:

``` r
library(PlateMeta)

# From Google Drive / Google Sheets
meta <- metadata(
  plate = "<plate_sheet_name>",
  path = "Sorted.cell.line.multiplets_SCM"
)

# From a local .xlsx file (no Google authentication required)
meta_local <- metadata(
  plate = "example_plate.xlsx",
  path = "path/to/plates",
  local = TRUE
)
```

To inspect the raw, unmerged list of 3 tibbles (`Wells`, `Columns`,
`Plate`) before precedence resolution, call `getPlateMeta()` with the
same arguments.

## Adding non-standard metadata

For custom sample counts that do not follow standard 96- or 384-well
layouts, set `wells_in_plate` in the `Plate` sheet to your total sample
count, leave the `Columns` sheet empty of annotation columns, and supply
experiment-wide metadata in `Plate` and per-sample metadata in `Wells`.
