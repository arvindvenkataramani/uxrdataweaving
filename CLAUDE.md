# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

`uxrdataweaving` is a small R package (v0.1.0, GPL-3) of helper functions for UX research data work: importing/exporting tables, expanding and counting values in survey-style data, time parsing, colour palettes, card-sort similarity matrices and dendrogram plotting. It is an RStudio package project (`uxrdataweaving.Rproj`).

## Commands

devtools is not installed; use roxygen2, testthat and `R CMD` directly. Run from the repo root:

- Regenerate `NAMESPACE` and `man/`: `Rscript -e 'roxygen2::roxygenise()'`
- Run all tests: `Rscript -e 'testthat::test_local()'`
- Run one test file: `Rscript -e 'testthat::test_local(filter = "dataexpander")'` (matches `tests/testthat/test-<filter>.R`)
- Load for interactive use: `pkgload::load_all()`
- Full check: build and check in a scratch directory, not the repo: `R CMD build <repo>` then `R CMD check --no-manual uxrdataweaving_0.1.0.tar.gz`. It currently passes with one NOTE, about the `data_set.*` globals.

Tests use testthat edition 3 and live in `tests/testthat/`, one file per `R/` file.

## How the package is put together

- **roxygen2 owns `NAMESPACE` and `man/`.** Never edit them by hand: edit the `#'` blocks in `R/*.r` and regenerate. Markdown is on (`Roxygen: list(markdown = TRUE)`), so backticks render as code. A function is public only if its roxygen block has `@export`. Every package used via `@importFrom`/`@import` must also be listed under `Imports:` in `DESCRIPTION`. Examples that touch files go inside `\dontrun{}`.
- **`scripts/loadlib.r` is not part of the package** (it is in `.Rbuildignore`). It holds the `loadlib.*()` helpers that `library()` groups of packages into an analysis session; analyses `source()` it. Don't move it back into `R/`: package code must not attach packages.
- **Data-shape conventions:** most functions take a data frame and refer to columns by numeric index ranges (`map_colrange`, `map_delim`). The `map_*` functions treat `NA`, `""` and whitespace-only cells as blank, and require codes to be whole numbers in `targetmin..targetmin + targetrange - 1`. `map_*` and `countvalues*` accept the literal strings `"rank"`, `"blanks"` and `"nonblanks"` as mode switches in place of a value.
- **`compute_similarity_matrix` matches cards by `card_number`**, so card numbers can be any IDs (numeric, character or factor). Rows and columns follow `cards_table` order, and the pair counts come from `crossprod` of a group-by-card incidence matrix.
- **Non-exported global state:** `R/dataio.r` has a `data_set.*` family that keeps a list of table names in global variables (`<<-`) and bulk-exports them with `savedata()`.
- **Code style:** a mix of `=` and `<-` assignment, two-space indentation, dotted names for exported helpers (`replace.blanks`, `countvalues.matrix`). Dotted names like `countvalues.matrix` look like S3 methods to R but are called directly, not dispatched.

## Callers outside this repo

`../ADAS Cluster Analysis/ADAS Cluster Analysis.Rmd` used an earlier copy of these functions (`importdata`, `savedata`, `replace.blanks`, `reverse.rows`, `loadlib.*`). It does `as.data.frame(replace.blanks(rawdata))`, and its later `table()` calls and `rownames(...) = features$FeatureName` labelling depend on `replace.blanks` returning **left-padded character codes** (`" 1"`, `" 2"`, … `"12"`), which sort in numeric order. Its 2018 outputs (`data_activity groups.csv`, `data - misc and backup/rawdata_featuredata.csv`) show that padding. Changing `replace.blanks` to keep column types, or to stop padding, would silently mislabel that notebook's feature and activity tables.

## Known broken or unfinished code

These are still wrong in the source; don't assume they work:

- `replace.values()` and `replace.blanks()` go through `apply()`, so they return a character matrix with numbers left-padded to a common width. `replace.values()` errors on `NA` and misses padded numbers in mixed-type data. Their return type is deliberately unchanged; see "Callers outside this repo".
- `countvalues()` doesn't treat `""` as blank, and returns a scalar for a 1-row table but a matrix otherwise.
- `importdata()` ignores `replaceblanks`. `openxlsx::read.xlsx` drops empty columns by default, which shifts the column indices the `map_*` functions rely on.
- `savedata()` documents an `.rda` output but only writes the CSV, and builds the file name from the deparsed argument expression.
- `reverse.rows()` drops a 1-column data frame to a vector and returns an `NA` row for 0-row input.
- `strip_timezone()` discards the UTC offset rather than applying it, so times with different offsets aren't comparable.
