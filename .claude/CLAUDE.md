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
- Full check: build and check in a scratch directory, not the repo: `R CMD build <repo>` then `R CMD check --no-manual uxrdataweaving_0.1.0.tar.gz`. It currently passes with one NOTE, about the `data_set.*` globals. Building needs pandoc (installed with Homebrew) for the vignettes.
- Documentation site: `Rscript -e 'pkgdown::build_site(preview = FALSE)'` builds into `docs/`, which is gitignored. The site has no `url` set yet, so `pkgdown::check_pkgdown()` fails; `build_site()` still works.
- Reinstall the package after changes (`R CMD INSTALL .`); vignettes and the ADAS notebook use the installed copy.

Tests use testthat edition 3 and live in `tests/testthat/`, one file per `R/` file.

This file lives in `.claude/` rather than the repo root because pkgdown publishes every top-level `.md` file.

## Documentation

Docs are written for UX researchers who know some R but not this package. Every exported function's roxygen block has: a Title Case title that names the research task; a description saying what research problem it solves; each `@param` with its type and default; a `@return` stating the shape returned; `@details` for rules, errors and side effects (printed summaries, messages); one `@family` tag (survey data, card sorting, data cleaning, file input/output, time, palette, console helpers); and a runnable example on small made-up data. Examples that write files write under `tempdir()` instead of using `\dontrun{}`; only interactive or working-directory-writing examples (`userwait`, `fcat`, `fcatln`) use `\dontrun{}`. Package-level docs are in `R/uxrdataweaving-package.R` (`?uxrdataweaving`), `README.md`, the two vignettes in `vignettes/`, and the reference grouping in `_pkgdown.yml`; a new exported function needs adding to `_pkgdown.yml` and the overview.

## How the package is put together

- **roxygen2 owns `NAMESPACE` and `man/`.** Never edit them by hand: edit the `#'` blocks in `R/*.r` and regenerate. Markdown is on (`Roxygen: list(markdown = TRUE)`), so backticks render as code. A function is public only if its roxygen block has `@export`. Every package used via `@importFrom`/`@import` must also be listed under `Imports:` in `DESCRIPTION`.
- **`scripts/loadlib.r` is not part of the package** (it is in `.Rbuildignore`). It holds the `loadlib.*()` helpers that `library()` groups of packages into an analysis session; analyses `source()` it. Don't move it back into `R/`: package code must not attach packages.
- **Palettes and tanglegrams:** `R/palette-utils.R` holds `get_palette()` and the `plot_*_palettes()` helpers (combined with patchwork); `R/tanglegram.R` holds `tangle_and_save()`, which writes a PDF because tanglegrams can't be saved from an R Markdown chunk. `Sandbox.Rmd` is a scratch notebook, excluded from the build.
- **Return-type rule: same shape in, same shape out.** A data frame stays a data frame, a matrix a matrix, a table a table, a vector a vector, and data frame columns keep their own types (work column by column with `lapply`, never `apply()`, which turns a data frame into a space-padded character matrix). Counts come back as a single number for a vector and a named numeric vector for 2-D input. Times are `POSIXct`; palettes are plain character vectors. Tests in `tests/testthat/` pin these shapes.
- **One definition of blank:** `NA`, `""` or a whitespace-only string, implemented by `is_blank()` in `R/r-utils.r` and used by `replace.blanks`, `countvalues` and the `map_*` functions.
- **Data-shape conventions:** most functions take a data frame and refer to columns by numeric index ranges (`map_colrange`, `map_delim`). The `map_*` functions require codes to be whole numbers in `targetmin..targetmin + targetrange - 1`. `map_*` and `countvalues*` accept the literal strings `"rank"`, `"blanks"` and `"nonblanks"` as mode switches in place of a value.
- **`compute_similarity_matrix` matches cards by `card_number`**, so card numbers can be any IDs (numeric, character or factor). Rows and columns follow `cards_table` order, and the pair counts come from `crossprod` of a group-by-card incidence matrix.
- **Non-exported global state:** `R/dataio.r` has a `data_set.*` family that keeps a list of table names in global variables (`<<-`) and bulk-exports them with `savedata()`.
- **Code style:** a mix of `=` and `<-` assignment, two-space indentation, dotted names for exported helpers (`replace.blanks`, `countvalues.matrix`). Dotted names like `countvalues.matrix` look like S3 methods to R but are called directly, not dispatched.

## Callers outside this repo

`../ADAS Cluster Analysis/` is old analysis code kept for reference. Read it to understand how these functions were used, but don't edit it unless asked. Its notebook loads the **installed** package with `library(uxrdataweaving)` and sources `../uxrdataweaving/scripts/loadlib.r`, so reinstall after changing the package (`R CMD INSTALL` on a built tarball). Its raw data file (`5_Data/Quant Data/RawData.xlsx`) is missing, so it can't be run end to end.

## Known broken or unfinished code

These are still wrong in the source; don't assume they work:

- `importdata()` ignores `replaceblanks`. `openxlsx::read.xlsx` drops empty columns by default, which shifts the column indices the `map_*` functions rely on.
- `savedata()` documents an `.rda` output but only writes the CSV, and builds the file name from the deparsed argument expression.
- `strip_timezone()` discards the UTC offset rather than applying it, so times with different offsets aren't comparable.
