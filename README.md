# uxrdataweaving

Data tools for UX research in R. `uxrdataweaving` handles the data-wrangling
steps that come up again and again when analysing research data:

- spreading **multi-select and ranking survey answers** into one column per option, and counting them
- turning **card sort** results into a similarity matrix, a clustered dendrogram, and side-by-side comparisons of participant groups
- **cleaning** blank cells and recoding values without changing a table's shape
- **reading and saving** CSV and Excel files with consistent names
- parsing exported **dates and times**
- choosing **colour palettes** for charts

Functions take and return ordinary data frames, matrices and vectors, so they
fit into any R workflow, including the tidyverse.

## Installation

Install from GitHub with the `remotes` package:

```r
# install.packages("remotes")
remotes::install_github("arvindvenkataramani/uxrdataweaving", build_vignettes = TRUE)
```

Building the vignettes needs [pandoc](https://pandoc.org/installing.html);
leave out `build_vignettes = TRUE` if you don't have it.

## A quick example: card sort to dendrogram

```r
library(uxrdataweaving)

cards <- data.frame(card_number = 1:4,
                    card_label  = c("Billing", "Invoices", "Profile", "Password"))

# one row per card placed by a participant
sorts <- data.frame(participant    = rep(c("P1", "P2", "P3"), each = 4),
                    card_number    = rep(1:4, 3),
                    category_label = c("Money", "Money", "Me", "Me",
                                       "Pay", "Pay", "Account", "Account",
                                       "Admin", "Admin", "Admin", "Security"))

sim <- compute_similarity_matrix(cards, sorts)       # times each pair was grouped together
clusters <- hclust(as.dist(1 - sim / 3), method = "average")
plot_dendrogram(clusters, nclusters = 2, data_name = "a tiny card sort")
```

## What's inside

| Task | Functions |
|---|---|
| Survey data | `map_delim()` (codes listed in one cell, such as `"1,3,5"`), `map_colrange()` (choices spread over several columns), `countvalues()` |
| Card sorting | `compute_similarity_matrix()`, `plot_dendrogram()`, `tangle_and_save()` |
| Cleaning tables | `replace.blanks()`, `replace.values()`, `reverse.rows()` |
| Files | `importdata()` (CSV or Excel), `savedata()` |
| Times and dates | `compose_time()`, `strip_timezone()`, `column.replace.str2time()`, `calc_speed()` |
| Colour palettes | `get_palette()`, `plot_all_nice_palettes()`, `plot_palette()` |
| Console helpers | `fcat()`, `fcatln()`, `userwait()` |

`?uxrdataweaving` gives the same overview inside R, and every function has a
help page with a runnable example.

## Guides

Two vignettes walk through complete analyses:

- **Analysing a card sort**: from raw results to a similarity matrix, clusters, a dendrogram, and a comparison of two participant groups.
  `vignette("card-sorting", package = "uxrdataweaving")`
- **Multi-select and ranking survey questions**: spreading answers into one column per option, counting them, and charting the result.
  `vignette("survey-data", package = "uxrdataweaving")`

## Conventions

- **Same shape in, same shape out.** A data frame comes back as a data frame, a matrix as a matrix, a vector as a vector, and data frame columns keep their types.
- **Blank** means `NA`, an empty string, or a string of only whitespace, everywhere in the package.
- Functions that work through many rows print a one-line summary when they finish. `countvalues()` reports what it is counting as a message, which `suppressMessages()` silences.

## Session helpers

`scripts/loadlib.r` in this repository (not part of the installed package)
has `loadlib.*()` functions that attach groups of commonly used packages for
an analysis session: data input/output, data transformation, graphics,
dendrograms, networks and statistical graphs. Source it from an analysis
script:

```r
source("path/to/uxrdataweaving/scripts/loadlib.r")
loadlib.graphics()
```

## License

GPL (>= 3)
