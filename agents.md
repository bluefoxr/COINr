# COINr — Agent Guidelines

COINr is an R package for building, analysing, and visualising composite
indicators and scoreboards (static `ggplot2` plots only; interactive
plots live in `iCOINr`).

## Commands

- Run full test suite: `Rscript -e "devtools::test()"`
- Run a single test file:
  `Rscript -e "testthat::test_file('tests/testthat/test-NAME.R')"`
- Regenerate docs & `NAMESPACE`: `Rscript -e "devtools::document()"`
- Full package check (only when asked or before CRAN/release prep):
  `Rscript -e "devtools::check()"`

## Architecture & Core Constraints

- Keep core functions in base R with lean dependencies. Do not add
  tidyverse imports (`dplyr`, `tidyr`, `purrr`, etc.) to core code or
  `DESCRIPTION` without explicit approval.
- Do not modify the `purse` S3 `data.frame` structure (`Time` and `coin`
  columns) or `coin$Log` top-level conventions without proposing a plan
  first.
- Static plots only (`ggplot2::` prefixing,
  [`rlang::.data`](https://rlang.r-lib.org/reference/dot-data.html),
  `theme_minimal()`,
  `theme(text = ggplot2::element_text(family = "sans"))`). Do not add
  interactive plotting packages (`plotly`, `shiny`, etc.).
- Avoid editing `man/` or `NAMESPACE` directly—edit roxygen2 comments in
  `R/` and run `devtools::document()`.
- Leave breathing space in code, for more complex code lines and steps
  include explanatory comments.

## Conventions

- Naming: `PascalCase` for construction verbs/S3 methods (`Normalise`,
  `Treat`, `Impute`, `Aggregate`, `Regen`, `Screen`, `Denominate`,
  `Custom`), `snake_case` for helpers and analysis functions
  (`get_dset`, `remove_elements`, `get_eff_weights`).
- Use `seq_along(x)` / `seq_len(nrow(df))` instead of `1:length(x)` /
  `1:nrow(df)`, explicit `TRUE`/`FALSE` (never `T`/`F`), and
  `drop = FALSE` when subsetting single data frame columns.
- Validate inputs early using existing helpers (`check_coin_input()`,
  `check_purse()`, `check_dset()`) or
  [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) with clear,
  domain-specific error messages.
- In `*.purse()` global operations, keep `coin$Log$can_regen <- FALSE`
  and reset the barrier marker with `<- NULL` before reassigning it so
  repeat global steps move it to the end of `coin$Log`.

## Testing & Workflow

- Use `testthat` 3e. Put new or updated unit tests in `tests/testthat/`.
- After code edits, run the relevant test file or
  `Rscript -e "devtools::test()"` and report any failures or warnings.
- Before large multi-file refactors
  (e.g. [`Regen.purse()`](https://bluefoxr.github.io/COINr/reference/Regen.purse.md),
  purse-level `Log`, merging fork features), explore and present a plan
  first—do not edit files until approved.
- If stuck or requirements are ambiguous, ask a brief clarifying
  question instead of making speculative changes.
