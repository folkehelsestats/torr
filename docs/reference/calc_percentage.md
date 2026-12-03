# Weighted Percentages by Group (survey-based)

Calculates weighted (or unweighted) percentages of a category variable
`y` within each level of a grouping variable `x` (and optionally within
each level of a stratifying variable `z`). Estimation is done with the
survey package, so the result carries design-based standard errors and
confidence intervals, and complex designs (strata, clusters, finite
population correction) are supported.

## Usage

``` r
calc_percentage(
  x,
  y,
  z = NULL,
  weight = NULL,
  d = NULL,
  strata = NULL,
  psu = NULL,
  fpc = NULL,
  nest = FALSE,
  na.rm = TRUE,
  digits = 1,
  total = TRUE,
  ci_level = 0.95,
  ci_method = c("logit", "wald"),
  keep_zero = FALSE
)
```

## Arguments

- x:

  Character. Name of the primary grouping variable, for example year.
  Any type is allowed (numeric, character, factor). Percentages add up
  to 100 within each level of `x` (and `z`).

- y:

  Character. Name of the category variable whose distribution is
  estimated, for example an answer category.

- z:

  Character, optional. Name of a third variable. Percentages are then
  calculated separately within each level of `z`. Default `NULL`.

- weight:

  Character, optional. Name of the (non-negative, numeric) weight
  column. If `NULL`, all observations get weight 1. Default `NULL`.

- d:

  A `data.frame`, `tibble` or `data.table`. Default is `NULL`.

- strata:

  Character, optional. Name of the stratification variable of the
  sampling design. Default `NULL`.

- psu:

  Character, optional. Name of the primary sampling unit (cluster)
  variable. Default `NULL` (each row is its own PSU).

- fpc:

  Character, optional. Name of the finite population correction
  variable. Default `NULL`.

- nest:

  Logical. Passed to
  [`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html).
  Set to `TRUE` if PSU ids are re-used across strata. Default `FALSE`.

- na.rm:

  Logical. Drop rows with `NA` in `x`, `y` or `z`? Default `TRUE`.

- digits:

  Integer. Decimal places for percentage, `se`, `ci_low` and `ci_high`.
  Default 1.

- total:

  Logical. Add the "all x" rows? Default `TRUE`.

- ci_level:

  Numeric in (0, 1). Confidence level. Default 0.95.

- ci_method:

  Character. `"logit"` (default) gives intervals that stay inside 0-100%
  and behave well for small or large proportions; `"wald"` gives
  symmetric intervals (`p +/- t * se`, truncated to 0-100%).

- keep_zero:

  Logical. Keep rows where a `y` level has no observations in the group
  (0%)? Default `FALSE`, which matches the original function.

## Value

A `data.table` with the columns:

- the grouping variables `x`, `y` (and `z` if given), under their own
  names

- `count`: unweighted number of observations

- `weighted_count`: sum of weights (only if `weight` is given)

- `sum`: weighted denominator of the group (all `y` levels together)

- `percentage`: estimated percentage of `y` within the group

- `se`: design-based standard error, in percentage points

- `ci_low`, `ci_high`: confidence limits, in percent

Rows are ordered by `z`, then `x` (total last), then `y`.

## Details

**What is estimated.** For every combination of `x` (and `z`), the
function estimates the proportion of observations falling in each level
of `y`. This is the same quantity as the original
`weighted_count / sum * 100`, because a design-based mean of an
indicator variable is a ratio of weighted sums.

**Why domain estimation.** Each group is analysed with `design[rows, ]`
(a *subset of the design*), not by filtering the data first. Subsetting
the design keeps the full sampling structure, which gives correct
variances for sub-populations.

**Total rows.** If `total = TRUE`, an extra "all x" group is added
(within each level of `z`, if given). Its label in the `x` column is
`max(x) + 1` when `x` is numeric (as in the original function), and
`"Total"` otherwise (`x` is then returned as character).

**Missing values.** Rows with missing values in the design columns
(`weight`, `strata`, `psu`, `fpc`) are always dropped with a warning,
because survey cannot use them. For `x`, `y` and `z`, `na.rm = TRUE`
drops the rows, while `na.rm = FALSE` keeps `NA` as its own category.

**Single-PSU strata.** If a stratum has only one PSU, variances can be
`NA`. Control this with `options(survey.lonely.psu = "adjust")` (or
another option documented in
[`survey::svydesign()`](https://rdrr.io/pkg/survey/man/svydesign.html)).

## Examples

``` r
if (FALSE) { # \dontrun{
library(data.table)
set.seed(123)
dt <- data.table(
  year    = sample(2020:2022, 300, replace = TRUE),
  answer  = sample(c("A", "B", "C"), 300, replace = TRUE),
  sex     = sample(c("M", "F"), 300, replace = TRUE),
  w       = runif(300, 0.5, 2),
  stratum = sample(1:3, 300, replace = TRUE)
)

# Weighted percentages of `answer` within each year
calc_percentage("year", "answer", weight = "w", d = dt)

# Within year and sex, with a stratified design and 90% intervals
calc_percentage("year", "answer", z = "sex", weight = "w",
                 strata = "stratum", ci_level = 0.90, d = dt)

# Unweighted
calc_percentage("year", "answer", d = dt)
} # }
```
