#' Weighted Percentages by Group (survey-based)
#'
#' Calculates weighted (or unweighted) percentages of a category variable `y`
#' within each level of a grouping variable `x` (and optionally within each level
#' of a stratifying variable `z`). Estimation is done with the \pkg{survey}
#' package, so the result carries design-based standard errors and confidence
#' intervals, and complex designs (strata, clusters, finite population
#' correction) are supported.
#'
#' @details
#' **What is estimated.** For every combination of `x` (and `z`), the function
#' estimates the proportion of observations falling in each level of `y`. This is
#' the same quantity as the original `weighted_count / sum * 100`, because a
#' design-based mean of an indicator variable is a ratio of weighted sums.
#'
#' **Why domain estimation.** Each group is analysed with
#' `design[rows, ]` (a *subset of the design*), not by filtering the data first.
#' Subsetting the design keeps the full sampling structure, which gives correct
#' variances for sub-populations.
#'
#' **Total rows.** If `total = TRUE`, an extra "all x" group is added (within each
#' level of `z`, if given). Its label in the `x` column is `max(x) + 1` when `x`
#' is numeric (as in the original function), and `"Total"` otherwise (`x` is then
#' returned as character).
#'
#' **Missing values.** Rows with missing values in the design columns (`weight`,
#' `strata`, `psu`, `fpc`) are always dropped with a warning, because
#' \pkg{survey} cannot use them. For `x`, `y` and `z`, `na.rm = TRUE` drops the
#' rows, while `na.rm = FALSE` keeps `NA` as its own category.
#'
#' **Single-PSU strata.** If a stratum has only one PSU, variances can be `NA`.
#' Control this with `options(survey.lonely.psu = "adjust")` (or another option
#' documented in [survey::svydesign()]).
#'
#' @param x Character. Name of the primary grouping variable, for example year.
#'   Any type is allowed (numeric, character, factor). Percentages add up to 100
#'   within each level of `x` (and `z`).
#' @param y Character. Name of the category variable whose distribution is
#'   estimated, for example an answer category.
#' @param z Character, optional. Name of a third variable. Percentages are then
#'   calculated separately within each level of `z`. Default `NULL`.
#' @param weight Character, optional. Name of the (non-negative, numeric) weight
#'   column. If `NULL`, all observations get weight 1. Default `NULL`.
#' @param d A `data.frame`, `tibble` or `data.table`. Default is `NULL`.
#' @param strata Character, optional. Name of the stratification variable of the
#'   sampling design. Default `NULL`.
#' @param psu Character, optional. Name of the primary sampling unit (cluster)
#'   variable. Default `NULL` (each row is its own PSU).
#' @param fpc Character, optional. Name of the finite population correction
#'   variable. Default `NULL`.
#' @param nest Logical. Passed to [survey::svydesign()]. Set to `TRUE` if PSU ids
#'   are re-used across strata. Default `FALSE`.
#' @param na.rm Logical. Drop rows with `NA` in `x`, `y` or `z`? Default `TRUE`.
#' @param digits Integer. Decimal places for percentage, `se`, `ci_low` and
#'   `ci_high`. Default 1.
#' @param total Logical. Add the "all x" rows? Default `TRUE`.
#' @param ci_level Numeric in (0, 1). Confidence level. Default 0.95.
#' @param ci_method Character. `"logit"` (default) gives intervals that stay inside
#'   0-100% and behave well for small or large proportions; `"wald"` gives
#'   symmetric intervals (`p +/- t * se`, truncated to 0-100%).
#' @param keep_zero Logical. Keep rows where a `y` level has no observations in the
#'   group (0%)? Default `FALSE`, which matches the original function.
#'
#' @return A `data.table` with the columns:
#' \itemize{
#'   \item the grouping variables `x`, `y` (and `z` if given), under their own names
#'   \item `count`: unweighted number of observations
#'   \item `weighted_count`: sum of weights (only if `weight` is given)
#'   \item `sum`: weighted denominator of the group (all `y` levels together)
#'   \item `percentage`: estimated percentage of `y` within the group
#'   \item `se`: design-based standard error, in percentage points
#'   \item `ci_low`, `ci_high`: confidence limits, in percent
#' }
#' Rows are ordered by `z`, then `x` (total last), then `y`.
#'
#' @examples
#' \dontrun{
#' library(data.table)
#' set.seed(123)
#' dt <- data.table(
#'   year    = sample(2020:2022, 300, replace = TRUE),
#'   answer  = sample(c("A", "B", "C"), 300, replace = TRUE),
#'   sex     = sample(c("M", "F"), 300, replace = TRUE),
#'   w       = runif(300, 0.5, 2),
#'   stratum = sample(1:3, 300, replace = TRUE)
#' )
#'
#' # Weighted percentages of `answer` within each year
#' calc_percentage("year", "answer", weight = "w", d = dt)
#'
#' # Within year and sex, with a stratified design and 90% intervals
#' calc_percentage("year", "answer", z = "sex", weight = "w",
#'                  strata = "stratum", ci_level = 0.90, d = dt)
#'
#' # Unweighted
#' calc_percentage("year", "answer", d = dt)
#' }
#'
#' @export
#' @importFrom data.table as.data.table
calc_percentage <- function(x, y, z = NULL, weight = NULL, d = NULL,
                             strata = NULL, psu = NULL, fpc = NULL, nest = FALSE,
                             na.rm = TRUE, digits = 1, total = TRUE,
                             ci_level = 0.95, ci_method = c("logit", "wald"),
                             keep_zero = FALSE) {

  ci_method <- match.arg(ci_method)

  # 1. Fail early with clear messages -------------------------------------
  check_percent_inputs(d, x, y, z, weight, strata, psu, fpc, digits, ci_level)

  # 2. Clean data and add internal columns (.wt, .y_code, .y_f) ------------
  dat <- prepare_percent_data(d, x, y, z, weight, strata, psu, fpc, na.rm)

  # 3. Map each grouping variable to integer codes. All later row selections
  #    use these codes, which avoids comparing numbers, factors and NA directly.
  x_lv <- index_levels(dat[[x]], na.rm)
  y_lv <- index_levels(dat[[y]], na.rm)
  z_lv <- if (is.null(z)) NULL else index_levels(dat[[z]], na.rm)
  n_y  <- length(y_lv$values)

  dat$.y_code <- y_lv$codes
  # svymean() on a factor returns one proportion per level, in level order
  dat$.y_f <- factor(y_lv$codes, levels = seq_len(n_y))

  # 4. Build the survey design once, and reuse it for every group ----------
  design <- build_survey_design(dat, strata, psu, fpc, nest)
  # Degrees of freedom of the whole design (#PSU - #strata), used for t-based
  # intervals. Taken from the full design, not the subset, as svyby() does.
  ci_df <- survey::degf(design)

  # 5. Define the groups: every z level x (every x level + optional total) -
  x_out   <- if (total) append_total_label(x_lv$values) else x_lv$values
  n_x_out <- length(x_out)
  z_ids   <- if (is.null(z)) 1L else seq_along(z_lv$values)
  grid    <- expand.grid(xi = seq_len(n_x_out), zi = z_ids)  # x varies fastest

  pieces <- lapply(seq_len(nrow(grid)), function(i) {
    xi <- grid$xi[i]
    zi <- grid$zi[i]
    idx <- rep(TRUE, nrow(dat))
    # An index beyond the real x levels is the "Total" group: no x filter
    if (xi <= length(x_lv$values)) idx <- idx & x_lv$codes == xi
    if (!is.null(z))               idx <- idx & z_lv$codes == zi
    if (!any(idx)) return(NULL)  # combination does not exist in the data

    piece <- summarise_one_group(design, idx, n_y, ci_level, ci_method, ci_df)
    piece$.x_id <- xi
    piece$.z_id <- zi
    piece
  })
  res <- do.call(rbind, pieces)

  if (!keep_zero) res <- res[res$count > 0, , drop = FALSE]

  # 6. Assemble the output with the original variable names ----------------
  out <- data.frame(row.names = seq_len(nrow(res)))
  out[[x]] <- x_out[res$.x_id]
  out[[y]] <- y_lv$values[res$.y_id]
  if (!is.null(z)) out[[z]] <- z_lv$values[res$.z_id]
  out$count <- res$count
  if (!is.null(weight)) out$weighted_count <- res$weighted_count
  out$sum        <- res$sum
  out$percentage <- round(res$p * 100, digits)
  out$se         <- round(res$se * 100, digits)
  out$ci_low     <- round(res$ci_low * 100, digits)
  out$ci_high    <- round(res$ci_high * 100, digits)

  data.table::as.data.table(out)
}


# Helpers ------------------------------------------------------------------
# Each helper does one job and can be tested on its own.

#' Validate inputs of [calc_percentage()]
#'
#' Stops with an informative message if something is wrong. Returns `TRUE`
#' invisibly otherwise.
#'
#' @inheritParams calc_percentage
#' @return `invisible(TRUE)`
#' @keywords internal
#' @noRd
check_percent_inputs <- function(d, x, y, z, weight, strata, psu, fpc,
                                 digits, ci_level) {
  if (!is.data.frame(d)) stop("`d` must be a data.frame, tibble or data.table.")

  # Every variable argument must be a single column name (or NULL if optional)
  is_name <- function(v) is.character(v) && length(v) == 1 && !is.na(v)
  if (!is_name(x) || !is_name(y)) stop("`x` and `y` must be single column names.")
  optional <- list(z = z, weight = weight, strata = strata, psu = psu, fpc = fpc)
  for (nm in names(optional)) {
    v <- optional[[nm]]
    if (!is.null(v) && !is_name(v)) {
      stop("`", nm, "` must be NULL or a single column name.")
    }
  }

  # All named columns must exist
  cols    <- c(x, y, z, weight, strata, psu, fpc)
  missing <- setdiff(cols, names(d))
  if (length(missing) > 0) {
    stop("Column(s) not found in data: ", paste(missing, collapse = ", "))
  }

  # The output has columns count/sum/..., so these names would clash
  if (anyDuplicated(c(x, y, z))) stop("`x`, `y` and `z` must be different columns.")
  reserved <- c("count", "weighted_count", "sum", "percentage", "se",
                "ci_low", "ci_high")
  if (any(c(x, y, z) %in% reserved)) {
    stop("`x`, `y` and `z` cannot be named: ", paste(reserved, collapse = ", "))
  }

  # survey needs numeric, non-negative weights
  if (!is.null(weight)) {
    if (!is.numeric(d[[weight]])) {
      stop(weight, " must be numeric, but is: ", paste(class(d[[weight]]), collapse = " "))
    }
    if (any(d[[weight]] < 0, na.rm = TRUE)) stop(weight, " contains negative weights.")
  }

  if (!is.numeric(digits) || length(digits) != 1 || digits < 0) {
    stop("`digits` must be a single non-negative number.")
  }
  if (!is.numeric(ci_level) || length(ci_level) != 1 || ci_level <= 0 || ci_level >= 1) {
    stop("`ci_level` must be a single number between 0 and 1.")
  }
  invisible(TRUE)
}


#' Prepare the analysis data
#'
#' Keeps only the needed columns, adds the internal weight column `.wt`
#' (1 when no weight is given), and removes rows that cannot be analysed.
#'
#' @inheritParams calc_percentage
#' @return A plain `data.frame`.
#' @keywords internal
#' @noRd
prepare_percent_data <- function(d, x, y, z, weight, strata, psu, fpc, na.rm) {
  group_cols  <- c(x, y, z)
  design_cols <- c(weight, strata, psu, fpc)

  # as.data.frame() makes data.table/tibble behave the same way below
  dat <- as.data.frame(d)[, unique(c(group_cols, design_cols)), drop = FALSE]
  # An internal copy, so a user column can never collide with our names
  dat$.wt <- if (is.null(weight)) 1 else dat[[weight]]

  # survey::svydesign() fails on missing design information, so drop those rows
  if (length(design_cols) > 0) {
    bad <- !stats::complete.cases(dat[, c(design_cols, ".wt"), drop = FALSE])
    if (any(bad)) {
      warning(sum(bad), " row(s) with missing weight/strata/psu/fpc were dropped.",
              call. = FALSE)
      dat <- dat[!bad, , drop = FALSE]
    }
  }

  # Missing group values: drop (na.rm = TRUE) or keep as their own category
  if (na.rm) dat <- dat[stats::complete.cases(dat[, group_cols, drop = FALSE]), , drop = FALSE]

  if (nrow(dat) == 0) stop("No rows left to analyse after removing missing values.")
  rownames(dat) <- NULL
  dat
}


#' Map a vector to sorted unique values and integer codes
#'
#' `codes[i]` is the position of `v[i]` in `values`. `NA` gets its own (last)
#' value when `na.rm = FALSE` and `v` contains `NA`.
#'
#' @param v A vector.
#' @param na.rm Logical. Drop `NA` from `values`?
#' @return A list with `values` (sorted unique values) and `codes` (integer).
#' @keywords internal
#' @noRd
index_levels <- function(v, na.rm) {
  values <- sort(unique(v), na.last = if (na.rm) NA else TRUE)
  # match() also matches NA to NA, so no special NA code is needed
  list(values = values, codes = match(v, values))
}


#' Add a "Total" label after the real x values
#'
#' Numeric `x`: `max + 1` (never collides with real values, as in the original
#' function). Anything else: the text `"Total"` (a suffix is added if that text
#' already occurs), and the values become character.
#'
#' @param values Sorted unique values of `x`.
#' @return A vector of `length(values) + 1`; the last element is the total label.
#' @keywords internal
#' @noRd
append_total_label <- function(values) {
  if (is.numeric(values)) {
    top  <- suppressWarnings(max(values, na.rm = TRUE))
    if (!is.finite(top)) top <- 0
    step <- if (is.integer(values)) 1L else 1
    return(c(values, top + step))
  }
  chars <- as.character(values)
  label <- "Total"
  while (label %in% chars) label <- paste0(label, "*")
  c(chars, label)
}


#' Build the survey design object
#'
#' @param dat Output of `prepare_percent_data()` (must contain `.wt`).
#' @inheritParams calc_percentage
#' @return A `survey.design` object.
#' @keywords internal
#' @noRd
build_survey_design <- function(dat, strata, psu, fpc, nest) {
  # Backticks let column names with spaces or special characters work
  as_formula <- function(v) stats::reformulate(paste0("`", v, "`"))

  survey::svydesign(
    ids     = if (is.null(psu))    ~1   else as_formula(psu),
    strata  = if (is.null(strata)) NULL else as_formula(strata),
    fpc     = if (is.null(fpc))    NULL else as_formula(fpc),
    weights = ~.wt,
    data    = dat,
    nest    = nest
  )
}


#' Unweighted and weighted counts per y level
#'
#' @param codes Integer codes of `y` (values in `1..k`).
#' @param w Numeric weights, same length as `codes`.
#' @param k Number of `y` levels.
#' @return A list with `count` and `weighted_count`, each of length `k`
#'   (zero for levels not present).
#' @keywords internal
#' @noRd
count_by_level <- function(codes, w, k) {
  list(
    count          = tabulate(codes, nbins = k),
    weighted_count = vapply(seq_len(k), function(i) sum(w[codes == i]), numeric(1))
  )
}


#' Confidence interval for proportions
#'
#' @param p Proportions (0-1).
#' @param se Standard errors of `p`.
#' @param level Confidence level.
#' @param df Degrees of freedom. If not finite or not positive, the normal
#'   distribution is used instead of t.
#' @param method `"logit"` or `"wald"`.
#' @return A list with `low` and `high`. For `"logit"`, the limits are `NA` when
#'   `p` is exactly 0 or 1, because the logit scale is undefined there.
#' @keywords internal
#' @noRd
proportion_ci <- function(p, se, level, df, method = c("logit", "wald")) {
  method <- match.arg(method)
  tail   <- 1 - (1 - level) / 2
  crit   <- if (is.finite(df) && df > 0) stats::qt(tail, df) else stats::qnorm(tail)

  if (method == "wald") {
    # Truncate to the valid range of a proportion
    return(list(low  = pmax(0, p - crit * se),
                high = pmin(1, p + crit * se)))
  }

  # Logit: build the interval on the log-odds scale (delta method) and
  # transform back, so it can never leave 0-1
  low <- high <- rep(NA_real_, length(p))
  ok  <- !is.na(p) & !is.na(se) & p > 0 & p < 1
  se_logit  <- se[ok] / (p[ok] * (1 - p[ok]))
  centre    <- stats::qlogis(p[ok])
  low[ok]   <- stats::plogis(centre - crit * se_logit)
  high[ok]  <- stats::plogis(centre + crit * se_logit)
  list(low = low, high = high)
}


#' Design-based proportions of y within one (sub)design
#'
#' @param design A `survey.design`, normally already subset to one group. It must
#'   contain the factor `.y_f`.
#' @param ci_level,ci_method,ci_df See [proportion_ci()].
#' @return A data.frame with `p`, `se`, `ci_low`, `ci_high`, one row per y level.
#' @keywords internal
#' @noRd
estimate_proportions <- function(design, ci_level, ci_method, ci_df) {
  # For a factor, svymean() returns one proportion per level (all levels,
  # also those with no observations, which get 0)
  est <- survey::svymean(~.y_f, design)
  p   <- as.numeric(stats::coef(est))
  se  <- as.numeric(survey::SE(est))
  ci  <- proportion_ci(p, se, ci_level, ci_df, ci_method)
  data.frame(p = p, se = se, ci_low = ci$low, ci_high = ci$high)
}


#' Counts and estimates for one group
#'
#' @param design The full `survey.design`.
#' @param idx Logical vector (one element per row in the design data) marking the
#'   rows of the group.
#' @param k Number of `y` levels.
#' @inheritParams estimate_proportions
#' @return A data.frame with one row per y level: `.y_id`, `count`,
#'   `weighted_count`, `sum`, `p`, `se`, `ci_low`, `ci_high`.
#' @keywords internal
#' @noRd
summarise_one_group <- function(design, idx, k, ci_level, ci_method, ci_df) {
  vars   <- design$variables  # full data, read before the design is subset
  counts <- count_by_level(vars$.y_code[idx], vars$.wt[idx], k)

  # Subset the DESIGN (not the data) so variances reflect the full sampling plan
  est <- estimate_proportions(design[idx, ], ci_level, ci_method, ci_df)

  data.frame(
    .y_id          = seq_len(k),
    count          = counts$count,
    weighted_count = counts$weighted_count,
    sum            = sum(vars$.wt[idx]),  # denominator of the percentages
    est
  )
}
