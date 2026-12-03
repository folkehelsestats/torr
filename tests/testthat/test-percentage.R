# Tests for calc_percentage() and its helpers.

make_data <- function() {
  set.seed(1)
  data.frame(
    year = sample(2020:2022, 200, replace = TRUE),
    ans  = sample(c("A", "B", "C"), 200, replace = TRUE),
    sex  = sample(c("M", "F"), 200, replace = TRUE),
    w    = runif(200, 0.5, 2)
  )
}

test_that("index_levels maps values to codes and handles NA", {
  lv <- index_levels(c("b", "a", NA, "b"), na.rm = TRUE)
  expect_equal(lv$values, c("a", "b"))
  lv <- index_levels(c("b", "a", NA, "b"), na.rm = FALSE)
  expect_equal(lv$values, c("a", "b", NA))
  expect_equal(lv$codes, c(2L, 1L, 3L, 2L))
})

test_that("append_total_label never collides with existing values", {
  expect_equal(append_total_label(c(1, 2, 3)), c(1, 2, 3, 4))
  expect_identical(append_total_label(c(1L, 5L)), c(1L, 5L, 6L))
  expect_equal(append_total_label(c("a", "Total")), c("a", "Total", "Total*"))
})

test_that("count_by_level returns zeros for empty levels", {
  res <- count_by_level(c(1L, 1L, 3L), c(1, 2, 5), k = 3)
  expect_equal(res$count, c(2, 0, 1))
  expect_equal(res$weighted_count, c(3, 0, 5))
})

test_that("proportion_ci stays inside 0-1 and is NA at the boundary (logit)", {
  ci <- proportion_ci(c(0, 0.02, 0.5, 1), c(0, 0.02, 0.05, 0), 0.95, Inf, "logit")
  expect_true(all(is.na(ci$low[c(1, 4)])))
  expect_true(all(ci$low[2:3] > 0 & ci$high[2:3] < 1))
  w <- proportion_ci(0.02, 0.05, 0.95, Inf, "wald")
  expect_equal(w$low, 0)  # truncated
})

test_that("check_percent_inputs gives clear errors", {
  d <- make_data()
  expect_error(check_percent_inputs(d, "nope", "ans", NULL, NULL, NULL, NULL, NULL, 1, 0.95),
               "not found")
  expect_error(check_percent_inputs(d, "year", "ans", NULL, "ans", NULL, NULL, NULL, 1, 0.95),
               "must be numeric")
  expect_error(check_percent_inputs(d, "year", "year", NULL, NULL, NULL, NULL, NULL, 1, 0.95),
               "different")
})

test_that("percentages equal weighted shares and add up to 100", {
  d <- make_data()
  res <- calc_percentage("year", "ans", weight = "w", d = d, digits = 10)
  expect_equal(res$percentage, res$weighted_count / res$sum * 100)
  sums <- tapply(res$percentage, res$year, sum)
  expect_equal(as.numeric(sums), rep(100, length(sums)))
})

test_that("total row equals the pooled estimate", {
  d <- make_data()
  res <- calc_percentage("year", "ans", weight = "w", d = d, digits = 10)
  tot <- res[res$year == 2023, ]            # numeric x: max + 1
  expected <- tapply(d$w, d$ans, sum) / sum(d$w) * 100
  expect_equal(tot$percentage, as.numeric(expected))
})

test_that("standard errors match survey::svymean for a domain", {
  d <- make_data()
  res <- calc_percentage("year", "ans", weight = "w", d = d, digits = 10)
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  s   <- survey::svymean(~ans, subset(des, year == 2020))
  expect_equal(res[res$year == 2020, ]$se, as.numeric(survey::SE(s)) * 100)
})

test_that("z gives separate percentages within each z level", {
  d <- make_data()
  res <- calc_percentage("year", "ans", z = "sex", weight = "w", d = d, digits = 10)
  sums <- tapply(res$percentage, list(res$year, res$sex), sum)
  expect_true(all(abs(sums - 100) < 1e-8))
})

test_that("NA handling follows na.rm", {
  d <- make_data(); d$ans[1:5] <- NA
  expect_false(anyNA(calc_percentage("year", "ans", d = d)$ans))
  expect_true(anyNA(calc_percentage("year", "ans", d = d, na.rm = FALSE)$ans))
})
