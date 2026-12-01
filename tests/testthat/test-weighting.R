test_that("raking hits every margin when trimming is off", {
  out <- rake_weights(sim_survey, example_margins, trim = NULL)
  cmp <- compare_margins(out, example_margins)
  expect_lt(max(abs(cmp$weighted_pct - cmp$target_pct)), 0.15)
  expect_equal(mean(out$weight), 1)
})

test_that("trimming keeps weights inside the bounds", {
  out <- rake_weights(sim_survey, example_margins, trim = c(0.5, 2))
  expect_gte(min(out$weight), 0.5 - 1e-6)
  expect_lte(max(out$weight), 2 + 1e-6)
})

test_that("raking moves the sample toward the targets", {
  out <- rake_weights(sim_survey, example_margins)
  cmp <- compare_margins(out, example_margins)
  before <- mean(abs(cmp$unweighted_pct - cmp$target_pct))
  after <- mean(abs(cmp$weighted_pct - cmp$target_pct))
  expect_lt(after, before)
})

test_that("margin problems are caught before raking", {
  bad_sum <- list(gender = c(Man = 0.5, Woman = 0.6))
  expect_error(rake_weights(sim_survey, bad_sum), "sum to 1")

  missing_level <- list(gender = c(Man = 1))
  expect_error(rake_weights(sim_survey, missing_level), "no target")

  empty_level <- list(gender = c(Man = 0.4, Woman = 0.4, Other = 0.2))
  expect_error(rake_weights(sim_survey, empty_level), "no respondents")

  expect_error(rake_weights(sim_survey, list(c(a = 1))), "named list")
})

test_that("weight diagnostics match the Kish formula", {
  d <- weight_diagnostics(c(1, 1, 1, 1))
  expect_equal(d$design_effect, 1)
  expect_equal(d$effective_n, 4)

  d2 <- weight_diagnostics(c(0.5, 1.5))
  expect_equal(d2$design_effect, 2 * (0.25 + 2.25) / 4)
  expect_error(weight_diagnostics(c(1, -1)), "positive")
})

test_that("bad base weights give clear errors", {
  d <- sim_survey
  d$bw <- 1
  d$bw[1] <- NA
  expect_error(rake_weights(d, example_margins, base_weight = "bw"), "positive")
  d$bw[1] <- 0
  expect_error(rake_weights(d, example_margins, base_weight = "bw"), "positive")
  expect_error(rake_weights(d, example_margins, base_weight = "bw_typo"), "not found")
})

test_that("valid base weights are used as the starting point", {
  d <- sim_survey
  d$bw <- 2
  same <- rake_weights(d, example_margins, base_weight = "bw", trim = NULL)
  plain <- rake_weights(sim_survey, example_margins, trim = NULL)
  expect_equal(same$weight, plain$weight, tolerance = 1e-6)
})
