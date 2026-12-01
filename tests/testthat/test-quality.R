toy <- data.frame(
  dur = c(600, 620, 100, 580, 610),
  q1 = c(1, 2, 3, 4, NA),
  q2 = c(2, 2, 3, 4, NA),
  q3 = c(3, 2, 3, 5, NA),
  att = c("pass", "pass", "fail", NA, "pass")
)

test_that("speeders are flagged against the median", {
  out <- flag_quality(toy, duration_col = "dur")
  expect_equal(out$qc_speeder, c(FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("straightliners need identical, complete answers", {
  out <- flag_quality(toy, grid_cols = c("q1", "q2", "q3"))
  expect_equal(out$qc_straightliner, c(FALSE, TRUE, TRUE, FALSE, FALSE))
})

test_that("missing attention answers count as failures", {
  out <- flag_quality(toy, attention_col = "att", attention_pass = "pass")
  expect_equal(out$qc_failed_attention, c(FALSE, FALSE, TRUE, TRUE, FALSE))
})

test_that("flag counts and drop threshold combine checks", {
  out <- flag_quality(toy, duration_col = "dur", grid_cols = c("q1", "q2", "q3"),
                      attention_col = "att", attention_pass = "pass",
                      drop_threshold = 2)
  expect_equal(out$qc_flag_count, c(0, 1, 3, 1, 0))
  expect_equal(out$qc_drop, c(FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("bad inputs give clear errors", {
  expect_error(flag_quality(toy), "at least one check")
  expect_error(flag_quality(toy, duration_col = "nope"), "not found")
  expect_error(flag_quality(toy, grid_cols = c("q1", "q2")), "at least 3")
  expect_error(flag_quality(toy, attention_col = "att"), "attention_pass")
})

test_that("qc_summary reports percents", {
  out <- qc_summary(flag_quality(toy, duration_col = "dur"))
  expect_equal(out$n_flagged[out$check == "speeder"], 1L)
  expect_equal(out$pct_flagged[out$check == "speeder"], 20)
})

test_that("sim_survey has the planted low quality respondents", {
  out <- flag_quality(sim_survey, duration_col = "duration_sec",
                      grid_cols = paste0("trust_", 1:5),
                      attention_col = "attention",
                      attention_pass = "Strongly disagree")
  expect_gte(sum(out$qc_straightliner), 60)
  expect_gte(sum(out$qc_speeder), 50)
})
