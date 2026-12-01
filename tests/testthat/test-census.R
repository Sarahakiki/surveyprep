test_that("acs_request builds the right URL without calling the API", {
  req <- acs_request(c("B01001_002E", "B01001_026E"), year = 2023, key = "")
  expect_match(req$url, "https://api.census.gov/data/2023/acs/acs5", fixed = TRUE)
  expect_match(req$url, "B01001_002E", fixed = TRUE)
  expect_match(req$url, "for=us%3A1", fixed = TRUE)

  ca <- acs_request("B01001_001E", state = "06", key = "")
  expect_match(ca$url, "state%3A06", fixed = TRUE)
})

test_that("API responses parse into named numbers", {
  body <- rbind(
    c("NAME", "B01001_002E", "B01001_026E", "us"),
    c("United States", "160", "170", "1")
  )
  out <- surveyprep:::parse_acs(body, c(male = "B01001_002E",
                                        female = "B01001_026E"))
  expect_equal(out, c(male = 160, female = 170))
})

test_that("counts become proportions that sum to 1", {
  m <- margins_from_counts(c(a = 30, b = 10, c = 60),
                           list(Low = c("a", "b"), High = "c"))
  expect_equal(unname(m), c(0.4, 0.6))
  expect_equal(names(m), c("Low", "High"))
  expect_error(margins_from_counts(c(a = 1), list(X = "z")), "Not found")
})

test_that("empty variables are rejected", {
  expect_error(acs_request(character(0)), "non-empty")
})
