# Builds the sim_survey example data. R runs this file when the package is
# installed, so the data are reproducible from the seed below.
sim_survey <- local({
  set.seed(2026)
  n <- 1000

  sim_survey <- data.frame(
    id = seq_len(n),
    age_group = sample(c("18-34", "35-54", "55+"), n, replace = TRUE,
                       prob = c(0.18, 0.34, 0.48)),
    gender = sample(c("Man", "Woman"), n, replace = TRUE, prob = c(0.44, 0.56)),
    education = sample(c("HS or less", "Some college", "BA+"), n, replace = TRUE,
                       prob = c(0.20, 0.28, 0.52)),
    duration_sec = round(stats::rlnorm(n, meanlog = log(600), sdlog = 0.35))
  )

  # Trust grid: correlated answers driven by a latent score
  latent <- stats::rnorm(n)
  for (i in 1:5) {
    sim_survey[[paste0("trust_", i)]] <-
      pmin(5, pmax(1, round(3 + latent + stats::rnorm(n, sd = 0.8))))
  }

  # Attention check: most pass
  sim_survey$attention <- ifelse(stats::runif(n) < 0.93, "Strongly disagree",
                                 sample(c("Agree", "Neutral", "Strongly agree"),
                                        n, replace = TRUE))

  # Low effort respondents: fast, straightline, often fail attention
  bad <- sample(n, 60)
  sim_survey$duration_sec[bad] <- round(stats::runif(60, 60, 150))
  straight_value <- sample(1:5, 60, replace = TRUE)
  for (i in 1:5) sim_survey[[paste0("trust_", i)]][bad] <- straight_value
  sim_survey$attention[bad[1:35]] <- "Agree"
  sim_survey
})
