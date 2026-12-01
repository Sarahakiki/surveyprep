#' Rake survey weights to population margins
#'
#' Iteratively adjusts weights (raking, also called iterative proportional
#' fitting) so the weighted sample matches each population margin, then
#' optionally trims extreme weights. Weights are scaled to average 1, so the
#' weighted total equals the sample size.
#'
#' @param data A data frame with one row per respondent.
#' @param margins A named list. Each name is a column in `data`; each element
#'   is a named numeric vector of target proportions for that column's levels,
#'   summing to 1.
#' @param base_weight Optional column of starting weights (for example design
#'   weights). Defaults to equal weights.
#' @param trim Length 2 numeric vector, the lowest and highest weight allowed
#'   relative to the mean weight. `NULL` skips trimming. Defaults to
#'   `c(0.3, 3)`.
#' @param max_iter Maximum raking iterations.
#'
#' @return `data` with a new `weight` column.
#' @export
#' @examples
#' clean <- sim_survey[!flag_quality(sim_survey,
#'   attention_col = "attention", attention_pass = "Strongly disagree")$qc_drop, ]
#' weighted <- rake_weights(clean, example_margins)
#' compare_margins(weighted, example_margins)
rake_weights <- function(data, margins, base_weight = NULL,
                         trim = c(0.3, 3), max_iter = 50) {
  validate_margins(data, margins)
  if (!is.null(base_weight)) {
    check_cols(data, base_weight)
    bw <- data[[base_weight]]
    if (!is.numeric(bw) || anyNA(bw) || any(bw <= 0)) {
      stop("`base_weight` must be positive numbers with no missing values.",
           call. = FALSE)
    }
  }
  n <- nrow(data)
  data$.w0 <- if (is.null(base_weight)) rep(1, n) else data[[base_weight]]

  design <- survey::svydesign(ids = ~1, weights = ~.w0, data = data)
  total <- sum(data$.w0)

  sample_margins <- lapply(names(margins), function(v) stats::as.formula(paste0("~", v)))
  pop_margins <- lapply(names(margins), function(v) {
    target <- margins[[v]]
    df <- data.frame(names(target), unname(target) * total)
    names(df) <- c(v, "Freq")
    df
  })

  raked <- survey::rake(design, sample_margins, pop_margins,
                        control = list(maxit = max_iter, epsilon = 1e-6,
                                       verbose = FALSE))

  if (!is.null(trim)) {
    w <- stats::weights(raked)
    raked <- survey::trimWeights(raked,
                                 lower = trim[1] * mean(w),
                                 upper = trim[2] * mean(w),
                                 strict = TRUE)
  }

  w <- stats::weights(raked)
  data$weight <- w / mean(w)
  data$.w0 <- NULL
  data
}

#' Weighting diagnostics
#'
#' @param weights Numeric vector of weights.
#' @return A one row data frame with the sample size, the effective sample
#'   size, the Kish design effect due to weighting, and the weight range and
#'   coefficient of variation.
#' @details The Kish design effect is `n * sum(w^2) / sum(w)^2`. The effective
#'   sample size is `n / deff`, roughly the number of unweighted respondents
#'   that would give the same precision.
#' @export
#' @examples
#' weight_diagnostics(c(0.5, 1, 1, 1.5))
weight_diagnostics <- function(weights) {
  if (!is.numeric(weights) || anyNA(weights) || any(weights <= 0)) {
    stop("`weights` must be positive numbers with no missing values.",
         call. = FALSE)
  }
  n <- length(weights)
  deff <- n * sum(weights^2) / sum(weights)^2
  data.frame(
    n = n,
    effective_n = round(n / deff, 1),
    design_effect = round(deff, 3),
    min_weight = round(min(weights), 3),
    max_weight = round(max(weights), 3),
    cv = round(stats::sd(weights) / mean(weights), 3)
  )
}

#' Compare sample, weighted and target margins
#'
#' @param data A data frame with a `weight` column, as returned by
#'   [rake_weights()].
#' @param margins The same margins list passed to [rake_weights()].
#' @param weight Name of the weight column.
#'
#' @return A data frame with one row per variable level showing the
#'   unweighted percent, weighted percent and target percent.
#' @export
compare_margins <- function(data, margins, weight = "weight") {
  check_cols(data, c(names(margins), weight))
  rows <- lapply(names(margins), function(v) {
    target <- margins[[v]]
    lv <- names(target)
    x <- as.character(data[[v]])
    w <- data[[weight]]
    data.frame(
      variable = v,
      level = lv,
      unweighted_pct = round(100 * vapply(lv, function(l) mean(x == l), numeric(1)), 1),
      weighted_pct = round(100 * vapply(lv, function(l) sum(w[x == l]) / sum(w), numeric(1)), 1),
      target_pct = round(100 * unname(target), 1),
      row.names = NULL
    )
  })
  do.call(rbind, rows)
}

validate_margins <- function(data, margins) {
  if (!is.list(margins) || is.null(names(margins)) || any(names(margins) == "")) {
    stop("`margins` must be a named list.", call. = FALSE)
  }
  check_cols(data, names(margins))
  for (v in names(margins)) {
    target <- margins[[v]]
    if (is.null(names(target))) {
      stop("Margin for `", v, "` needs level names.", call. = FALSE)
    }
    if (abs(sum(target) - 1) > 1e-6) {
      stop("Margin for `", v, "` must sum to 1 (it sums to ",
           round(sum(target), 4), ").", call. = FALSE)
    }
    if (anyNA(data[[v]])) {
      stop("`", v, "` has missing values. Impute or drop them before raking.",
           call. = FALSE)
    }
    observed <- unique(as.character(data[[v]]))
    not_in_target <- setdiff(observed, names(target))
    if (length(not_in_target) > 0) {
      stop("`", v, "` has levels with no target: ",
           paste(not_in_target, collapse = ", "), call. = FALSE)
    }
    empty <- setdiff(names(target), observed)
    if (length(empty) > 0) {
      stop("`", v, "` has no respondents in: ", paste(empty, collapse = ", "),
           ". Collapse categories before raking.", call. = FALSE)
    }
  }
  invisible(TRUE)
}
