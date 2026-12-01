#' Flag low quality survey responses
#'
#' Adds one logical column per quality check, a count of failed checks, and a
#' recommended drop flag. Each check runs only when its inputs are supplied.
#'
#' * **Speeders** finished faster than `speed_ratio` times the median duration.
#' * **Straightliners** gave the identical answer to every item in a grid
#'   (`grid_cols`, at least 3 items, all answered).
#' * **Failed attention** did not give `attention_pass` on `attention_col`.
#'   A missing answer counts as a failure.
#'
#' @param data A data frame with one row per respondent.
#' @param duration_col Name of the column holding completion time (any unit).
#' @param grid_cols Character vector of grid item columns for the
#'   straightlining check.
#' @param attention_col Name of the attention check column.
#' @param attention_pass The value that counts as passing the attention check.
#' @param speed_ratio Respondents faster than `speed_ratio * median(duration)`
#'   are flagged. Defaults to 0.3.
#' @param drop_threshold Respondents failing at least this many checks get
#'   `qc_drop = TRUE`. Defaults to 1.
#'
#' @return `data` with added columns `qc_speeder`, `qc_straightliner`,
#'   `qc_failed_attention` (when the check ran), `qc_flag_count` and `qc_drop`.
#' @export
#' @examples
#' flagged <- flag_quality(
#'   sim_survey,
#'   duration_col = "duration_sec",
#'   grid_cols = c("trust_1", "trust_2", "trust_3", "trust_4", "trust_5"),
#'   attention_col = "attention",
#'   attention_pass = "Strongly disagree"
#' )
#' qc_summary(flagged)
flag_quality <- function(data,
                         duration_col = NULL,
                         grid_cols = NULL,
                         attention_col = NULL,
                         attention_pass = NULL,
                         speed_ratio = 0.3,
                         drop_threshold = 1) {
  stopifnot(is.data.frame(data))
  check_cols(data, c(duration_col, grid_cols, attention_col))
  flag_names <- character(0)

  if (!is.null(duration_col)) {
    dur <- data[[duration_col]]
    if (!is.numeric(dur)) stop("`duration_col` must be numeric.", call. = FALSE)
    cutoff <- speed_ratio * stats::median(dur, na.rm = TRUE)
    data$qc_speeder <- !is.na(dur) & dur < cutoff
    flag_names <- c(flag_names, "qc_speeder")
  }

  if (!is.null(grid_cols)) {
    if (length(grid_cols) < 3) {
      stop("Straightlining needs at least 3 `grid_cols`.", call. = FALSE)
    }
    grid <- as.matrix(data[grid_cols])
    complete <- stats::complete.cases(grid)
    same <- apply(grid, 1, function(row) length(unique(row)) == 1)
    data$qc_straightliner <- complete & same
    flag_names <- c(flag_names, "qc_straightliner")
  }

  if (!is.null(attention_col)) {
    if (is.null(attention_pass)) {
      stop("Supply `attention_pass` with `attention_col`.", call. = FALSE)
    }
    ans <- as.character(data[[attention_col]])
    data$qc_failed_attention <- is.na(ans) | ans != as.character(attention_pass)
    flag_names <- c(flag_names, "qc_failed_attention")
  }

  if (length(flag_names) == 0) {
    stop("Supply at least one check: duration, grid or attention.", call. = FALSE)
  }

  data$qc_flag_count <- rowSums(as.matrix(data[flag_names]))
  data$qc_drop <- data$qc_flag_count >= drop_threshold
  data
}

#' Summarize quality flags
#'
#' @param data Output of [flag_quality()].
#' @return A data frame with the count and percent of respondents caught by
#'   each check, plus the overall drop rate.
#' @export
qc_summary <- function(data) {
  flags <- intersect(
    c("qc_speeder", "qc_straightliner", "qc_failed_attention", "qc_drop"),
    names(data)
  )
  if (length(flags) == 0) {
    stop("No qc_ columns found. Run flag_quality() first.", call. = FALSE)
  }
  n <- nrow(data)
  counts <- vapply(flags, function(f) sum(data[[f]], na.rm = TRUE), numeric(1))
  data.frame(
    check = sub("^qc_", "", flags),
    n_flagged = as.integer(counts),
    pct_flagged = round(100 * counts / n, 1),
    row.names = NULL
  )
}

check_cols <- function(data, cols) {
  missing <- setdiff(cols, names(data))
  if (length(missing) > 0) {
    stop("Column(s) not found in data: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  invisible(TRUE)
}
