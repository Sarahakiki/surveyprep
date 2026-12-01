#' Build a Census ACS API request
#'
#' Builds (but does not send) a request to the U.S. Census Bureau's American
#' Community Survey 5-year API. Kept separate from [get_acs()] so the request
#' can be inspected and tested without a network connection.
#'
#' @param variables Character vector of ACS variable codes, for example
#'   `"B01001_002E"` (male population).
#' @param year ACS 5-year release year, for example 2023.
#' @param state Optional two digit state FIPS code, for example `"06"` for
#'   California. When `NULL`, returns national figures.
#' @param key Optional Census API key. Defaults to the `CENSUS_API_KEY`
#'   environment variable. Small numbers of requests work without a key.
#'
#' @return An [httr2::request()] object.
#' @export
#' @examples
#' req <- acs_request(c("B01001_002E", "B01001_026E"), year = 2023)
#' req$url
acs_request <- function(variables, year = 2023, state = NULL,
                        key = Sys.getenv("CENSUS_API_KEY")) {
  if (!is.character(variables) || length(variables) == 0) {
    stop("`variables` must be a non-empty character vector.", call. = FALSE)
  }
  geo <- if (is.null(state)) "us:1" else paste0("state:", state)
  req <- httr2::request("https://api.census.gov/data")
  req <- httr2::req_url_path_append(req, as.character(year), "acs", "acs5")
  req <- httr2::req_url_query(
    req,
    get = paste(c("NAME", variables), collapse = ","),
    `for` = geo
  )
  if (nzchar(key)) req <- httr2::req_url_query(req, key = key)
  httr2::req_retry(req, max_tries = 3)
}

#' Download ACS estimates
#'
#' Sends the request from [acs_request()] and returns the estimates as a named
#' numeric vector.
#'
#' @inheritParams acs_request
#' @return A named numeric vector, one value per variable code.
#' @export
#' @examples
#' \dontrun{
#' get_acs(c(total = "B01001_001E", male = "B01001_002E",
#'           female = "B01001_026E"))
#' }
get_acs <- function(variables, year = 2023, state = NULL,
                    key = Sys.getenv("CENSUS_API_KEY")) {
  req <- acs_request(unname(variables), year = year, state = state, key = key)
  resp <- httr2::req_perform(req)
  parse_acs(httr2::resp_body_json(resp, simplifyVector = TRUE), variables)
}

# The API returns a matrix whose first row is the header.
parse_acs <- function(body, variables) {
  header <- body[1, ]
  values <- body[2, ]
  codes <- unname(variables)
  out <- as.numeric(values[match(codes, header)])
  names(out) <- if (is.null(names(variables))) codes else names(variables)
  if (anyNA(out)) {
    stop("Some variables were missing from the API response.", call. = FALSE)
  }
  out
}

#' Turn population counts into raking margins
#'
#' Sums counts into the categories you weight on and rescales them to
#' proportions.
#'
#' @param counts Named numeric vector of counts, as returned by [get_acs()].
#' @param groups Named list. Each name is a category level in your survey
#'   data. Each element lists the names in `counts` that belong to it.
#'
#' @return A named numeric vector of proportions that sums to 1.
#' @export
#' @examples
#' counts <- c(male = 160, female = 170)
#' margins_from_counts(counts, list(Man = "male", Woman = "female"))
margins_from_counts <- function(counts, groups) {
  unknown <- setdiff(unlist(groups), names(counts))
  if (length(unknown) > 0) {
    stop("Not found in `counts`: ", paste(unknown, collapse = ", "),
         call. = FALSE)
  }
  totals <- vapply(groups, function(g) sum(counts[g]), numeric(1))
  totals / sum(totals)
}
