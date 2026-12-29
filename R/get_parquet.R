#' Get Parquet content from a URL
#'
#' @details
#' This function retains its historical name for compatibility, but reads
#' Parquet data returned by the URL as raw bytes and converts it to a data frame.
#'
#' @param url A string containing a valid URL to pull the data from the data
#'  warehouse.
#'
#' @author Chantel Wetzel (via copilot)
#' @export
#' @return A data frame.
#' @seealso See all the `pull_*` functions for examples where this function is
#' used, e.g., [pull_catch()].
#'
get_parquet <- function(url) {
  ua <- httr::user_agent(
    "nwfscSurvey R package; https://github.com/pfmc-assessments/nwfscSurvey"
  )

  response <- httr::RETRY(
    "GET",
    url = url,
    config = ua,
    times = 3
  )
  httr::stop_for_status(response)

  arrow::read_parquet(
    httr::content(response, as = "raw")
  )
}
