##' Safely get pacea data, skipping test if network unavailable
##'
##' This helper wraps get_pacea_data() and gracefully skips the current test
##' if network issues occur (e.g., HTTP 403, timeouts). Useful for CI environments
##' where data endpoints may be temporarily unavailable.
##'
##' @param data_name Character string of data to retrieve
##' @param ... Additional arguments passed to get_pacea_data()
##'
##' @return Data object from get_pacea_data()
##'
##' @author GitHub Copilot
##'
##' @keywords internal
##'
##' @examples
##' \dontrun{
##'   test_that("download works", {
##'     data <- safe_get_pacea_data("test_data_01", force = TRUE)
##'     expect_length(data, 100)
##'   })
##' }
safe_get_pacea_data <- function(data_name, ...){
  result <- tryCatch(
    get_pacea_data(data_name, ...),
    error = function(e){
      # Skip test if we hit network errors (403, timeout, etc.)
      if(grepl("403|Forbidden|timeout|TIMEOUT", e$message, ignore.case = TRUE)){
        skip(paste("Skipping test: network unavailable -", e$message))
      }
      # Re-throw other errors
      stop(e)
    }
  )
  result
}
