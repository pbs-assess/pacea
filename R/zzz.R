##' Package environment for storing session-level state
##'
##' Internal environment used to track whether startup messages have been shown
##' in the current session.
##'
##' @keywords internal
.pacea_env <- new.env()

##' Pacea package startup hook
##'
##' Runs automatically when the package is loaded (via \code{library(pacea)} or
##' \code{load_all()}). Handles timezone configuration for users in the
##' "British Columbia Standard Time" timezone.
##'
##' R does not recognise the newer "British Columbia Standard Time" timezone
##' designation on Windows systems. This hook automatically sets the timezone
##' to "America/Vancouver" for affected users to prevent warnings. The message is only
##' shown once per session.
##'
##' @param libname The library directory where the package is installed
##' @param pkgname The name of the package being loaded
##'
##' @keywords internal
.onLoad <- function(libname, pkgname){
  if(Sys.timezone() == "British Columbia Standard Time"){
    Sys.setenv(TZ = "America/Vancouver")
    if(!isTRUE(.pacea_env$tz_message_shown)){
      packageStartupMessage("Timezone automatically set to America/Vancouver for British Columbia Standard Time, see https://github.com/pbs-assess/pacea/issues/107 . Note that Sys.time() may still be one hour off, depending on if America/Vancouver has been updated for you.")
      .pacea_env$tz_message_shown <- TRUE
    }
  }

  ns <- asNamespace(pkgname)
  makeActiveBinding(
    "pmfc_major_4B",
    function() get("pmfc_major_1", envir = ns),
    env = ns
  )
}
