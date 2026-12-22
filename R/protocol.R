#_______________________________________________________________________________
#----                         protocol class                                ----
#_______________________________________________________________________________

#'
#' Protocol class.
#'
#' @slot treatment treatment
#' @slot observations observations, i.e. sampling times for the simulation
#' @slot observed_data observed data, i.e. empirical observation records
#' @export
setClass(
  "protocol",
  representation(
    treatment = "treatment",
    observations = "observations_set",
    observed_data = "observed_data_set"
  ),
  prototype = prototype(
    treatment = new("treatment"),
    observations = new("observations_set"),
    observed_data = new("observed_data_set")
  )
)

#_______________________________________________________________________________
#----                              add                                      ----
#_______________________________________________________________________________

setMethod("add", signature = c("protocol", "treatment_entry"), definition = function(object, x) {
  return(object@treatment %>% add(x))
})

setMethod("add", signature = c("protocol", "observations"), definition = function(object, x) {
  return(object@observations %>% add(x))
})

#_______________________________________________________________________________
#----                                  show                                 ----
#_______________________________________________________________________________

setMethod("show", signature = c("protocol"), definition = function(object) {
  cat("Protocol:")
  cat("\n")

  doseTimes <- get_times(object@treatment)
  object@observations@list <- object@observations@list %>%
    purrr::map(.f = function(x) {
      if (is(x@rep, "dosing_schedule")) {
        x@rep <- RepeatAtSchedule(doseTimes)
      }
      return(x)
    })
  show(object@treatment)
  has_observed_data <- length(object@observed_data) > 0
  if (length(object@observations) > 0 || !has_observed_data) {
    show(object@observations)
    if (has_observed_data) {
      cat("\n")
    }
  }
  if (has_observed_data) {
    show(object@observed_data)
  }
})
