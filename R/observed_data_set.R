#_______________________________________________________________________________
#----                     observed_data_set class                           ----
#_______________________________________________________________________________

#'
#' Observed data set class, i.e. all the observed data layers of an arm.
#'
#' @export
setClass(
  "observed_data_set",
  representation(),
  contains = "pmx_list",
  prototype = prototype(type = "observed_data")
)

#_______________________________________________________________________________
#----                               add                                     ----
#_______________________________________________________________________________

setMethod("add", signature = c("observed_data_set", "observed_data"), definition = function(object, x) {
  if (object %>% contains(x)) {
    stop(sprintf(
      "Observed data with cmt='%s' and dvid=%s is already present. %s",
      x@cmt,
      x@dvid,
      "Each pair (cmt, dvid) must be unique within an arm: merge the records or use a different dvid."
    ))
  }
  return(callNextMethod(object, x))
})

#_______________________________________________________________________________
#----                                  show                                 ----
#_______________________________________________________________________________

setMethod("show", signature = c("observed_data_set"), definition = function(object) {
  descriptions <- object@list %>% purrr::map_chr(~ describe_observed_data(.x))
  cat(paste0("-> ", descriptions, collapse = "\n"))
})

#_______________________________________________________________________________
#----                            export helpers                             ----
#_______________________________________________________________________________

#' Check if the given dataset contains at least one observed data layer.
#'
#' @param dataset Campsis dataset
#' @return logical value TRUE/FALSE
#' @keywords internal
#'
has_observed_data <- function(dataset) {
  return(dataset@arms@list %>% purrr::map_lgl(~ length(.x@protocol@observed_data) > 0) %>% any())
}

#' Remove all observed data layers from the given dataset.
#'
#' @param dataset Campsis dataset
#' @return updated dataset
#' @keywords internal
#'
remove_observed_data <- function(dataset) {
  dataset@arms@list <- dataset@arms@list %>%
    purrr::map(.f = function(arm) {
      arm@protocol@observed_data <- new("observed_data_set")
      return(arm)
    })
  return(dataset)
}

#' Get a hint for the user when no observations are found in a dataset which contains
#' observed data.
#'
#' @param dataset Campsis dataset
#' @return a character string, empty if the dataset does not contain any observed data
#' @keywords internal
#'
get_observed_data_hint <- function(dataset) {
  if (!has_observed_data(dataset)) {
    return("")
  }
  return(" Observed data is ignored in simulations: please add Observations() to define the sampling times.")
}

#' Check that the observed data layers can be exported. An error is thrown if:
#' - an arm contains both observations and observed data
#' - two observed data layers of an arm refer to the same compartment and endpoint
#'
#' @param dataset Campsis dataset
#' @param model Campsis model, used to detect different names of a same compartment, can be NULL
#' @return the given dataset, invisibly
#' @keywords internal
#'
check_observed_data_export <- function(dataset, model = NULL) {
  compartment_mapping <- NULL
  if (!is.null(model)) {
    compartment_mapping <- get_compartment_mapping(model@compartments)
  }

  for (arm in dataset@arms@list) {
    observed_data <- arm@protocol@observed_data
    if (length(observed_data) == 0) {
      next
    }
    arm_name <- if (is.na(arm@label)) paste("Arm", arm@id) else sprintf("Arm %s ('%s')", arm@id, arm@label)

    if (length(arm@protocol@observations) > 0) {
      stop(
        arm_name,
        " contains both observations and observed data, which can't be exported together. ",
        "Please keep Observations() (simulation) and ObservedData() (estimation) in separate arms, ",
        "or overlay the observed data on the simulation results in a post-processing step.",
        call. = FALSE
      )
    }

    cmt <- observed_data@list %>% purrr::map_chr(~ .x@cmt) %>% recodeCompartments(compartment_mapping)
    dvid <- observed_data@list %>% purrr::map_int(~ .x@dvid)
    duplicates <- duplicated(data.frame(cmt = cmt, dvid = dvid))
    if (any(duplicates)) {
      stop(
        arm_name,
        " contains several observed data layers with the same pair (cmt, dvid): ",
        paste0(sprintf("(%s, %s)", cmt[duplicates], dvid[duplicates]), collapse = ", "),
        ". Please merge their records or use a different dvid.",
        call. = FALSE
      )
    }
  }
  return(invisible(dataset))
}

#' Sort the exported table of an arm containing observed data.
#'
#' @param table current table
#' @return table sorted by ID, TIME, EVID (descending), CMT and DVID
#' @importFrom dplyr arrange desc
#' @keywords internal
#'
sort_observed_data_table <- function(table) {
  return(table %>% dplyr::arrange(.data$ID, .data$TIME, dplyr::desc(.data$EVID), .data$CMT, .data$DVID))
}

#' Assign the covariate values to all the rows of an arm containing observed data.
#'
#' In simulations, the initial value of a time-varying covariate is carried by the first
#' row of each subject because this row is always at time 0. This assumption does not hold
#' for observed data. Therefore, values are assigned explicitly: the initial value applies
#' until the first change, and a change applies to all rows from that time on.
#'
#' @param table current table, sorted, including the EVID=2 rows of the time-varying covariates
#' @param covariates initial value of all covariates, 1 row per subject, column ID included
#' @param time_varying_names names of the time-varying covariates
#' @return updated table
#' @importFrom dplyr across all_of coalesce group_by mutate ungroup
#' @importFrom tidyr fill
#' @keywords internal
#'
assign_observed_data_covariates <- function(table, covariates, time_varying_names) {
  initial_values <- covariates[match(table$ID, covariates$ID), ]
  changes <- table %>%
    dplyr::mutate(dplyr::across(
      dplyr::all_of(time_varying_names),
      ~ ifelse(.data$EVID == 2, .x, as.numeric(NA))
    )) %>%
    dplyr::group_by(dplyr::across("ID")) %>%
    tidyr::fill(dplyr::all_of(time_varying_names), .direction = "down") %>%
    dplyr::ungroup()

  for (name in setdiff(colnames(covariates), "ID")) {
    if (name %in% time_varying_names) {
      table[[name]] <- dplyr::coalesce(changes[[name]], initial_values[[name]])
    } else {
      table[[name]] <- initial_values[[name]]
    }
  }
  return(table)
}

#' Finalise the columns related to the observed data in the exported table.
#' Nothing is done if the dataset does not contain any observed data.
#'
#' Columns DV, CENS and LIMIT are always present if the dataset contains observed data.
#' Column DVID is present if at least one observed data layer has a dvid.
#'
#' @param table exported table, all arms included
#' @param dataset Campsis dataset
#' @return updated table
#' @importFrom dplyr any_of coalesce mutate relocate
#' @keywords internal
#'
finalise_observed_data_columns <- function(table, dataset) {
  if (!has_observed_data(dataset)) {
    return(table)
  }
  # At this stage, CENS is NA for all rows which do not come from observed data.
  # Observations from the other arms do not have any DV, they must be flagged as missing.
  table <- table %>%
    dplyr::mutate(
      MDV = ifelse(.data$EVID == 0 & is.na(.data$CENS), 1L, .data$MDV),
      CENS = dplyr::coalesce(.data$CENS, 0L)
    )

  dvids <- dataset@arms@list %>%
    purrr::map(~ purrr::map_int(.x@protocol@observed_data@list, ~ .x@dvid)) %>%
    unlist()
  if (all(is.na(dvids))) {
    table <- table %>% dplyr::select(-dplyr::any_of("DVID"))
  }
  return(table %>% dplyr::relocate(dplyr::any_of(c("DV", "DVID", "CENS", "LIMIT")), .after = "MDV"))
}
