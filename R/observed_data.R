#_______________________________________________________________________________
#----                     observed_data class                               ----
#_______________________________________________________________________________

#' Get the columns accepted in the records of an observed data layer.
#'
#' @param required return the mandatory columns only, logical value
#' @return character vector
#' @keywords internal
#'
get_observed_record_columns <- function(required = FALSE) {
  if (required) {
    return(c("time", "dv"))
  }
  return(c("time", "dv", "mdv", "cens", "lloq", "comment"))
}

#' Get the censoring codes (column CENS) corresponding to the censoring statuses
#' accepted in the records of an observed data layer.
#'
#' @return named integer vector
#' @keywords internal
#'
get_censoring_codes <- function() {
  return(c(below_lloq = 1L, above_uloq = -1L))
}

check_observed_records <- function(records) {
  if (nrow(records) == 0) {
    return("records is empty. Should contain at least 1 record.")
  }
  columns <- colnames(records)
  required <- get_observed_record_columns(required = TRUE)
  missing_columns <- setdiff(required, columns)
  if (length(missing_columns) > 0) {
    return(paste0("Mandatory column(s) missing in records: ", paste0(missing_columns, collapse = ", ")))
  }
  unknown_columns <- setdiff(columns, get_observed_record_columns())
  if (length(unknown_columns) > 0) {
    return(paste0(
      "Unknown column(s) in records: ",
      paste0(unknown_columns, collapse = ", "),
      ". Accepted columns are: ",
      paste0(get_observed_record_columns(), collapse = ", ")
    ))
  }

  errors <- character()
  if (!is.numeric(records$time) || any(!is.finite(records$time))) {
    errors <- c(errors, "Column 'time' in records must be numeric, without missing or infinite values")
  }
  if (!(is.numeric(records$dv) || all(is.na(records$dv))) || any(is.infinite(records$dv))) {
    errors <- c(errors, "Column 'dv' in records must be numeric (use NA when missing) and cannot be infinite")
  }
  if ("mdv" %in% columns && !all(records$mdv %in% c(0, 1, NA))) {
    errors <- c(errors, "Column 'mdv' in records must be 0 or 1")
  }
  if ("cens" %in% columns && !all(records$cens %in% c(names(get_censoring_codes()), NA))) {
    errors <- c(
      errors,
      "Column 'cens' in records must be 'below_lloq' or 'above_uloq' (use NA or omit it when not censored)"
    )
  }
  if ("lloq" %in% columns) {
    lloq <- records$lloq
    if (!(is.numeric(lloq) || all(is.na(lloq))) || any(is.infinite(lloq)) || any(lloq < 0, na.rm = TRUE)) {
      errors <- c(errors, "Column 'lloq' in records must be numeric, positive or zero")
    }
  }
  if ("comment" %in% columns && !(is.character(records$comment) || all(is.na(records$comment)))) {
    errors <- c(errors, "Column 'comment' in records must be character")
  }
  return(errors)
}

check_observed_data <- function(object) {
  errors <- expect_one_for_all(object, c("cmt", "dvid", "time_unit", "dv_unit", "lloq"))
  if (length(errors) > 0) {
    return(errors)
  }
  if (is.na(object@cmt) || !nzchar(trimws(object@cmt))) {
    errors <- c(errors, "cmt must be a non-empty character string")
  }
  if (!is.na(object@dvid) && object@dvid < 1) {
    errors <- c(errors, "dvid must be an integer higher than or equal to 1")
  }
  if (!(object@time_unit %in% get_available_time_units())) {
    errors <- c(
      errors,
      paste0("time_unit must be one of: ", paste0(get_available_time_units(), collapse = ", "))
    )
  }
  if (!is.na(object@lloq) && (object@lloq < 0 || is.infinite(object@lloq))) {
    errors <- c(errors, "lloq must be numeric, positive or zero")
  }
  return(c(errors, check_observed_records(object@records)))
}

#'
#' Observed data class.
#'
#' Empirical observation records for a single compartment and, optionally, a single
#' endpoint. This layer is exported for estimation or diagnostic purposes. It is never
#' used as a sampling grid by [simulate()], see [Observations()] instead.
#'
#' @slot cmt target model compartment name or identifier (column CMT), character
#' @slot dvid endpoint identifier (column DVID), integer, NA if not specified
#' @slot time_unit unit of the record times, character ('hour' by default)
#' @slot dv_unit unit of the observed values, character, for information only, NA if not specified
#' @slot lloq default lower limit of quantification, numeric, NA if not specified
#' @slot records data frame with 1 row per record and columns time, dv, mdv, cens,
#'  lloq and comment. See [ObservedData()] for their description.
#' @export
setClass(
  "observed_data",
  representation(
    cmt = "character",
    dvid = "integer",
    time_unit = "character",
    dv_unit = "character",
    lloq = "numeric",
    records = "data.frame"
  ),
  contains = "pmx_element",
  prototype = prototype(
    cmt = as.character(NA),
    dvid = as.integer(NA),
    time_unit = "hour",
    dv_unit = as.character(NA),
    lloq = as.numeric(NA),
    records = data.frame()
  ),
  validity = check_observed_data
)

#'
#' Create an observed data layer, i.e. empirical observation records (e.g. for
#' estimation, VPC overlays or diagnostics) for a single compartment and, optionally,
#' a single endpoint.
#'
#' Several layers can be added to the same arm to describe several endpoints or
#' compartments, as long as each pair (cmt, dvid) is unique.
#'
#' When the dataset is exported, each record gives one row (EVID=0) per subject of the arm.
#' An arm may contain either observations (see [Observations()]) or observed data, not both.
#' This layer is ignored by [simulate()].
#'
#' @param cmt target model compartment name or identifier, exported as CMT
#' @param records observed records, either a data frame or a list of records (1 named
#'  list per record), at least 1 record. The following columns are accepted:
#'  \itemize{
#'   \item time: sampling time, expressed in 'time_unit', numeric, mandatory
#'   \item dv: observed value, numeric, mandatory. Use NA (or NULL in a list) when missing or
#'    when censored without a numeric value.
#'   \item mdv: missing dependent variable flag, 0 or 1. If omitted or NA, it is derived
#'    at export: 1 if 'dv' is NA, 0 otherwise.
#'   \item cens: censoring status, either 'below_lloq' (exported as CENS=1) or 'above_uloq'
#'    (exported as CENS=-1). Omit it or use NA when not censored (exported as CENS=0).
#'   \item lloq: lower limit of quantification of this record, takes precedence over argument 'lloq'
#'   \item comment: free text, not exported
#'  }
#' @param dvid endpoint identifier, exported as DVID, integer higher than or equal to 1. Optional.
#' @param time_unit unit of the record times, 'hour' by default,
#'  see [get_available_time_units()]
#' @param dv_unit unit of the observed values, for information only. Optional.
#' @param lloq default lower limit of quantification, exported as LIMIT. Optional.
#' @return an observed data layer
#' @export
ObservedData <- function(cmt, records, dvid = NULL, time_unit = "hour", dv_unit = NULL, lloq = NULL) {
  if (is.null(dvid) || all(is.na(dvid))) {
    dvid <- NA
  } else {
    expect_single_integer_value(dvid, "dvid")
  }
  if (is.null(lloq) || all(is.na(lloq))) {
    lloq <- NA
  } else {
    expect_single_numeric_value(lloq, "lloq")
  }
  if (is.null(dv_unit)) {
    dv_unit <- NA
  }
  return(new(
    "observed_data",
    cmt = as.character(cmt),
    dvid = as.integer(dvid),
    time_unit = time_unit,
    dv_unit = as.character(dv_unit),
    lloq = as.numeric(lloq),
    records = standardise_observed_records(records)
  ))
}

#' Convert a list of observed records to a tibble.
#'
#' @param records list of records, each record being a named list
#' @return a tibble, 1 row per record
#' @importFrom purrr iwalk map
#' @importFrom tibble as_tibble
#' @keywords internal
#'
observed_records_to_tibble <- function(records) {
  required <- get_observed_record_columns(required = TRUE)
  purrr::iwalk(unname(records), .f = function(record, index) {
    if (is.null(names(record))) {
      stop("records must be a data frame or a list of records (1 named list per record)", call. = FALSE)
    }
    missing_fields <- setdiff(required, names(record))
    if (length(missing_fields) > 0) {
      stop(sprintf("Record %i: missing field(s): %s", index, paste0(missing_fields, collapse = ", ")), call. = FALSE)
    }
    if (any(lengths(record) > 1)) {
      stop(sprintf("Record %i: all fields must be single values", index), call. = FALSE)
    }
  })

  columns <- unique(unlist(purrr::map(records, names)))
  values <- columns %>%
    purrr::map(.f = function(column) {
      # Fields that are omitted or NULL are missing values
      unlist(purrr::map(unname(records), ~ if (length(.x[[column]]) == 0) NA else .x[[column]]))
    })
  return(tibble::as_tibble(stats::setNames(values, columns)))
}

#' Standardise observed records. The returned tibble contains all the optional
#' columns, with the expected types. Values that can't be converted without any loss
#' are left untouched, they are rejected afterwards by the validity method.
#'
#' @param records data frame or list of records
#' @return a tibble
#' @importFrom assertthat assert_that
#' @importFrom tibble as_tibble
#' @keywords internal
#'
standardise_observed_records <- function(records) {
  assertthat::assert_that(
    is.list(records),
    msg = "records must be a data frame or a list of records (1 named list per record)"
  )
  if (is.data.frame(records)) {
    records <- tibble::as_tibble(records)
  } else {
    records <- observed_records_to_tibble(records)
  }

  # Leave invalid records untouched
  if (nrow(records) == 0 || !all(get_observed_record_columns(required = TRUE) %in% colnames(records))) {
    return(records)
  }

  columns <- get_observed_record_columns()
  for (column in columns) {
    values <- records[[column]]
    if (is.null(values)) {
      values <- rep(NA, nrow(records))
    }
    if (is.factor(values)) {
      values <- as.character(values)
    }
    if (column %in% c("cens", "comment")) {
      if (all(is.na(values))) {
        values <- as.character(values)
      }
    } else if (column == "mdv") {
      if (all(values %in% c(0, 1, NA))) {
        values <- as.integer(values)
      }
    } else if (is.numeric(values) || all(is.na(values))) {
      values <- as.numeric(values)
    }
    records[[column]] <- values
  }
  return(records[, c(columns, setdiff(colnames(records), columns))])
}

setMethod("get_name", signature = c("observed_data"), definition = function(x) {
  return(paste0("OBSERVED_DATA [", "CMT=", x@cmt, ", DVID=", x@dvid, "]"))
})

#_______________________________________________________________________________
#----                             get_times                                 ----
#_______________________________________________________________________________

#' @param time_unit unit of the returned times, only for an [ObservedData()] layer.
#'  By default, times are returned in the unit of the layer.
#' @rdname get_times
setMethod("get_times", signature = c("observed_data"), definition = function(object, time_unit = NULL) {
  times <- object@records$time
  if (!is.null(time_unit)) {
    times <- convert_time(times, from = object@time_unit, to = time_unit)
  }
  return(base::sort(unique(times)))
})

#_______________________________________________________________________________
#----                           load_from_json                                ----
#_______________________________________________________________________________

setMethod("load_from_json", signature = c("observed_data", "json_element"), definition = function(object, json) {
  args <- json@data
  args$type <- NULL
  return(do.call(ObservedData, args))
})

#_______________________________________________________________________________
#----                             sample                                    ----
#_______________________________________________________________________________

#' @rdname sample
setMethod("sample", signature = c("observed_data", "integer"), definition = function(object, n, ...) {
  args <- list(...)
  config <- process_extra_arg(args, name = "config", mandatory = TRUE, default = DatasetConfig())
  ids <- process_extra_arg(args, name = "ids", mandatory = TRUE, default = seq_len(n))
  arm_id <- process_extra_arg(args, name = "armID", mandatory = TRUE, default = as.integer(0))

  # Optional columns may be missing if the constructor was not used
  records <- standardise_observed_records(object@records)
  times <- convert_time(records$time, from = object@time_unit, to = config@time_unit_dataset)
  mdv <- ifelse(is.na(records$mdv), as.integer(is.na(records$dv)), records$mdv)
  cens <- ifelse(is.na(records$cens), 0L, get_censoring_codes()[records$cens])
  limit <- ifelse(is.na(records$lloq), object@lloq, records$lloq)

  return(tibble::tibble(
    ID = rep(ids, each = nrow(records)),
    ARM = as.integer(arm_id),
    TIME = rep(times, n),
    EVID = as.integer(0),
    MDV = rep(as.integer(mdv), n),
    AMT = as.numeric(NA),
    CMT = object@cmt,
    RATE = as.numeric(0),
    DOSENO = as.integer(NA),
    INFUSION_TYPE = as.integer(NA),
    EVENT_RELATED = as.integer(FALSE),
    DV = rep(records$dv, n),
    DVID = object@dvid,
    CENS = rep(as.integer(cens), n),
    LIMIT = rep(as.numeric(limit), n)
  ))
})

#_______________________________________________________________________________
#----                                  show                                 ----
#_______________________________________________________________________________

#' Get a short description of the given observed data layer.
#'
#' @param object observed data layer
#' @return a single character string
#' @keywords internal
#'
describe_observed_data <- function(object) {
  dvid <- if (is.na(object@dvid)) "" else paste0(", DVID=", object@dvid)
  n <- nrow(object@records)
  return(paste0("Observed data (CMT=", object@cmt, dvid, "): ", n, ifelse(n == 1, " record", " records")))
}

setMethod("show", signature = c("observed_data"), definition = function(object) {
  cat(describe_observed_data(object))
  cat("\n")
  cat(paste0("Time unit: ", object@time_unit))
  if (!is.na(object@dv_unit)) {
    cat(paste0(", DV unit: ", object@dv_unit))
  }
  if (!is.na(object@lloq)) {
    cat(paste0(", LLOQ: ", object@lloq))
  }
  cat("\n")
  print(object@records)
})
