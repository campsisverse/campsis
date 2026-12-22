library(testthat)

context("Test the observed data layer")

test_folder <- file.path(getwd(), test_path())
source(file.path(test_folder, "test-utils.R"))

observed_columns <- c("DV", "DVID", "CENS", "LIMIT")

# PK (CMT=1) and PD (CMT=2) data, a single dose at time 0
get_pk_pd_arm <- function(subjects = 1) {
  return(
    Arm(subjects = subjects) %>%
      add(Bolus(time = 0, amount = 1000, compartment = 1)) %>%
      add(ObservedData(cmt = "2", dvid = 2, records = data.frame(time = c(12, 24), dv = c(80, 60)))) %>%
      add(ObservedData(cmt = "1", dvid = 1, records = data.frame(time = c(24, 12, 0), dv = c(5, 10, 0))))
  )
}

#_______________________________________________________________________________
#----                       observations without dv                         ----
#_______________________________________________________________________________

test_that("Slot dv does not exist anymore in observations", {
  observations <- Observations(times = c(0, 1, 2), compartment = "CENTRAL")
  expect_false("dv" %in% slotNames("observations"))
  expect_true(validObject(observations))
  expect_error(new("observations", times = TimeVector(c(0, 1)), dv = c(1, 2)), regexp = "dv")

  table <- observations %>% sample(n = 2L, doseTimes = 0)
  expect_equal(table$TIME, c(0, 1, 2, 0, 1, 2))
  expect_false("DV" %in% colnames(table))
})

test_that("Standard exports do not contain any column related to the observed data", {
  dataset <- Dataset(2) %>%
    add(Bolus(time = 0, amount = 1000, compartment = 1)) %>%
    add(Observations(times = c(0, 12, 24), compartment = 1)) %>%
    add(TimeVaryingCovariate("WT", data.frame(TIME = c(0, 12), VALUE = c(70, 71))))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    expect_equal(colnames(table), c("ID", "ARM", "TIME", "EVID", "MDV", "AMT", "CMT", "RATE", "DOSENO", "WT"))
    expect_true(all(table$MDV[table$EVID == 0] == 0))
    # Observations are still sorted before the doses
    expect_equal(table$EVID[table$ID == 1 & table$TIME == 0], c(0, 1))
  }
})

#_______________________________________________________________________________
#----                       class and constructor                           ----
#_______________________________________________________________________________

test_that("ObservedData constructor works as expected", {
  observed_data <- ObservedData(cmt = "CENTRAL", records = data.frame(time = c(1, 2), dv = c(10, NA)))
  expect_true(is(observed_data, "observed_data"))
  expect_equal(observed_data@cmt, "CENTRAL")
  expect_equal(observed_data@dvid, as.integer(NA))
  expect_equal(observed_data@time_unit, "hour")
  expect_equal(observed_data@dv_unit, as.character(NA))
  expect_equal(observed_data@lloq, as.numeric(NA))
  expect_equal(colnames(observed_data@records), c("time", "dv", "mdv", "cens", "lloq", "comment"))
  expect_equal(observed_data@records$dv, c(10, NA))
  expect_equal(observed_data %>% get_name(), "OBSERVED_DATA [CMT=CENTRAL, DVID=NA]")

  expect_identical(ObservedData(cmt = 1, dvid = 2, records = data.frame(time = 1, dv = 1))@dvid, 2L)
  expect_identical(ObservedData(cmt = 1, records = data.frame(time = 1, dv = 1))@cmt, "1")
})

test_that("Records can be a data frame, a tibble or a list of records", {
  expected <- ObservedData(
    cmt = "CENTRAL",
    records = data.frame(time = c(1, 2), dv = c(10, NA), cens = c(NA, "below_lloq"))
  )
  from_tibble <- ObservedData(
    cmt = "CENTRAL",
    records = tibble::tibble(time = c(1, 2), dv = c(10, NA), cens = factor(c(NA, "below_lloq")))
  )
  from_list <- ObservedData(
    cmt = "CENTRAL",
    records = list(list(time = 1, dv = 10), list(time = 2, dv = NULL, cens = "below_lloq"))
  )
  expect_equal(from_tibble, expected)
  expect_equal(from_list, expected)

  # All DV's missing
  expect_identical(ObservedData(cmt = 1, records = data.frame(time = 1, dv = NA))@records$dv, as.numeric(NA))
})

test_that("Invalid layer properties are rejected", {
  records <- data.frame(time = 1, dv = 1)
  expect_error(ObservedData(cmt = "", records = records), regexp = "cmt must be a non-empty")
  expect_error(ObservedData(cmt = NA, records = records), regexp = "cmt must be a non-empty")
  expect_error(ObservedData(cmt = NULL, records = records), regexp = "cmt is length 0")
  expect_error(ObservedData(cmt = c("A", "B"), records = records), regexp = "cmt is length 2")
  expect_error(ObservedData(cmt = 1, dvid = 0, records = records), regexp = "dvid must be an integer")
  expect_error(ObservedData(cmt = 1, dvid = 1.5, records = records), regexp = "dvid not a single integer value")
  expect_error(ObservedData(cmt = 1, dvid = "PK", records = records), regexp = "dvid not a single integer value")
  expect_error(ObservedData(cmt = 1, lloq = -1, records = records), regexp = "lloq must be numeric, positive")
  expect_error(ObservedData(cmt = 1, lloq = "1", records = records), regexp = "lloq not a single numeric value")
  expect_error(ObservedData(cmt = 1, time_unit = "hours", records = records), regexp = "time_unit must be one of")
})

test_that("Invalid records are rejected", {
  observed_data <- function(...) ObservedData(cmt = 1, records = data.frame(...))

  expect_error(ObservedData(cmt = 1, records = data.frame()), regexp = "records is empty")
  expect_error(ObservedData(cmt = 1, records = list()), regexp = "records is empty")
  expect_error(ObservedData(cmt = 1, records = 1), regexp = "must be a data frame or a list of records")
  expect_error(ObservedData(cmt = 1, records = list(time = 1, dv = 1)), regexp = "must be a data frame or a list")
  expect_error(
    ObservedData(cmt = 1, records = list(list(time = 1, dv = 1), list(time = 2))),
    regexp = "Record 2: missing field\\(s\\): dv"
  )
  expect_error(observed_data(time = 1), regexp = "missing in records: dv")
  expect_error(observed_data(dv = 1), regexp = "missing in records: time")
  expect_error(observed_data(time = 1, dv = 1, evid = 0), regexp = "Unknown column\\(s\\) in records: evid")
  expect_error(observed_data(time = NA, dv = 1), regexp = "Column 'time'")
  expect_error(observed_data(time = "1", dv = 1), regexp = "Column 'time'")
  expect_error(observed_data(time = c(1, 2), dv = c("1", "BLQ")), regexp = "Column 'dv'")
  expect_error(observed_data(time = 1, dv = 1, mdv = 2), regexp = "Column 'mdv'")
  expect_error(observed_data(time = 1, dv = 1, mdv = 0.5), regexp = "Column 'mdv'")
  expect_error(observed_data(time = 1, dv = 1, cens = "none"), regexp = "Column 'cens'")
  expect_error(observed_data(time = 1, dv = 1, lloq = -0.1), regexp = "Column 'lloq'")
  expect_error(observed_data(time = 1, dv = 1, comment = 1), regexp = "Column 'comment'")
})

test_that("Method get_times works as expected on observed data", {
  observed_data <- ObservedData(
    cmt = 1,
    time_unit = "day",
    records = data.frame(time = c(2, 1, 1, 0.5), dv = c(1, 2, 3, 4))
  )
  expect_equal(observed_data %>% get_times(), c(0.5, 1, 2))
  expect_equal(observed_data %>% get_times(time_unit = "hour"), c(12, 24, 48))
  expect_error(observed_data %>% get_times(time_unit = "hours"), regexp = "argument 'unit' is incorrect")
})

#_______________________________________________________________________________
#----                          arm integration                              ----
#_______________________________________________________________________________

test_that("Observed data can be added, found, replaced and deleted in an arm", {
  arm <- get_pk_pd_arm(subjects = 3)
  expect_equal(length(arm), 3)
  expect_equal(length(arm@protocol@observed_data), 2)
  expect_equal(length(arm@protocol@observations), 0)

  # Observed data does not contribute to the simulation times
  expect_equal(length(arm %>% get_times()), 0)

  new_pk <- ObservedData(cmt = 1, dvid = 1, records = data.frame(time = 1, dv = 99))
  expect_true(arm %>% contains(new_pk))
  expect_equal(nrow((arm %>% find(new_pk))@records), 3)
  expect_equal((arm %>% replace(new_pk) %>% find(new_pk))@records$dv, 99)

  arm <- arm %>% delete(new_pk)
  expect_false(arm %>% contains(new_pk))
  expect_equal(length(arm@protocol@observed_data), 1)
})

test_that("Show methods work as expected with observed data", {
  output <- capture.output(show(get_pk_pd_arm()))
  expect_true("-> Observed data (CMT=2, DVID=2): 2 records" %in% output)
  expect_true("-> Observed data (CMT=1, DVID=1): 3 records" %in% output)
  expect_false(any(grepl("Obs. times", output)))

  output <- capture.output(show(get_pk_pd_arm() %>% add(Observations(times = c(0, 1)))))
  expect_true("-> Obs. times: 0,1 (2 observations in total)" %in% output)
  expect_true("-> Observed data (CMT=1, DVID=1): 3 records" %in% output)

  output <- capture.output(show(Dataset(1) %>% add(Observations(times = c(0, 1)))))
  expect_false(any(grepl("Observed data", output)))

  observed_data <- ObservedData(
    cmt = "CENTRAL",
    dv_unit = "ng/mL",
    lloq = 0.5,
    records = data.frame(time = 1, dv = 1)
  )
  output <- capture.output(print(observed_data))
  expect_equal(output[1], "Observed data (CMT=CENTRAL): 1 record")
  expect_equal(output[2], "Time unit: hour, DV unit: ng/mL, LLOQ: 0.5")
})

test_that("Duplicate pairs (cmt, dvid) are rejected", {
  records <- data.frame(time = 1, dv = 1)
  arm <- Arm() %>% add(ObservedData(cmt = "CENTRAL", dvid = 1, records = records))

  expect_error(
    arm %>% add(ObservedData(cmt = "CENTRAL", dvid = 1, records = records)),
    regexp = "cmt='CENTRAL' and dvid=1 is already present"
  )
  # Same rule without dvid
  arm_without_dvid <- Arm() %>% add(ObservedData(cmt = "CENTRAL", records = records))
  expect_error(
    arm_without_dvid %>% add(ObservedData(cmt = "CENTRAL", records = records)),
    regexp = "already present"
  )
  # Same compartment but different endpoint
  arm <- arm %>% add(ObservedData(cmt = "CENTRAL", dvid = 2, records = records))
  expect_equal(length(arm@protocol@observed_data), 2)

  # Different names of the same compartment can only be detected with the model
  model <- model_suite$testing$nonmem$advan4_trans4
  dataset <- Dataset() %>%
    add(
      Arm() %>%
        add(ObservedData(cmt = "CENTRAL", dvid = 1, records = records)) %>%
        add(ObservedData(cmt = "2", dvid = 1, records = records))
    )
  for (engine in TEST_ENGINES) {
    expect_equal(nrow(dataset %>% export(dest = engine)), 2)
    expect_error(dataset %>% export(dest = engine, model = model), regexp = "same pair \\(cmt, dvid\\): \\(2, 1\\)")
  }
})

#_______________________________________________________________________________
#----                              JSON                                     ----
#_______________________________________________________________________________

test_that("Observed data can be loaded from JSON", {
  dataset <- Dataset(json = file.path(test_folder, "json_examples", "dataset_observed_data_example1.json"))

  exp_arm <- Arm(subjects = 1, label = "Subject 1") %>%
    add(Bolus(time = 0, amount = 1000, compartment = "CENTRAL")) %>%
    add(ObservedData(
      cmt = "CENTRAL",
      dvid = 1,
      time_unit = "day",
      dv_unit = "ng/mL",
      lloq = 0.5,
      records = data.frame(
        time = c(0.5, 1, 2, 3, 4),
        dv = c(12.5, 4, NA, NA, NA),
        mdv = c(NA, 1, NA, NA, NA),
        cens = c(NA, NA, "below_lloq", "below_lloq", NA),
        lloq = c(NA, NA, NA, 0.1, NA),
        comment = c(NA, "Sample hemolyzed", NA, NA, NA)
      )
    )) %>%
    add(ObservedData(
      cmt = "EFFECT",
      dvid = 2,
      records = data.frame(time = c(12, 24), dv = c(80, 200), cens = c(NA, "above_uloq"))
    ))
  expect_equal(dataset, Dataset() %>% add(exp_arm))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine) %>% dplyr::filter(EVID == 0)
    expect_equal(table$TIME, c(12, 12, 24, 24, 48, 72, 96))
    expect_equal(table$DVID, c(1, 2, 1, 2, 1, 1, 1))
    expect_equal(table$DV, c(12.5, 80, 4, 200, NA, NA, NA))
    expect_equal(table$MDV, c(0, 0, 1, 0, 1, 1, 1))
    expect_equal(table$CENS, c(0, 0, 0, -1, 1, 1, 0))
    expect_equal(table$LIMIT, c(0.5, NA, 0.5, NA, 0.5, 0.1, 0.5))
  }
})

test_that("Method load_from_json handles null values and rejects invalid observed data", {
  json <- list(
    type = "observed_data",
    cmt = "CENTRAL",
    records = list(list(time = 0L, dv = NULL), list(time = 1.5, dv = 2L))
  )
  observed_data <- load_from_json(new("observed_data"), JSONElement(json))
  expect_equal(
    observed_data,
    ObservedData(cmt = "CENTRAL", records = data.frame(time = c(0, 1.5), dv = c(NA, 2)))
  )

  json$records[[1]]$cens <- "none"
  expect_error(load_from_json(new("observed_data"), JSONElement(json)), regexp = "Column 'cens'")

  # Through the JSON schema
  to_json <- function(observed_data) {
    return(sprintf(
      '[{"type": "arm", "list": [{"type": "arm_attributes", "subjects": 1, "label": "A"}, %s]}]',
      observed_data
    ))
  }
  valid <- '{"type": "observed_data", "cmt": "CENTRAL", "records": [{"time": 0, "dv": null}]}'
  dataset <- Dataset(json = to_json(valid))
  expect_identical(dataset@arms@list[[1]]@protocol@observed_data@list[[1]]@records$dv, as.numeric(NA))
  expect_error(Dataset(json = to_json(sub("null", 'null, "cens": "none"', valid))))
  expect_error(Dataset(json = to_json(sub(', "dv": null', "", valid))))
})

#_______________________________________________________________________________
#----                              export                                   ----
#_______________________________________________________________________________

test_that("Export of a single PK endpoint works as expected", {
  dataset <- Dataset() %>%
    add(
      Arm(subjects = 1) %>%
        add(Bolus(time = 0, amount = 1000, compartment = 1)) %>%
        add(ObservedData(cmt = 1, records = data.frame(time = c(0, 12, 24), dv = c(0, 10, 5))))
    )

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    # Dose comes first
    expect_equal(table$TIME, c(0, 0, 12, 24))
    expect_equal(table$EVID, c(1, 0, 0, 0))
    expect_equal(table$MDV, c(1, 0, 0, 0))
    expect_equal(table$AMT, c(1000, NA, NA, NA))
    expect_equal(table$DV, c(NA, 0, 10, 5))
    expect_equal(table$CENS, c(0, 0, 0, 0))
    expect_equal(table$LIMIT, as.numeric(c(NA, NA, NA, NA)))
    # No dvid specified
    expect_false("DVID" %in% colnames(table))
    expect_false("EVENT_RELATED" %in% colnames(table))
  }
})

test_that("Export of several endpoints works as expected, including simultaneous observations", {
  dataset <- Dataset() %>% add(get_pk_pd_arm(subjects = 2))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    expect_equal(nrow(table), 2 * 6)
    table1 <- table %>% dplyr::filter(ID == 1)
    expect_equal(table1$TIME, c(0, 0, 12, 12, 24, 24))
    expect_equal(table1$EVID, c(1, 0, 0, 0, 0, 0))
    expect_equal(table1$CMT, c("1", "1", "1", "2", "1", "2"))
    expect_equal(table1$DVID, c(NA, 1, 1, 2, 1, 2))
    expect_true(is.integer(table1$DVID))
    expect_equal(table1$DV, c(NA, 0, 10, 80, 5, 60))

    # Records apply to each subject of the arm
    table2 <- table %>% dplyr::filter(ID == 2)
    expect_equal(table1 %>% dplyr::select(-ID), table2 %>% dplyr::select(-ID))
  }
})

test_that("Endpoints sharing the same compartment are sorted by DVID", {
  dataset <- Dataset() %>%
    add(ObservedData(cmt = 1, dvid = 10, records = data.frame(time = 1, dv = 100))) %>%
    add(ObservedData(cmt = 1, dvid = 2, records = data.frame(time = 1, dv = 20)))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    expect_equal(table$DVID, c(2, 10))
    expect_equal(table$DV, c(20, 100))
  }
})

test_that("Compartment names are recoded when a model is provided", {
  model <- model_suite$testing$nonmem$advan4_trans4
  records <- data.frame(time = 1, dv = 1)
  dataset <- Dataset() %>%
    add(Bolus(time = 0, amount = 1000, compartment = "DEPOT")) %>%
    add(ObservedData(cmt = "PERIPHERAL", records = records)) %>%
    add(ObservedData(cmt = "CENTRAL", records = records))

  for (engine in TEST_ENGINES) {
    # Sorted by compartment index, not by name
    expect_equal((dataset %>% export(dest = engine, model = model, seed = 1))$CMT, c(1, 2, 3))
    unknown <- dataset %>% add(ObservedData(cmt = "EFFECT", records = records))
    expect_error(unknown %>% export(dest = engine, model = model), regexp = "Unknown compartment name\\(s\\): EFFECT")
  }
})

test_that("MDV, CENS and LIMIT are derived as expected", {
  records <- data.frame(
    time = 1:7,
    dv = c(10, NA, 5, NA, NA, 200, 3),
    mdv = c(NA, NA, 1, 0, NA, NA, NA),
    cens = c(NA, NA, NA, NA, "below_lloq", "above_uloq", NA),
    lloq = c(NA, NA, NA, NA, 0.1, NA, 0)
  )
  dataset <- Dataset() %>% add(ObservedData(cmt = 1, lloq = 0.5, records = records))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    expect_equal(table$DV, records$dv)
    expect_equal(table$MDV, c(0, 1, 1, 0, 1, 0, 0))
    expect_equal(table$CENS, c(0, 0, 0, 0, 1, -1, 0))
    expect_equal(table$LIMIT, c(0.5, 0.5, 0.5, 0.5, 0.1, 0.5, 0))
    expect_true(is.integer(table$MDV))
    expect_true(is.integer(table$CENS))
  }
})

test_that("Time is converted to the unit of the export", {
  dataset <- Dataset() %>%
    add(Bolus(time = 24, amount = 1000, compartment = 1)) %>%
    add(ObservedData(cmt = 1, dvid = 1, time_unit = "day", records = data.frame(time = c(1, 2), dv = c(1, 2)))) %>%
    add(ObservedData(cmt = 1, dvid = 2, time_unit = "minute", records = data.frame(time = 1440, dv = 3)))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    expect_equal(table$TIME, c(24, 24, 24, 48))
    expect_equal(table$DV, c(NA, 1, 3, 2))

    table <- dataset %>% add(DatasetConfig(timeUnitExport = "day")) %>% export(dest = engine)
    expect_equal(table$TIME, c(1, 1, 1, 2))
    expect_equal(table$DV, c(NA, 1, 3, 2))
  }
})

test_that("Observations and observed data can't be exported together in the same arm", {
  dataset <- Dataset() %>% add(get_pk_pd_arm() %>% set_label("My arm")) %>% add(Observations(times = c(0, 1)))
  for (engine in TEST_ENGINES) {
    expect_error(
      dataset %>% export(dest = engine),
      regexp = "Arm 1 \\('My arm'\\) contains both observations and observed data.*separate arms.*post-processing"
    )
  }
})

test_that("Observations and observed data can be exported in separate arms", {
  simulation_arm <- Arm(subjects = 2) %>%
    add(Bolus(time = 0, amount = 1000, compartment = 1)) %>%
    add(Observations(times = c(0, 12), compartment = 1))
  dataset <- Dataset() %>% add(simulation_arm) %>% add(get_pk_pd_arm())
  parallel_settings <- Settings(Hardware(dataset_parallel = TRUE, dataset_slice_size = 1))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    simulation <- table %>% dplyr::filter(ARM == 1)
    expect_equal(simulation$ID, c(1, 1, 1, 2, 2, 2))
    expect_equal(simulation$EVID, c(0, 1, 0, 0, 1, 0))
    expect_true(all(is.na(simulation$DV)))
    expect_true(all(is.na(simulation$DVID)))
    expect_true(all(simulation$CENS == 0))
    # Not observed, must be ignored in estimation
    expect_true(all(simulation$MDV == 1))

    observed <- table %>% dplyr::filter(ARM == 2)
    expect_equal(unique(observed$ID), 3)
    expect_equal(observed$DV, c(NA, 0, 10, 80, 5, 60))

    # Same result when arms and subjects are exported slice by slice
    expect_equal(dataset %>% export(dest = engine, settings = parallel_settings), table)
  }
})

test_that("Covariates are assigned properly to the observed data", {
  # First sample does not coincide with time 0
  records <- data.frame(time = c(5, 24, 48), dv = c(1, 2, 3))
  dataset <- Dataset(2) %>%
    add(ObservedData(cmt = 1, records = records)) %>%
    add(Covariate("AGE", c(30, 40))) %>%
    add(TimeVaryingCovariate("WT", data.frame(TIME = c(0, 24), VALUE = c(70, 75)))) %>%
    add(TimeVaryingCovariate("CRCL", data.frame(TIME = c(0, 2, 48), VALUE = c(100, 90, 80))))

  for (engine in TEST_ENGINES) {
    table <- dataset %>% export(dest = engine)
    for (id in 1:2) {
      # Changes at times 2, 24 and 48 give an extra EVID=2 row, sorted first
      table_id <- table %>% dplyr::filter(ID == id)
      expect_equal(table_id$TIME, c(2, 5, 24, 24, 48, 48))
      expect_equal(table_id$EVID, c(2, 0, 2, 0, 2, 0))
      expect_equal(table_id$AGE, rep(c(30, 40)[id], 6))
      expect_equal(table_id$WT, c(70, 70, 75, 75, 75, 75))
      expect_equal(table_id$CRCL, c(90, 90, 90, 90, 80, 80))
      expect_equal(table_id$MDV, c(1, 0, 1, 0, 1, 0))
    }
  }
})

test_that("Occasions and TSLD are assigned properly to the observed data", {
  dataset <- Dataset() %>%
    add(Bolus(time = 0, amount = 1000, compartment = 1, ii = 24, addl = 1)) %>%
    add(ObservedData(cmt = 1, records = data.frame(time = c(1, 24, 30), dv = c(1, 2, 3)))) %>%
    add(Occasion("OCC", values = c(1, 2), dose_numbers = c(1, 2))) %>%
    add(DatasetConfig(exportTSLD = TRUE))

  table <- dataset %>% export(dest = "rxode2")
  expect_equal(table$TIME, c(0, 1, 24, 24, 30))
  expect_equal(table$EVID, c(1, 0, 1, 0, 0))
  expect_equal(table$OCC, c(1, 1, 2, 2, 2))
  expect_equal(table$TSLD, c(0, 1, 0, 0, 6))
})

#_______________________________________________________________________________
#----                             simulate                                  ----
#_______________________________________________________________________________

test_that("Observed data is ignored by simulate", {
  model <- model_suite$testing$nonmem$advan4_trans4
  dataset <- Dataset(2) %>%
    add(Bolus(time = 0, amount = 1000, compartment = "DEPOT")) %>%
    add(Observations(times = c(0, 6, 12)))
  # Time 100 is higher than the last observation time
  observed_data <- ObservedData(cmt = "CENTRAL", dvid = 1, records = data.frame(time = c(3, 100), dv = c(1, 2)))
  events <- Events() %>% add(Event(name = "Event 1", times = 4, fun = function(inits) inits))

  for (engine in TEST_ENGINES) {
    expected <- simulate(model = model, dataset = dataset, dest = engine, seed = 1)
    results <- simulate(model = model, dataset = dataset %>% add(observed_data), dest = engine, seed = 1)
    # Metadata contains the original dataset
    expect_equal(strip_metadata(results), strip_metadata(expected))
    expect_equal(unique(results$TIME), c(0, 6, 12))
    expect_false(any(observed_columns %in% colnames(results)))

    # With interruption events
    expected <- simulate(model = model, dataset = dataset, dest = engine, seed = 1, events = events)
    results <- simulate(
      model = model,
      dataset = dataset %>% add(observed_data),
      dest = engine,
      seed = 1,
      events = events
    )
    expect_equal(strip_metadata(results), strip_metadata(expected))
  }
})

test_that("Simulating a dataset with observed data only throws an explicit error", {
  model <- model_suite$testing$nonmem$advan4_trans4
  dataset <- Dataset() %>% add(get_pk_pd_arm())
  expect_error(
    simulate(model = model, dataset = dataset, dest = TEST_ENGINES[1]),
    regexp = "does not contain any observation. Observed data is ignored in simulations"
  )

  # First arm can be simulated, not the second one
  dataset <- Dataset() %>% add(Arm() %>% add(Observations(times = 0:1))) %>% add(get_pk_pd_arm())
  expect_error(
    simulate(model = model, dataset = dataset, dest = TEST_ENGINES[1]),
    regexp = "Arm 2 does not contain any observation. Observed data is ignored in simulations"
  )
})
