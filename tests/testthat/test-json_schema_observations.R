library(testthat)

context("Test the optional 'dv' and 'cmt' fields of observations in the JSON schema")

schema_validator <- function() {
  schema <- system.file("extdata", "campsis.schema.json", package = "campsis")
  return(jsonvalidate::json_schema$new(schema))
}

# Wrap a JSON observations element into a minimal Campsis dataset
dataset_with_observations <- function(observations) {
  return(sprintf(
    '[
      {
        "type": "arm",
        "list": [
          {
            "type": "arm_attributes",
            "subjects": 1,
            "label": "Arm 1"
          },
          {
            "type": "bolus",
            "time": 0,
            "amount": 100,
            "compartment": ["ABS"]
          },
          %s
        ]
      }
    ]',
    observations
  ))
}

is_valid <- function(observations) {
  return(schema_validator()$validate(dataset_with_observations(observations)))
}

test_that("Observations without 'dv' and 'cmt' are still valid", {
  expect_true(is_valid('{"type": "observations", "times": [0, 1, 2]}'))
  expect_true(is_valid(
    '{"type": "observations", "times": {"type": "time_sequence", "start": 0, "end": 24, "by": 1}}'
  ))
})

test_that("Observed values 'dv' can be given with a numeric times array", {
  expect_true(is_valid('{"type": "observations", "times": [0, 1, 2], "dv": [0, 10.5, 7.25]}'))

  # Negative values (e.g. log-transformed data) and integers are numbers too
  expect_true(is_valid('{"type": "observations", "times": [1, 2], "dv": [-1.2, 3]}'))

  # Together with a time unit
  expect_true(is_valid('{"type": "observations", "times": [0, 1], "unit": "day", "dv": [1.1, 2.2]}'))
})

test_that("Compartment 'cmt' can be given, with or without 'dv'", {
  expect_true(is_valid(
    '{"type": "observations", "times": [0, 1, 2], "dv": [0, 10.5, 7.25], "cmt": "CENTRAL"}'
  ))
  expect_true(is_valid('{"type": "observations", "times": [0, 1, 2], "cmt": "CENTRAL"}'))
  expect_true(is_valid(
    '{"type": "observations", "times": {"type": "time_sequence", "start": 0, "end": 24, "by": 1}, "cmt": "CENTRAL"}'
  ))
})

test_that("Observed values 'dv' must be an array of numbers", {
  # Scalar instead of array
  expect_false(is_valid('{"type": "observations", "times": [0], "dv": 10.5}'))

  # Strings in array
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "dv": ["10.5", "7.25"]}'))

  # Missing values
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "dv": [10.5, null]}'))
})

test_that("Observed values 'dv' are not allowed when times is a time sequence", {
  expect_false(is_valid(
    '{"type": "observations", "times": {"type": "time_sequence", "start": 0, "end": 2, "by": 1}, "dv": [0, 10.5, 7.25]}'
  ))
})

test_that("Compartment 'cmt' must be a single string", {
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "cmt": ["CENTRAL"]}'))
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "cmt": 2}'))
})

test_that("Unknown fields are still rejected in observations", {
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "DV": [1, 2]}'))
  expect_false(is_valid('{"type": "observations", "times": [0, 1], "compartment": "CENTRAL"}'))
})

test_that("Validation errors are raised when 'dv' is invalid", {
  expect_error(
    schema_validator()$validate(
      dataset_with_observations('{"type": "observations", "times": [0, 1], "dv": ["a", "b"]}'),
      error = TRUE
    )
  )
})
