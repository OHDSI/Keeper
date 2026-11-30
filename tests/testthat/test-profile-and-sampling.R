library(Keeper)
library(testthat)

test_that("convertKeeperToTable preserves visit context and date range", {
  keeper <- tribble(
    ~generatedId, ~startDay, ~endDay, ~conceptId, ~conceptName, ~category, ~target, ~extraData,
    1, 0, 0, NA, "50", "age", "Other", "",
    1, 0, 0, NA, "Male", "sex", "Other", "",
    1, -30, 30, NA, "Observation period", "observationPeriod", "Other", "",
    1, 0, 0, NA, "White", "race", "Other", "",
    1, 0, 0, NA, "Not Hispanic", "ethnicity", "Other", "",
    1, -2, 1, 100, "Inpatient visit", "visits", "Disease of interest", "Cardiology"
  )

  result <- convertKeeperToTable(keeper)

  expect_equal(
    result$visits,
    "Inpatient visit - Cardiology (days -2 to 1)"
  )
})

test_that("mergeStrata assigns a stratum ID to a single stratum", {
  stratification <- Keeper:::mergeStrata(
    tibble(doiBin = 1, categoryBin = 1, personCount = 10),
    minStratumSize = 5
  )

  expect_true("stratumId" %in% names(stratification))
  expect_equal(stratification$stratumId, 1)
})
