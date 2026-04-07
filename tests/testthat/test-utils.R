test_that("utility helpers validate expected structures", {
  domains <- OdysseusCostModule:::getCostDomains()

  expect_true(all(c("Condition", "Drug", "Procedure", "Device", "Measurement", "Observation", "Visit") %in% names(domains)))
  expect_identical(OdysseusCostModule:::.getDomainConceptColumn("Drug"), "drug_concept_id")
  expect_error(OdysseusCostModule:::.getDomainConceptColumn("Nope"), "Unknown domain")

  measures <- OdysseusCostModule:::.validCostMeasures()
  expect_true(all(c("total_charge", "total_cost", "paid_by_payer") %in% measures))
})

test_that("validateWindow accepts valid windows and rejects invalid ones", {
  valid_window <- list(
    startWith = "start",
    startOffset = 0,
    endWith = "end",
    endOffset = 30
  )

  expect_invisible(OdysseusCostModule:::.validateWindow(valid_window))

  expect_error(OdysseusCostModule:::.validateWindow(NULL), "must be a list")
  expect_error(OdysseusCostModule:::.validateWindow(list(startWith = "start")), "must be a list")
  expect_error(
    OdysseusCostModule:::.validateWindow(modifyList(valid_window, list(startWith = "middle"))),
    "must be either 'start' or 'end'"
  )
  expect_error(
    OdysseusCostModule:::.validateWindow(modifyList(valid_window, list(endWith = NA_character_))),
    "must be either 'start' or 'end'"
  )
  expect_error(
    OdysseusCostModule:::.validateWindow(modifyList(valid_window, list(startOffset = 1.5))),
    "must be a single integer-like value"
  )
  expect_error(
    OdysseusCostModule:::.validateWindow(modifyList(valid_window, list(endOffset = NA_real_))),
    "must be a single integer-like value"
  )
})
