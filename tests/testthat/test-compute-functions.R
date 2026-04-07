test_that("computeCostByDomain validates domains and executes SQL for valid inputs", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$sql <- character()

  expect_error(
    OdysseusCostModule::computeCostByDomain(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      domainsToUse = "BadDomain"
    ),
    "Invalid domains requested"
  )

  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) paste(c(list(...)), collapse = "|"))
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$sql <- c(state$sql, sql)
    invisible(NULL)
  })

  expect_no_error(
    OdysseusCostModule::computeCostByDomain(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      costMeasures = c("total_charge", "total_cost"),
      domainsToUse = c("Drug", "Visit")
    )
  )

  expect_length(state$sql, 4)
  expect_true(all(grepl("OdysseusCostModule", state$sql, fixed = TRUE)))
})

test_that("computeOverallCost applies zero-cost exclusion and outlier trimming", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$sql <- character()
  state$zero_cost_calls <- 0
  state$trim_calls <- 0

  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) "domain_sql")
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$sql <- c(state$sql, sql)
    invisible(NULL)
  })
  local_namespace_mock("DatabaseConnector", "renderTranslateExecuteSql", function(...) {
    state$zero_cost_calls <- state$zero_cost_calls + 1
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", ".trimPersonTotalQuantile", function(...) {
    state$trim_calls <- state$trim_calls + 1
    invisible(NULL)
  })

  expect_no_error(
    OdysseusCostModule::computeOverallCost(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      costMeasures = c("total_charge", "total_cost"),
      excludeZeroCostPatients = TRUE,
      outlierMethod = "person_total_quantile"
    )
  )

  expect_equal(length(state$sql), length(OdysseusCostModule:::getCostDomains()) * 2)
  expect_equal(state$zero_cost_calls, 1)
  expect_equal(state$trim_calls, 1)
})

test_that("computeCostStatistics builds SQL for adjusted and unadjusted paths", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$load_calls <- list()
  state$executed <- character()

  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) {
    state$load_calls[[length(state$load_calls) + 1]] <- list(...)
    sprintf("sql_%d", length(state$load_calls))
  })
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$executed <- c(state$executed, sql)
    invisible(NULL)
  })

  expect_no_error(
    OdysseusCostModule::computeCostStatistics(
      connection = connection,
      workDatabaseSchema = "work",
      sourceTable = "#overall_cost",
      useAdjustment = TRUE,
      histogramBins = 5
    )
  )

  expect_length(state$load_calls, 4)
  expect_length(state$executed, 1)
  expect_match(state$executed[[1]], "sql_1")
  expect_match(state$executed[[1]], "sql_4")
})

test_that("computeCostByConceptSet validates inputs and executes domain SQL", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$sql <- character()

  expect_error(
    OdysseusCostModule::computeCostByConceptSet(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      conceptSets = list()
    ),
    "must be provided"
  )

  local_namespace_mock("OdysseusCostModule", "buildConceptSetQueries", function(...) list(a = "select 1", b = "select 2"))
  local_namespace_mock("OdysseusCostModule", "createConceptSetTempTable", function(...) invisible("#concept_sets"))
  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) "concept_sql")
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$sql <- c(state$sql, sql)
    invisible(NULL)
  })
  local_namespace_mock("DatabaseConnector", "renderTranslateExecuteSql", function(...) invisible(NULL))

  expect_no_error(
    OdysseusCostModule::computeCostByConceptSet(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      conceptSets = list(example = list(items = list(list(concept = list(CONCEPT_ID = 1))))),
      costMeasures = c("total_charge", "total_cost")
    )
  )

  expect_equal(length(state$sql), length(OdysseusCostModule:::getCostDomains()) * 2 * 2)

  local_namespace_mock("OdysseusCostModule", "buildConceptSetQueries", function(...) list(a = "", b = ""))
  expect_error(
    OdysseusCostModule::computeCostByConceptSet(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      conceptSets = list(example = list(items = list(list(concept = list(CONCEPT_ID = 1)))))
    ),
    "resolved to empty queries"
  )

  # --- raw = TRUE uses the Raw SQL template --------------------------------
  local_namespace_mock("OdysseusCostModule", "buildConceptSetQueries", function(...) list(a = "select 1"))
  local_namespace_mock("OdysseusCostModule", "createConceptSetTempTable", function(...) invisible("#concept_sets"))

  raw_state <- new.env(parent = emptyenv())
  raw_state$filenames <- character()

  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) {
    args <- list(...)
    raw_state$filenames <- c(raw_state$filenames, args$sqlFilename)
    "raw_sql"
  })
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) invisible(NULL))
  local_namespace_mock("DatabaseConnector", "renderTranslateExecuteSql", function(...) invisible(NULL))

  expect_no_error(
    OdysseusCostModule::computeCostByConceptSet(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      workDatabaseSchema = "work",
      conceptSets = list(example = list(items = list(list(concept = list(CONCEPT_ID = 1))))),
      costMeasures = "total_charge",
      raw = TRUE
    )
  )

  expect_true(all(raw_state$filenames == "ComputeCostByConceptSetRaw.sql"))
})

test_that("createAnalysisWindows, calculatePersonTime, and disease cost render expected SQL", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$args <- list()
  state$executed <- character()

  local_namespace_mock("SqlRender", "loadRenderTranslateSql", function(...) {
    state$args[[length(state$args) + 1]] <- list(...)
    sprintf("sql_%d", length(state$args))
  })
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$executed <- c(state$executed, sql)
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", "buildConceptSetQuery", function(...) "select concept_id from cdm.CONCEPT")

  expect_no_error(
    OdysseusCostModule:::.createAnalysisWindows(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "cohort",
      cohortTable = "cohort_table",
      cohortIds = c(1, 2),
      window = list(startWith = "start", startOffset = 0, endWith = "end", endOffset = 30),
      sessionPrefix = "x"
    )
  )
  expect_no_error(OdysseusCostModule:::.calculatePersonTime(connection = connection, sessionPrefix = "x"))
  expect_no_error(
    OdysseusCostModule::computeDiseaseRelatedCost(
      connection = connection,
      cdmDatabaseSchema = "cdm",
      conceptSet = list(items = list(list(concept = list(CONCEPT_ID = 1)))),
      excludeDomains = c("Drug", "Visit"),
      costMeasures = c("total_charge", "total_cost")
    )
  )

  expect_length(state$executed, 4)
  expect_identical(state$args[[1]]$packageName, "OdysseusCostModule")
  expect_identical(state$args[[2]]$packageName, "OdysseusCostModule")
  expect_identical(state$args[[3]]$excluded_cost_domains, "'Drug', 'Visit'")
  expect_identical(state$args[[3]]$cost_measure, "total_charge")
  expect_identical(state$args[[4]]$cost_measure, "total_cost")
})
