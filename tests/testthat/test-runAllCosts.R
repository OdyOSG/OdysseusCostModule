test_that("runAllCosts validates required inputs", {
  valid_window <- list(startWith = "start", startOffset = 0, endWith = "end", endOffset = 30)

  expect_error(
    OdysseusCostModule::runAllCosts(
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "cohort",
      cohortTable = "cohort_table",
      window = valid_window
    ),
    "Either connection or connectionDetails must be provided"
  )

  expect_error(
    OdysseusCostModule::runAllCosts(
      connection = fake_connection(),
      cdmDatabaseSchema = "cdm",
      cohortDatabaseSchema = "cohort",
      cohortTable = "cohort_table",
      window = valid_window,
      which = c("overall", "conceptSet")
    ),
    "conceptSets must be provided"
  )
})

test_that("runAllCosts orchestrates selected computations and returns lower-cased results", {
  connection <- fake_connection()
  valid_window <- list(startWith = "start", startOffset = 0, endWith = "end", endOffset = 30)
  state <- new.env(parent = emptyenv())
  state$calls <- character()
  state$stats_tables <- character()
  state$dropped <- NULL

  local_namespace_mock("SqlRender", "translate", function(sql, targetDialect, ...) {
    if (identical(sql, "#")) {
      return("x")
    }
    paste0("x", substring(sql, 2))
  })
  local_namespace_mock("DatabaseConnector", "renderTranslateQuerySql", function(connection, sql, ...) {
    data.frame(FOO = 1, BAR = 2)
  })
  local_namespace_mock("OdysseusCostModule", ".createAnalysisWindows", function(...) {
    state$calls <- c(state$calls, "windows")
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", ".calculatePersonTime", function(...) {
    state$calls <- c(state$calls, "person_time")
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", "computeOverallCost", function(...) {
    state$calls <- c(state$calls, "overall")
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", "computeCostByDomain", function(...) {
    state$calls <- c(state$calls, "domain")
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", "computeCostByConceptSet", function(...) {
    state$calls <- c(state$calls, "conceptSet")
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", "computeCostStatistics", function(connection, workDatabaseSchema, tempEmulationSchema, sourceTable, ...) {
    state$stats_tables <- c(state$stats_tables, sourceTable)
    invisible(NULL)
  })
  local_namespace_mock("OdysseusCostModule", ".dropTempTables", function(connection, tablesToDrop, tempEmulationSchema, sessionPrefix) {
    state$dropped <- list(tablesToDrop = tablesToDrop, sessionPrefix = sessionPrefix)
    invisible(NULL)
  })

  results <- OdysseusCostModule::runAllCosts(
    connection = connection,
    cdmDatabaseSchema = "cdm",
    cohortDatabaseSchema = "cohort",
    cohortTable = "cohort_table",
    window = valid_window,
    which = c("overall", "domain", "conceptSet"),
    conceptSets = list(example = list(items = list(list(concept = list(CONCEPT_ID = 1)))))
  )

  expect_identical(state$calls, c("windows", "person_time", "overall", "domain", "conceptSet"))
  expect_length(state$stats_tables, 3)
  expect_true(is.list(results))
  expect_length(results, 2)
  expect_identical(names(results[[1]]), c("foo", "bar"))
  expect_false(is.null(state$dropped))
  expect_identical(state$dropped$sessionPrefix, "x")
})
