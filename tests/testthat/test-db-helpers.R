test_that("trim person total quantile handles early exit and delete branch", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$executed <- character()
  state$inserted <- NULL

  local_namespace_mock("SqlRender", "render", function(sql, ...) sql)
  local_namespace_mock("SqlRender", "translate", function(sql, ...) sql)
  local_namespace_mock("DatabaseConnector", "querySql", function(connection, sql) {
    data.frame(
      COHORT_DEFINITION_ID = c(1, 1, 1),
      SUBJECT_ID = c(10, 11, 12),
      COST_MEASURE = c("total_charge", "total_charge", "total_charge"),
      TOTAL_COST = c(10, 20, 100)
    )
  })
  local_namespace_mock("DatabaseConnector", "insertTable", function(connection, tableName, data, ...) {
    state$inserted <- list(tableName = tableName, data = data)
    invisible(NULL)
  })
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$executed <- c(state$executed, sql)
    invisible(NULL)
  })

  expect_invisible(
    OdysseusCostModule:::.trimPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = "work",
      overallCostTable = "#overall_cost",
      outlierUpperQuantile = 0.5,
      outlierMinPersons = 1,
      winsorizeInsteadOfDelete = FALSE
    )
  )

  expect_false(is.null(state$inserted))
  expect_match(state$inserted$tableName, "#oc_outliers_")
  expect_equal(nrow(state$inserted$data), 1)
  expect_true(any(grepl("DELETE FROM @overall_cost", state$executed, fixed = TRUE)))
})

test_that("trim person total quantile handles no rows and winsorize branch", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$executed <- character()

  local_namespace_mock("SqlRender", "render", function(sql, ...) sql)
  local_namespace_mock("SqlRender", "translate", function(sql, ...) sql)
  local_namespace_mock("DatabaseConnector", "querySql", function(connection, sql) {
    data.frame(
      COHORT_DEFINITION_ID = c(1, 1, 1),
      SUBJECT_ID = c(10, 11, 12),
      COST_MEASURE = c("total_charge", "total_charge", "total_charge"),
      TOTAL_COST = c(10, 20, 100)
    )
  })
  local_namespace_mock("DatabaseConnector", "insertTable", function(...) invisible(NULL))
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$executed <- c(state$executed, sql)
    invisible(NULL)
  })

  expect_invisible(
    OdysseusCostModule:::.trimPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = "work",
      overallCostTable = "#overall_cost",
      outlierUpperQuantile = 0.5,
      outlierMinPersons = 1,
      winsorizeInsteadOfDelete = TRUE
    )
  )

  expect_true(any(grepl("UPDATE oc", state$executed, fixed = TRUE)))

  local_namespace_mock("DatabaseConnector", "querySql", function(connection, sql) data.frame())
  expect_invisible(
    OdysseusCostModule:::.trimPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = "work",
      overallCostTable = "#overall_cost",
      outlierUpperQuantile = 0.5,
      outlierMinPersons = 1,
      winsorizeInsteadOfDelete = TRUE
    )
  )
})

test_that("trim domain person total quantile handles skip and delete branches", {
  connection <- fake_connection()
  state <- new.env(parent = emptyenv())
  state$executed <- character()
  state$inserted <- NULL

  local_namespace_mock("SqlRender", "render", function(sql, ...) sql)
  local_namespace_mock("SqlRender", "translate", function(sql, ...) sql)
  local_namespace_mock("DatabaseConnector", "insertTable", function(connection, tableName, data, ...) {
    state$inserted <- list(tableName = tableName, data = data)
    invisible(NULL)
  })
  local_namespace_mock("DatabaseConnector", "executeSql", function(connection, sql) {
    state$executed <- c(state$executed, sql)
    invisible(NULL)
  })

  local_namespace_mock("DatabaseConnector", "querySql", function(connection, sql) {
    data.frame(
      COHORT_DEFINITION_ID = c(1, 1, 1),
      SUBJECT_ID = c(10, 11, 12),
      COST_MEASURE = c("total_charge", "total_charge", "total_charge"),
      COST_DOMAIN_ID = c(8, 8, 8),
      TOTAL_COST = c(10, 20, 100)
    )
  })

  expect_invisible(
    OdysseusCostModule:::.trimDomainPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = "work",
      domainCostTable = "#domain_cost",
      outlierUpperQuantile = 0.5,
      outlierMinPersons = 1,
      winsorizeInsteadOfDelete = FALSE
    )
  )

  expect_false(is.null(state$inserted))
  expect_match(state$inserted$tableName, "#cbd_outliers_")
  expect_true(any(grepl("DELETE FROM @domain_cost", state$executed, fixed = TRUE)))

  local_namespace_mock("DatabaseConnector", "querySql", function(connection, sql) {
    data.frame(
      COHORT_DEFINITION_ID = c(1),
      SUBJECT_ID = c(10),
      COST_MEASURE = c("total_charge"),
      COST_DOMAIN_ID = c(8),
      TOTAL_COST = c(10)
    )
  })

  expect_invisible(
    OdysseusCostModule:::.trimDomainPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = "work",
      domainCostTable = "#domain_cost",
      outlierUpperQuantile = 0.5,
      outlierMinPersons = 2,
      winsorizeInsteadOfDelete = FALSE
    )
  )
})
