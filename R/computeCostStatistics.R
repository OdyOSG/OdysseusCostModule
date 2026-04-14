#' Compute Distribution Statistics and Histogram for Cost
#'
#' @description
#' Computes distribution statistics (N, min, max, avg, stdev, median, p10, p25, p75, p90)
#' and histogram data for a given cost table (e.g., #overall_cost, #cost_by_domain).
#' The histogram data can be used for visualization of cost distributions.
#'
#' @param connection Active DatabaseConnector connection
#' @param workDatabaseSchema Schema for result tables
#' @param tempEmulationSchema Schema for temp table emulation (for databases that need it)
#'
#' @return Invisible NULL. Results are written to the specified database tables.
#'
#' @export
computeCostStatistics <- function(
    connection,
    workDatabaseSchema,
    tempEmulationSchema = NULL
) {
  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(workDatabaseSchema), length(workDatabaseSchema) == 1)
  .ocm_section("Distribution Statistics and Cost Metrics")

  # CostMetrics.sql has no @stat_column — render once
  sqlMetrics <- SqlRender::loadRenderTranslateSql(
    sqlFilename          = "CostMetrics.sql",
    packageName          = "OdysseusCostModule",
    dbms                 = attr(connection, "dbms"),
    tempEmulationSchema  = tempEmulationSchema
  )

  # ComputeCostStatistics.sql uses @stat_column — render for each value column
  valueColumns <- c("cost_value")
  sqlsDist <- lapply(valueColumns, function(col) {
    SqlRender::loadRenderTranslateSql(
      sqlFilename          = "ComputeCostStatistics.sql",
      packageName          = "OdysseusCostModule",
      dbms                 = attr(connection, "dbms"),
      tempEmulationSchema  = tempEmulationSchema,
      stat_column          = col
    )
  })

  # Execute all SQL statements
  DatabaseConnector::executeSql(
    connection,
    paste(c(sqlMetrics, sqlsDist), collapse = "\n")
  )

  .ocm_done("Cost statistics calculation complete")

  invisible(NULL)
}
