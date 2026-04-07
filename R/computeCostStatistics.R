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
#' @param sourceTable The per-person temp table to summarize (e.g., '#overall_cost')
#' @param resultTables Vector of table names for storing results. By default:
#'        1. "#result_cost_metrics" - stores metrics like PPPY, PPPM
#'        2. "#cost_result_table_distr" - stores distribution statistics (min, max, median)
#' @param useAdjustment Logical; whether to compute statistics for both raw and adjusted costs
#' @param statColumn The numeric column to summarize (e.g., "cost_value")
#' @param includeHistogram Logical; whether to generate histogram data (default: TRUE)
#' @param histogramBins Integer; number of bins for histogram (default: 10)
#' @param sessionPrefix Prefix for temp table names to avoid collisions
#'
#' @details
#' The function computes the following statistics:
#' 1. Basic statistics: mean, standard deviation, min, max
#' 2. Percentiles: p10, p25, median (p50), p75, p90
#' 3. Optional histogram data with configurable number of bins
#'
#' When includeHistogram is TRUE, the function adds a third table ("#cost_histogram" by default)
#' that contains binned data for visualizing the distribution of costs.
#'
#' For adjusted costs (when useAdjustment=TRUE), statistics are calculated for both
#' raw cost values and adjusted cost values (e.g., adjusted for inflation).
#'
#' @return Invisible NULL. Results are written to the specified database tables.
#'
#' @export
computeCostStatistics <- function(
    connection,
    workDatabaseSchema,
    tempEmulationSchema = NULL,
    sourceTable,
    resultTables = c("#result_cost_metrics", "#cost_result_table_distr"),
    useAdjustment = FALSE,
    sessionPrefix = "",
    statColumn = "cost_value",
    includeHistogram = TRUE,
    histogramBins = 10) {
  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(workDatabaseSchema), length(workDatabaseSchema) == 1)
  stopifnot(is.character(sourceTable), length(sourceTable) == 1)
  stopifnot(is.character(resultTables), length(resultTables) >= 2)
  stopifnot(is.character(statColumn), length(statColumn) == 1)
  stopifnot(is.logical(useAdjustment), length(useAdjustment) == 1)
  stopifnot(is.logical(includeHistogram), length(includeHistogram) == 1)
  stopifnot(is.numeric(histogramBins), histogramBins > 0, histogramBins == floor(histogramBins))

  .ocm_section("Distribution Statistics")
  .ocm_step(sprintf("Source table %s", sourceTable), indent = 1)
  .ocm_step(sprintf("Histogram bins %s", histogramBins), indent = 1)

  # Define value columns to analyze
  valueColumns <- if (useAdjustment) {
    c("cost_value", "adjusted_cost_value")
  } else {
    c("cost_value")
  }

  # Generate SQL for metrics and distribution statistics
  sqlFiles <- c("CostMetrics.sql", "ComputeCostStatistics.sql")

  grid_ <- expand.grid(
    valueColumns,
    sqlFiles,
    stringsAsFactors = FALSE
  )

  sqls <- mapply(function(col, file) {
    SqlRender::loadRenderTranslateSql(
      sqlFilename = file,
      packageName = "OdysseusCostModule",
      dbms = attr(connection, "dbms"),
      source_table = sourceTable,
      result_table = ifelse(file == "CostMetrics.sql", resultTables[[1]], resultTables[[2]]),
      stat_column = col,
      tempEmulationSchema = tempEmulationSchema,
      person_time = paste0(sessionPrefix, "pt"),
      analysis_window = paste0(sessionPrefix, "aw"),
      work_database_schema = workDatabaseSchema,
      histogram_bins = histogramBins,
      warnOnMissingParameters = FALSE
    )
  }, grid_[, 1], grid_[, 2], SIMPLIFY = FALSE)
  # Execute all SQL statements
  DatabaseConnector::executeSql(connection, paste(sqls, collapse = "\n"))

  .ocm_done("Cost statistics calculation complete")

  invisible(NULL)
}
