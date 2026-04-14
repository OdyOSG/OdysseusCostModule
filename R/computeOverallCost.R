#' Compute Overall Cost
#'
#' @description
#' This function computes overall, event-level cost measures across all domains
#' for the specified cohort and time window. It supports options for excluding
#' zero/negative costs and applying outlier trimming methods.
#'
#' @param connection Active DatabaseConnector connection to the database
#' @param cdmDatabaseSchema Schema name where the CDM data is located
#' @param workDatabaseSchema Schema name where the results will be stored
#' @param tempEmulationSchema Schema name for temp tables emulation (if required by the DBMS). Default is NULL.
#' @param costMeasures Character vector specifying which cost measures to compute.
#'                     Valid options are defined by `.validCostMeasures()` (e.g., "total_charge", "total_cost", "paid_by_payer").
#'                     Default is "total_charge".
#' @param excludeNegativeCosts Logical flag indicating whether to exclude negative cost values (default: TRUE)
#' @return Invisible NULL. Results are written to the specified `sourceTable` in the `workDatabaseSchema`.
#'
#' @details
#' This function calculates event-level cost measures by querying the CDM cost table joined
#' to all relevant clinical domain tables (Condition, Drug, Procedure, etc.) within the
#' predefined analysis window (`#@analysis_window`).
#'
#' The outlier trimming is applied **after** initial costs are computed:
#' 1. Costs are summed per-person per cost-measure.
#' 2. The upper threshold (e.g., 99.5th percentile) is calculated based on these total costs.
#' 3. Cost records for individuals exceeding this threshold are either deleted or capped (winsorized).
#'
#' @examples
#' \dontrun{
#' # Assuming 'connection' and 'cdmDatabaseSchema' are defined
#'
#' # Compute total charges and exclude negative costs
#' computeOverallCost(
#'   connection = connection,
#'   cdmDatabaseSchema = "cdm_schema",
#'   workDatabaseSchema = "work_schema",
#'   costMeasures = "total_charge"
#' )
#'
#' # Compute total cost without excluding negative costs
#' computeOverallCost(
#'   connection = connection,
#'   cdmDatabaseSchema = "cdm_schema",
#'   workDatabaseSchema = "work_schema",
#'   costMeasures = "total_cost",
#'   excludeNegativeCosts = FALSE
#' )
#' }
#'
#' @seealso
#' \code{\link{runAllCosts}} for running all cost calculations
#'
#' @export
computeOverallCost <- function(
    connection,
    cdmDatabaseSchema,
    workDatabaseSchema,
    tempEmulationSchema = NULL,
    costMeasures = "total_charge",
    excludeNegativeCosts = TRUE) {
  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(cdmDatabaseSchema), length(cdmDatabaseSchema) == 1)
  stopifnot(is.character(workDatabaseSchema), length(workDatabaseSchema) == 1)
  stopifnot(all(costMeasures %in% .validCostMeasures()))
  stopifnot(is.logical(excludeNegativeCosts), length(excludeNegativeCosts) == 1)
  .ocm_section("Overall Costs")

  domains <- getCostDomains()

  # 1) Iterate by domain and cost measure
  for (domain in names(domains)) {
    for (measure in costMeasures) {
      .ocm_step(sprintf("Domain %s | measure %s", domain, measure), indent = 1)

      sql <- SqlRender::loadRenderTranslateSql(
        sqlFilename = "ComputeOverallCost.sql",
        packageName = "OdysseusCostModule",
        dbms = attr(connection, "dbms"),
        cdm_database_schema = cdmDatabaseSchema,
        domain_id = domain,
        domain_table = domains[[domain]]$table,
        domain_date_column = domains[[domain]]$dateColumn,
        domain_id_column = domains[[domain]]$idColumn,
        cost_measure = measure,
        exclude_negative = if (excludeNegativeCosts) "TRUE" else "FALSE",
        tempEmulationSchema = tempEmulationSchema,
        warnOnMissingParameters = FALSE
      )
      DatabaseConnector::executeSql(connection, sql)
    }
  }

  .ocm_done("Overall cost computation complete")

  invisible(NULL)
}
