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
#' @param sourceTable Name of the table where the overall cost results will be stored (default: "#overall_cost")
#' @param excludeZeroCostPatients Logical flag indicating whether to exclude patients whose total
#'                                cost for the entire analysis window sums to zero (default: FALSE).
#' @param outlierMethod Method used for handling outliers based on person-level total cost.
#'                      Options are "none" or "person_total_quantile" (default: "none").
#' @param outlierUpperQuantile If `outlierMethod` is 'person_total_quantile', the upper percentile
#'                             to use as the threshold for trimming or winsorizing (default: 0.995).
#' @param outlierMinPersons Minimum number of persons required in a stratum (cohort + cost measure)
#'                          to perform quantile-based outlier trimming (default: 100).
#' @param winsorizeInsteadOfDelete Logical. If TRUE and trimming is performed, costs above the quantile
#'                                 are capped at the threshold value (winsorization). If FALSE, all
#'                                 cost records for the outlier person/stratum are deleted (default: FALSE).
#'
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
#' # Compute total cost, exclude zero-cost patients, and winsorize outliers at 99th percentile
#' computeOverallCost(
#'   connection = connection,
#'   cdmDatabaseSchema = "cdm_schema",
#'   workDatabaseSchema = "work_schema",
#'   costMeasures = "total_cost",
#'   excludeZeroCostPatients = TRUE,
#'   outlierMethod = "person_total_quantile",
#'   outlierUpperQuantile = 0.99,
#'   winsorizeInsteadOfDelete = TRUE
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
    excludeNegativeCosts = TRUE,
    sourceTable = "#overall_cost",
    excludeZeroCostPatients = FALSE,
    outlierMethod = c("none", "person_total_quantile"),
    outlierUpperQuantile = 0.995,
    outlierMinPersons = 100,
    winsorizeInsteadOfDelete = FALSE) {
  outlierMethod <- match.arg(outlierMethod)

  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(cdmDatabaseSchema), length(cdmDatabaseSchema) == 1)
  stopifnot(is.character(workDatabaseSchema), length(workDatabaseSchema) == 1)
  stopifnot(all(costMeasures %in% .validCostMeasures()))
  stopifnot(is.logical(excludeNegativeCosts), length(excludeNegativeCosts) == 1)
  stopifnot(is.numeric(outlierUpperQuantile), outlierUpperQuantile >= 0.5, outlierUpperQuantile <= 1)
  stopifnot(is.numeric(outlierMinPersons), outlierMinPersons >= 1)
  stopifnot(is.logical(winsorizeInsteadOfDelete), length(winsorizeInsteadOfDelete) == 1)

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
        work_database_schema = workDatabaseSchema,
        domain_id = domain,
        domain_table = domains[[domain]]$table,
        domain_date_column = domains[[domain]]$dateColumn,
        domain_id_column = domains[[domain]]$idColumn,
        cost_measure = measure,
        exclude_negative = if (excludeNegativeCosts) "TRUE" else "FALSE",
        tempEmulationSchema = tempEmulationSchema,
        overall_cost = sourceTable,
        analysis_window = "#an_window",
        cpi_adjustment = "FALSE",
        warnOnMissingParameters = FALSE
      )
      DatabaseConnector::executeSql(connection, sql)
    }
  }

  # 2) Exclude zero-cost patients (if desired)
  if (excludeZeroCostPatients) {
    .ocm_step("Removing zero-cost patients from the analysis window", indent = 1)
    DatabaseConnector::renderTranslateExecuteSql(
      connection = connection,
      sql = "
      DELETE FROM @analysis_window
      WHERE EXISTS (
        SELECT 1
        FROM @overall_cost oc
        WHERE oc.cohort_definition_id = #@analysis_window.cohort_definition_id
          AND oc.subject_id = #@analysis_window.person_id
          AND oc.cost_value = 0
      );",
      work_database_schema = workDatabaseSchema,
      overall_cost = sourceTable,
      analysis_window = "#an_window"
    )
  }

  # 3) Outlier trimming (post-processing on @overall_cost)
  if (outlierMethod == "person_total_quantile") {
    .ocm_step(
      sprintf(
        "Applying outlier handling at quantile %.3f (%s)",
        outlierUpperQuantile,
        if (winsorizeInsteadOfDelete) "winsorize" else "delete"
      ),
      indent = 1
    )
    .trimPersonTotalQuantile(
      connection = connection,
      workDatabaseSchema = workDatabaseSchema,
      overallCostTable = sourceTable,
      outlierUpperQuantile = outlierUpperQuantile,
      outlierMinPersons = outlierMinPersons,
      winsorizeInsteadOfDelete = winsorizeInsteadOfDelete,
      tempEmulationSchema = tempEmulationSchema
    )
  }

  .ocm_done("Overall cost computation complete")

  invisible(NULL)
}
