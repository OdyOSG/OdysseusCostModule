#' Compute Disease-Related Medical Costs
#'
#' Computes costs for encounters associated with a specific disease.
#' Follows methodology from Samant et al. (2024):
#' - Includes Inpatient/Outpatient/ED claims with diagnosis in Primary or Secondary position.
#' - Excludes zero/negative costs.
#' - Excludes Drug costs by default.
#'
#' @param connection A DatabaseConnector connection object
#' @param cdmDatabaseSchema Schema name where the CDM data resides
#' @param conceptSet A concept set expression in CIRCE format (list with `items` element or JSON string).
#'                   Example: list(items = list(list(concept = list(CONCEPT_ID = 201820), includeDescendants = TRUE)))
#' @param sourceTable Name of the temporary table to store the results (default: "#disease_cost")
#' @param costMeasures Character vector of cost measures to calculate (default: "total_charge").
#'                     All valid measures are iterated; results for each measure appear as separate
#'                     rows in the output table keyed by the `cost_measure` column.
#' @param excludeDomains Vector of cost domains to exclude (default: c("Drug"))
#' @param sessionPrefix A prefix to add to temporary table names to avoid collisions
#' @param tempEmulationSchema Schema for temporary tables (required for Oracle, PDW)
#'
#' @export
computeDiseaseRelatedCost <- function(
    connection,
    cdmDatabaseSchema,
    conceptSet,
    sourceTable = "#disease_cost",
    costMeasures = "total_charge",
    excludeDomains = c("Drug"),
    sessionPrefix = "",
    tempEmulationSchema = NULL) {
  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(cdmDatabaseSchema), length(cdmDatabaseSchema) == 1)
  stopifnot(all(costMeasures %in% .validCostMeasures()))

  .ocm_section("Disease-Related Costs")

  # Convert R vector of domains to SQL list string (e.g., 'Drug', 'Visit')
  if (is.null(excludeDomains) || length(excludeDomains) == 0) {
    excludedCostDomainsSql <- "''"
  } else {
    excludedCostDomainsSql <- paste0("'", excludeDomains, "'", collapse = ", ")
  }

  # Build concept set SQL from CIRCE expression
  diseaseSql <- buildConceptSetQuery(conceptSet, vocabularyDatabaseSchema = cdmDatabaseSchema)

  # Iterate over cost measures (consistent with computeOverallCost / computeCostByDomain)
  for (measure in costMeasures) {
    .ocm_step(sprintf("Measure %s", measure), indent = 1)

    sql <- SqlRender::loadRenderTranslateSql(
      sqlFilename = "DiseaseRelatedCost.sql",
      packageName = "OdysseusCostModule",
      dbms = attr(connection, "dbms"),
      cdm_database_schema = cdmDatabaseSchema,
      result_table = sourceTable,
      disease_concept_set_sql = diseaseSql,
      excluded_cost_domains = excludedCostDomainsSql,
      analysis_window = paste0(sessionPrefix, "aw"),
      cost_measure = measure,
      tempEmulationSchema = tempEmulationSchema
    )

    DatabaseConnector::executeSql(connection, sql)
  }

  .ocm_done("Disease-related cost computation complete")
}
