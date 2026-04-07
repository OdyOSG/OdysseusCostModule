#' Run All Cost Computations
#'
#' This function performs cost computations across different levels of analysis based on cohorts
#' in an OMOP CDM database.
#'
#' @param connection Active DatabaseConnector connection object. Either this parameter
#'                  or connectionDetails must be provided.
#' @param connectionDetails DatabaseConnector connection details object. Either this parameter
#'                         or connection must be provided.
#' @param cdmDatabaseSchema Schema name for the CDM database containing patient data.
#' @param cohortDatabaseSchema Schema name containing the cohort table.
#' @param cohortTable Name of the cohort table for the analysis.
#' @param cohortIds Integer vector of cohort IDs to include in the analysis. Defaults to 13.
#' @param workDatabaseSchema Schema for storing result tables. Defaults to cohortDatabaseSchema.
#' @param tempEmulationSchema Schema for temp table emulation on database platforms that
#'                           require it (e.g., Oracle, BigQuery).
#' @param window List with elements defining the analysis time window:
#'              - startWith: Either "start" or "end" of cohort
#'              - startOffset: Days offset from startWith point (can be negative)
#'              - endWith: Either "start" or "end" of cohort
#'              - endOffset: Days offset from endWith point (can be negative)
#' @param costMeasures Character vector of cost measures to compute.
#'                    Valid options include "total_charge", "total_cost", "total_paid",
#'                    "paid_by_payer", "paid_by_patient", "paid_patient_copay",
#'                    "paid_patient_coinsurance", "paid_patient_deductible".
#' @param conceptSets Named list of concept set expressions in CIRCE format.
#'                   Each element must be a list with an `items` element (or JSON string),
#'                   where each item has a `concept` list with `CONCEPT_ID` and optional flags.
#'                   Example:
#'                   \preformatted{
#'                   list(
#'                     diabetes = list(items = list(
#'                       list(concept = list(CONCEPT_ID = 201820), includeDescendants = TRUE)
#'                     )),
#'                     hypertension = list(items = list(
#'                       list(concept = list(CONCEPT_ID = 316866), includeDescendants = TRUE)
#'                     ))
#'                   )
#'                   }
#' @param which Character vector specifying which analyses to run:
#'             - "overall": Overall cost metrics across the entire cohort
#'             - "domain": Cost broken down by domain
#'             - "conceptSet": Cost associated with specific concept sets
#' @param domainsToUse (Optional) Character vector of domains to include in domain-level analysis.
#' @param resultTables Names of temporary tables where results will be stored.
#' @param excludeNegativeCosts Logical; if TRUE, filters out negative cost values from analysis.
#' @param currencyExchangeTable (Future) Table name for currency conversion.
#' @param targetCurrencyConceptId (Future) Target currency concept ID for conversion.
#' @param excludeZeroCostPatients Logical; if TRUE, excludes patients with zero costs from the analysis.
#' @return A list containing the results data frames from the specified analyses.
#'
#' @details
#' This function runs a series of cost computations for a cohort. It processes the data in several steps:
#' 1. Creates analysis windows based on cohort entry/exit dates
#' 2. Computes person-time for normalization
#' 3. Runs selected analyses (overall, by domain, by concept set)
#' 4. Computes statistics on the cost results
#'
#' The function creates temporary tables during execution and cleans them up before returning.
#' Cost measures represent different aspects of healthcare costs from the OMOP CDM cost table.
#'
#' @examples
#' \dontrun{
#' # Define connection details
#' connectionDetails <- DatabaseConnector::createConnectionDetails(
#'   dbms = "postgresql",
#'   server = "localhost/ohdsi",
#'   user = "postgres",
#'   password = "postgres"
#' )
#'
#' # Define analysis window (30 days after cohort start)
#' window <- list(
#'   startWith = "start",
#'   startOffset = 0,
#'   endWith = "start",
#'   endOffset = 30
#' )
#'
#' # Run overall and domain-level cost analysis
#' results <- runAllCosts(
#'   connectionDetails = connectionDetails,
#'   cdmDatabaseSchema = "cdm_synpuf",
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   window = window,
#'   costMeasures = c("total_charge", "total_paid"),
#'   which = c("overall", "domain")
#' )
#' }
#'
#' @export
runAllCosts <- function(
    connection = NULL,
    connectionDetails = NULL,
    cdmDatabaseSchema,
    cohortDatabaseSchema,
    cohortTable,
    cohortIds = 13,
    workDatabaseSchema = cohortDatabaseSchema,
    tempEmulationSchema = NULL,
    window,
    costMeasures = "total_charge",
    conceptSets = NULL,
    which = c("overall", "domain", "conceptSet"),
    resultTables = c("#c_metrics", "#c_distr"),
    domainsToUse = NULL,
    excludeNegativeCosts = TRUE,
    currencyExchangeTable = NULL,
    targetCurrencyConceptId = NULL,
    excludeZeroCostPatients = FALSE) {
  # Input validation
  if (is.null(connection) && is.null(connectionDetails)) {
    stop("Either connection or connectionDetails must be provided")
  }
  if (!is.null(connection) && !is.null(connectionDetails)) {
    warning("Both connection and connectionDetails provided; using connection")
  }

  stopifnot(is.character(cdmDatabaseSchema), length(cdmDatabaseSchema) == 1)
  stopifnot(is.character(cohortDatabaseSchema), length(cohortDatabaseSchema) == 1)
  stopifnot(is.character(cohortTable), length(cohortTable) == 1)
  .validateWindow(window)
  stopifnot(all(costMeasures %in% .validCostMeasures()))
  stopifnot(all(which %in% c("overall", "domain", "conceptSet")))
  stopifnot(is.logical(excludeNegativeCosts), length(excludeNegativeCosts) == 1)
  tablesList <- map_chr(which,~paste0("cost_results_", substr(.x, 1, 2)))
  names(tablesList) <- which

  if ("conceptSet" %in% which && is.null(conceptSets)) {
    stop("conceptSets must be provided when 'conceptSet' is included in 'which'")
  }

  .ocm_section("Odysseus Cost Module")
  .ocm_step(sprintf("Analyses: %s", paste(which, collapse = ", ")), indent = 1)
  .ocm_step(sprintf("Cost measures: %s", paste(costMeasures, collapse = ", ")), indent = 1)

  # Handle connection
  shouldDisconnect <- FALSE
  if (!is.null(connectionDetails)) {
    stopifnot(inherits(connectionDetails, "ConnectionDetails"))
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  } else {
    stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  }

  tryCatch(
    {
      # Create analysis windows
      .ocm_step("Creating analysis windows", indent = 1)
      .createAnalysisWindows(
        connection = connection,
        cdmDatabaseSchema = cdmDatabaseSchema,
        cohortDatabaseSchema = cohortDatabaseSchema,
        cohortTable = cohortTable,
        cohortIds = cohortIds,
        window = window,
        tempEmulationSchema = tempEmulationSchema

      )

      # Compute person-time for normalization
      .ocm_step("Computing person-time denominators", indent = 1)
      .calculatePersonTime(
        connection = connection,
        tempEmulationSchema = tempEmulationSchema

      )

      # Overall cost
      if ("overall" %in% which) {
        computeOverallCost(
          connection = connection,
          cdmDatabaseSchema = cdmDatabaseSchema,
          workDatabaseSchema = workDatabaseSchema,
          tempEmulationSchema = tempEmulationSchema,
          costMeasures = costMeasures,
          excludeNegativeCosts = TRUE,
          sourceTable = tablesList[["overall"]],
          excludeZeroCostPatients = excludeZeroCostPatients
        )
      }
      # Domain cost
      if ("domain" %in% which) {
        computeCostByDomain(
          connection = connection,
          cdmDatabaseSchema = cdmDatabaseSchema,
          workDatabaseSchema = workDatabaseSchema,
          tempEmulationSchema = tempEmulationSchema,
          costMeasures = costMeasures,
          excludeNegativeCosts = excludeNegativeCosts,
          sourceTable = tablesList[["domain"]],
          domainsToUse = domainsToUse
        )
      }
      # Concept-set cost
      if ("conceptSet" %in% which && !is.null(conceptSets)) {
        computeCostByConceptSet(
          connection = connection,
          cdmDatabaseSchema = cdmDatabaseSchema,
          workDatabaseSchema = workDatabaseSchema,
          tempEmulationSchema = tempEmulationSchema,
          conceptSets = conceptSets,
          costMeasures = costMeasures,
          excludeNegativeCosts = excludeNegativeCosts,
          sourceTable = tablesList[["conceptSet"]]
        )
      }
    },
    error = function(e) {
      stop("Error during CostModule computation: ", e$message)
    }
  )
  invisible(lapply(tablesList, function(x) {
    computeCostStatistics(
      connection = connection,
      workDatabaseSchema = workDatabaseSchema,
      tempEmulationSchema = tempEmulationSchema,
      sourceTable = x,
      resultTables = resultTables
    )
  }))

  results <- lapply(
    resultTables,
    function(x) {
      df <- DatabaseConnector::renderTranslateQuerySql(
        connection,
        sql = sprintf("SELECT * FROM #%s;", x),
        tempEmulationSchema = tempEmulationSchema
      )
      colnames(df) <- tolower(colnames(df))
      df
    }
  )



  # Clean up temp tables
  .dropTempTables(
    connection,
    tablesToDrop = c(
      unlist(resultTables),
      unlist(tablesList)
    ),
    tempEmulationSchema = tempEmulationSchema,
    sessionPrefix = sessionPrefix
  )

  .ocm_done("Odysseus Cost Module computation complete")

  return(results)
}
