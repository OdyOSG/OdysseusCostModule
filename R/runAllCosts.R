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
#' @param window **Deprecated in favour of \code{windows}.**
#'   A single window specification (a list with \code{startWith},
#'   \code{startOffset}, \code{endWith}, \code{endOffset}).  Kept for
#'   backward compatibility; when both \code{window} and \code{windows}
#'   are supplied, \code{windows} takes precedence.
#' @param windows A \emph{named} list of window specifications, each a
#'   list with elements \code{startWith}, \code{startOffset},
#'   \code{endWith}, \code{endOffset}.
#'   A single (unnamed) window list is also accepted and automatically
#'   wrapped.
#'   Default: \code{NULL} (falls back to \code{window}).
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
#' @param conceptSetDomains (Optional) Character vector of domains to search within when
#'                         computing concept-set costs. \code{NULL} (default) searches all
#'                         available domains. Valid values are the OMOP CDM domain names
#'                         (e.g. \code{"Drug"}, \code{"Condition"}).
#' @param excludeNegativeCosts Logical; if TRUE, filters out negative cost values from analysis.
#' @param currencyExchangeTable (Future) Table name for currency conversion.
#' @param targetCurrencyConceptId (Future) Target currency concept ID for conversion.
#' @param excludeZeroCostPatients Logical; if TRUE, excludes patients with zero costs from the analysis.
#' @param aggregateResults Logical; if TRUE (default), returns aggregated statistics;
#'   otherwise returns raw cost rows.
#' @return A list containing the results data frames from the specified analyses.
#'
#' @details
#' This function runs a series of cost computations for a cohort. It processes the data in several steps:
#' 1. Creates analysis windows based on cohort entry/exit dates
#' 2. Computes person-time for normalization
#' 3. Runs selected analyses (overall, by domain, by concept set)
#' 4. Computes statistics on the cost results
#'
#' Multiple analysis windows can be specified via the \code{windows} parameter.
#' Each window is identified by its list name and results include a
#' \code{window_id} column so that you can distinguish between windows.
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
#' # Single window (backward compatible)
#' window <- list(
#'   startWith = "start",
#'   startOffset = 0,
#'   endWith = "start",
#'   endOffset = 30
#' )
#'
#' results <- runAllCosts(
#'   connectionDetails = connectionDetails,
#'   cdmDatabaseSchema = "cdm_synpuf",
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   window = window,
#'   costMeasures = c("total_charge", "total_paid"),
#'   which = c("overall", "domain")
#' )
#'
#' # Multiple windows
#' windows <- list(
#'   baseline    = list(startWith = "start", startOffset = -365,
#'                      endWith   = "start", endOffset   = -1),
#'   first_year  = list(startWith = "start", startOffset = 0,
#'                      endWith   = "start", endOffset   = 365),
#'   full_cohort = list(startWith = "start", startOffset = 0,
#'                      endWith   = "end",   endOffset   = 0)
#' )
#'
#' results <- runAllCosts(
#'   connectionDetails = connectionDetails,
#'   cdmDatabaseSchema = "cdm_synpuf",
#'   cohortDatabaseSchema = "results",
#'   cohortTable = "cohort",
#'   windows = windows,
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
    window = NULL,
    windows = NULL,
    costMeasures = "total_charge",
    conceptSets = NULL,
    which = c("overall", "domain", "conceptSet"),
    domainsToUse = NULL,
    conceptSetDomains = NULL,
    excludeNegativeCosts = TRUE,
    currencyExchangeTable = NULL,
    targetCurrencyConceptId = NULL,
    excludeZeroCostPatients = FALSE,
    aggregateResults = TRUE) {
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

  # Resolve windows: prefer `windows`, fall back to `window`
  if (!is.null(windows)) {
    windowList <- .normalizeWindows(windows)
  } else if (!is.null(window)) {
    windowList <- .normalizeWindows(window)
  } else {
    stop("Either 'window' or 'windows' must be provided.", call. = FALSE)
  }

  stopifnot(all(costMeasures %in% .validCostMeasures()))
  stopifnot(all(which %in% c("overall", "domain", "conceptSet")))
  stopifnot(is.logical(excludeNegativeCosts), length(excludeNegativeCosts) == 1)
  if ("conceptSet" %in% which && is.null(conceptSets)) {
    stop("conceptSets must be provided when 'conceptSet' is included in 'which'")
  }

  .ocm_section("Odysseus Cost Module")
  .ocm_step(sprintf("Analyses: %s", paste(which, collapse = ", ")), indent = 1)
  .ocm_step(sprintf("Cost measures: %s", paste(costMeasures, collapse = ", ")), indent = 1)
  .ocm_step(sprintf("Analysis windows: %s", paste(names(windowList), collapse = ", ")), indent = 1)

  # Handle connection
  if (!is.null(connectionDetails)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection), add = TRUE)
  }

  on.exit(
    .dropTempTables(
      connection = connection,
      tablesToDrop = c(
        "#cost_aw_tmp",
        "#person_time_tmp",
        "#overall_cost_tmp",
        "#result_cost_metrics_tmp",
        "#cost_dist_tmp"
      ),
      tempEmulationSchema = tempEmulationSchema
    ),
    add = TRUE,
    after = FALSE
  )

  tryCatch(
    {
      # Create analysis windows for all windows
      .ocm_step("Creating analysis windows", indent = 1)
      for (wName in names(windowList)) {
        .createAnalysisWindows(
          connection = connection,
          cdmDatabaseSchema = cdmDatabaseSchema,
          cohortDatabaseSchema = cohortDatabaseSchema,
          cohortTable = cohortTable,
          cohortIds = cohortIds,
          window = windowList[[wName]],
          windowId = wName,
          tempEmulationSchema = tempEmulationSchema
        )
      }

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
          excludeNegativeCosts = excludeNegativeCosts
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
          domainsToUse = conceptSetDomains
        )
      }
    },
    error = function(e) {
      stop("Error during CostModule computation: ", e$message)
    }
  )

  # ---- zero-cost exclusion (after all tiers, before stats) -----------------
  if (excludeZeroCostPatients) {
    .ocm_step("Removing zero-cost patients and zero-cost events", indent = 1)
    DatabaseConnector::renderTranslateExecuteSql(
      connection = connection,
      sql = "
      -- Patients whose TOTAL cost across ALL events/tiers is zero
      SELECT cohort_definition_id, window_id, subject_id
      INTO #zero_cost_pts
      FROM #overall_cost_tmp
      GROUP BY cohort_definition_id, window_id, subject_id
      HAVING SUM(cost_value) = 0;

      -- Remove their rows from cost results
      DELETE FROM #overall_cost_tmp
      WHERE EXISTS (
        SELECT 1 FROM #zero_cost_pts z
        WHERE z.cohort_definition_id = #overall_cost_tmp.cohort_definition_id
          AND z.window_id = #overall_cost_tmp.window_id
          AND z.subject_id = #overall_cost_tmp.subject_id
      );

      DROP TABLE #zero_cost_pts;

      -- Remove individual zero-cost event rows
      DELETE FROM #overall_cost_tmp WHERE cost_value = 0;",
      tempEmulationSchema = tempEmulationSchema
    )
  }

  if (!aggregateResults) {
    .ocm_message("Returning raw cost rows")
    results <- list(
      rawResults = DatabaseConnector::renderTranslateQuerySql(
        connection,
        sql = "SELECT * FROM #overall_cost_tmp;",
        tempEmulationSchema = tempEmulationSchema
      )
    )
    colnames(results$rawResults) <- tolower(colnames(results$rawResults))
  } else {
    .ocm_message("Computing cost metrics and statistics")
    computeCostStatistics(
      connection = connection,
      workDatabaseSchema = workDatabaseSchema,
      tempEmulationSchema = tempEmulationSchema
    )
    results <- setNames(
      lapply(c("#result_cost_metrics_tmp", "#cost_dist_tmp"), function(tbl) {
        df <- DatabaseConnector::renderTranslateQuerySql(
          connection,
          sql = "SELECT * FROM @table;",
          table = tbl,
          tempEmulationSchema = tempEmulationSchema
        )
        colnames(df) <- tolower(colnames(df))
        df
      }),
      c("costMetrics", "costDistribution")
    )
  }

  # ---- enrich results with window range info -------------------------------
  windowInfo <- data.frame(
    window_id     = names(windowList),
    start_with    = vapply(windowList, `[[`, character(1), "startWith"),
    start_offset  = vapply(windowList, `[[`, numeric(1),  "startOffset"),
    end_with      = vapply(windowList, `[[`, character(1), "endWith"),
    end_offset    = vapply(windowList, `[[`, numeric(1),  "endOffset"),
    stringsAsFactors = FALSE
  )
  for (nm in names(results)) {
    if (is.data.frame(results[[nm]]) && "window_id" %in% colnames(results[[nm]])) {
      results[[nm]] <- merge(results[[nm]], windowInfo, by = "window_id", sort = FALSE)
    }
  }

  .ocm_done("Odysseus Cost Module computation complete")

  return(results)
}
