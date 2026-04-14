#' Execute a Cost Analysis from a Plan
#'
#' @description
#' Integrates \code{\link{planAnalysis}} with \code{\link{runAllCosts}} to
#' provide a single entry-point for the full cost-analysis pipeline.
#'
#' Workflow:
#' \enumerate{
#'   \item Call \code{\link{planAnalysis}} to build and validate a
#'     \code{CostAnalysisPlan}.
#'   \item Pass the plan together with connection and cohort parameters to
#'     \code{executeCostAnalysis}.
#'   \item The function unpacks the plan and delegates to
#'     \code{\link{runAllCosts}}, which creates analysis windows, computes
#'     person-time, runs the requested tiers, and returns either aggregated
#'     statistics or raw cost rows depending on \code{aggregateResults}.
#' }
#'
#' @param plan A \code{CostAnalysisPlan} object returned by
#'   \code{\link{planAnalysis}}.  Must be an object of that class; passing
#'   any other type raises an error.
#' @param connection Active \code{DatabaseConnector} connection object.
#'   Either this parameter or \code{connectionDetails} must be supplied.
#' @param connectionDetails A
#'   \code{\link[DatabaseConnector]{createConnectionDetails}} object.
#'   Either this parameter or \code{connection} must be supplied.
#' @param cdmDatabaseSchema Character string. Fully qualified schema name
#'   where the OMOP CDM tables reside (e.g. \code{"cdm_v5.dbo"}).
#' @param cohortDatabaseSchema Character string. Schema name where the
#'   cohort table is stored.
#' @param cohortTable Character string. Name of the cohort table.
#' @param cohortIds Integer vector of cohort IDs to include in the
#'   analysis.  Default: \code{13}.
#' @param workDatabaseSchema Character string. Schema used to store
#'   intermediate and result tables.  Defaults to
#'   \code{cohortDatabaseSchema}.
#' @param tempEmulationSchema Character string or \code{NULL} (default).
#'   Schema for temporary-table emulation on platforms that require it
#'   (e.g. Oracle, BigQuery).
#' @param aggregateResults Logical. When \code{TRUE} (default),
#'   \code{computeCostStatistics} is called after the cost computation
#'   and the function returns a named list with elements
#'   \code{costMetrics} and \code{costDistribution}.
#'   When \code{FALSE}, the raw event-level cost rows are returned instead
#'   in a single-element list named \code{rawResults} — useful for
#'   debugging or custom downstream aggregation.
#' @param window A named list that defines a single analysis time window.
#'   Kept for backward compatibility; use \code{windows} for multi-window
#'   analysis. If the plan contains \code{analysisWindows}, those take
#'   precedence.
#'   Required elements:
#'   \describe{
#'     \item{\code{startWith}}{Character, \code{"start"} or \code{"end"}.
#'       Cohort date that anchors the window start.}
#'     \item{\code{startOffset}}{Integer. Days to offset from
#'       \code{startWith} (negative values look before the anchor date).}
#'     \item{\code{endWith}}{Character, \code{"start"} or \code{"end"}.
#'       Cohort date that anchors the window end.}
#'     \item{\code{endOffset}}{Integer. Days to offset from
#'       \code{endWith}.}
#'   }
#' @param windows A \emph{named} list of window specifications for
#'   multi-window analysis. Each element is a list with
#'   \code{startWith}, \code{startOffset}, \code{endWith},
#'   \code{endOffset}. A single window is also accepted.
#'   If the plan contains \code{analysisWindows}, those take precedence.
#'
#' @return A named list of data frames as returned by
#'   \code{\link{runAllCosts}}.  The exact elements depend on which tiers
#'   are enabled in the plan:
#'   \describe{
#'     \item{\code{costMetrics}}{Summary cost statistics (mean, median,
#'       percentiles, PPPY, PPPM) for each enabled tier / measure
#'       combination.  Present when \code{aggregateResults = TRUE} (the
#'       default in \code{runAllCosts}).}
#'     \item{\code{costDistribution}}{Histogram data for cost
#'       distributions.  Present when aggregation is enabled.}
#'     \item{\code{rawResults}}{Raw cost rows from the database.  Present
#'       when aggregation is disabled inside \code{runAllCosts}.}
#'   }
#'
#' @details
#' \code{executeCostAnalysis} is intentionally thin: it validates the
#' \code{plan} argument, then maps each field from the plan to the
#' corresponding parameter of \code{runAllCosts}.  All computational logic
#' stays in \code{runAllCosts} and the underlying \code{compute*()} helpers.
#'
#' Parameters that do not come from the plan (connection details, cohort
#' location, and the time window) must be provided directly to
#' \code{executeCostAnalysis}.
#'
#' @examples
#' \dontrun{
#' library(DatabaseConnector)
#'
#' # 1. Describe the connection
#' connectionDetails <- createConnectionDetails(
#'   dbms     = "postgresql",
#'   server   = "localhost/ohdsi",
#'   user     = "ohdsi",
#'   password = Sys.getenv("DB_PASSWORD")
#' )
#'
#' # 2. Define the time window (index date to 365 days after)
#' window <- list(
#'   startWith   = "start",
#'   startOffset = 0,
#'   endWith     = "start",
#'   endOffset   = 365
#' )
#'
#' # 3. Build the analysis plan
#' plan <- planAnalysis(
#'   useOverallCost = list(
#'     compute                 = TRUE,
#'     excludeZeroCostPatients = FALSE,
#'     excludeNegativeCosts    = TRUE,
#'     costMeasures            = c("total_charge", "total_cost")
#'   ),
#'   useDomainCost = list(
#'     compute              = TRUE,
#'     domainsToUse         = c("Drug", "Procedure", "Visit"),
#'     costMeasures         = c("total_charge", "total_cost"),
#'     excludeNegativeCosts = TRUE
#'   ),
#'   useConceptSetCost = list(
#'     compute      = TRUE,
#'     conceptSets  = list(
#'       diabetes = list(items = list(
#'         list(concept = list(CONCEPT_ID = 201820L),
#'              includeDescendants = TRUE)
#'       )),
#'       hypertension = list(items = list(
#'         list(concept = list(CONCEPT_ID = 316866L),
#'              includeDescendants = TRUE)
#'       ))
#'     ),
#'     costMeasures         = c("total_charge", "total_cost"),
#'     excludeNegativeCosts = TRUE
#'   )
#' )
#'
#' # 4a. Execute with aggregation (default) — returns costMetrics + costDistribution
#' results <- executeCostAnalysis(
#'   plan                 = plan,
#'   connectionDetails    = connectionDetails,
#'   cdmDatabaseSchema    = "cdm_synpuf",
#'   cohortDatabaseSchema = "results",
#'   cohortTable          = "cohort",
#'   cohortIds            = c(1L, 2L),
#'   window               = window
#' )
#'
#' head(results$costMetrics)
#' head(results$costDistribution)
#'
#' # 4b. Execute without aggregation — returns raw event-level rows
#' raw <- executeCostAnalysis(
#'   plan                 = plan,
#'   connectionDetails    = connectionDetails,
#'   cdmDatabaseSchema    = "cdm_synpuf",
#'   cohortDatabaseSchema = "results",
#'   cohortTable          = "cohort",
#'   cohortIds            = c(1L, 2L),
#'   window               = window,
#'   aggregateResults     = FALSE
#' )
#'
#' head(raw$rawResults)
#' }
#'
#' @seealso
#' \code{\link{planAnalysis}} to build the plan,
#' \code{\link{runAllCosts}} for the underlying computation,
#' \code{\link{computeOverallCost}},
#' \code{\link{computeCostByDomain}},
#' \code{\link{computeCostByConceptSet}}
#'
#' @export
executeCostAnalysis <- function(
    plan,
    connection          = NULL,
    connectionDetails   = NULL,
    cdmDatabaseSchema,
    cohortDatabaseSchema,
    cohortTable,
    cohortIds           = 13L,
    workDatabaseSchema  = cohortDatabaseSchema,
    tempEmulationSchema = NULL,
    aggregateResults    = TRUE,
    window              = NULL,
    windows             = NULL
) {
  # ---- validate plan ---------------------------------------------------------
  if (!inherits(plan, "CostAnalysisPlan")) {
    stop(
      "'plan' must be a CostAnalysisPlan object created by planAnalysis(). ",
      "Received: ", paste(class(plan), collapse = ", ")
    )
  }

  # ---- validate connection args ----------------------------------------------
  if (is.null(connection) && is.null(connectionDetails)) {
    stop("Either 'connection' or 'connectionDetails' must be provided.")
  }

  # ---- resolve windows -------------------------------------------------------
  # Prefer plan$analysisWindows, then `windows`, then `window`
  resolvedWindows <- windows
  resolvedWindow  <- window
  if (!is.null(plan$analysisWindows)) {
    resolvedWindows <- plan$analysisWindows
  }
  if (is.null(resolvedWindows) && is.null(resolvedWindow)) {
    stop("Analysis windows must be provided via plan$analysisWindows, 'windows', or 'window'.",
         call. = FALSE)
  }

  # ---- delegate to runAllCosts -----------------------------------------------
  runAllCosts(
    connection              = connection,
    connectionDetails       = connectionDetails,
    cdmDatabaseSchema       = cdmDatabaseSchema,
    cohortDatabaseSchema    = cohortDatabaseSchema,
    cohortTable             = cohortTable,
    cohortIds               = cohortIds,
    workDatabaseSchema      = workDatabaseSchema,
    tempEmulationSchema     = tempEmulationSchema,
    window                  = resolvedWindow,
    windows                 = resolvedWindows,
    which                   = plan$which,
    costMeasures            = plan$costMeasures,
    domainsToUse            = plan$domainsToUse,
    conceptSets             = plan$conceptSets,
    conceptSetDomains       = plan$conceptSetDomains,
    excludeNegativeCosts    = plan$excludeNegativeCosts,
    excludeZeroCostPatients = plan$excludeZeroCostPatients,
    aggregateResults        = aggregateResults
  )
}
