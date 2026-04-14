#' Compute Cost by Concept Set
#'
#' Computes healthcare costs for one or more CIRCE-format concept sets,
#' stratified by OMOP CDM domain and cost measure.
#' Results are written to a temporary (or permanent) database table for
#' downstream analysis.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param cdmDatabaseSchema Character string.
#'   Fully qualified schema name (e.g., \code{"cdm_v5.dbo"}) containing the
#'   OMOP CDM tables (\code{cost}, domain tables, and vocabulary tables).
#' @param workDatabaseSchema Character string.
#'   Fully qualified schema name where intermediate or permanent result
#'   tables may be created.
#' @param tempEmulationSchema Character string or \code{NULL} (default).
#'   Schema used for temporary-table emulation on database platforms that do
#'   not natively support temp tables (e.g., Oracle, BigQuery).
#'   Passed through to
#'   \code{\link[SqlRender]{loadRenderTranslateSql}} and
#'   \code{\link[DatabaseConnector]{executeSql}}.
#' @param conceptSets A \emph{named} list of concept-set expressions in
#'   CIRCE format.
#'   Each element must be a list containing an \code{items} element (or a
#'   JSON string that can be parsed to one).
#'   Every item must include a \code{concept} list with at least a numeric
#'   \code{CONCEPT_ID}.
#'   Optional per-item flags:
#'   \describe{
#'     \item{\code{includeDescendants}}{Logical.
#'       Include descendant concepts in the vocabulary hierarchy.}
#'     \item{\code{includeMapped}}{Logical.
#'       Include concepts mapped from non-standard vocabularies.}
#'     \item{\code{isExcluded}}{Logical.
#'       Exclude this concept (and optionally its descendants) from the
#'       set.}
#'   }
#'   Example:
#'   \preformatted{
#'   list(
#'     diabetes = list(items = list(
#'       list(concept = list(CONCEPT_ID = 201820),
#'            includeDescendants = TRUE),
#'       list(concept = list(CONCEPT_ID = 433962))
#'     )),
#'     hypertension = list(items = list(
#'       list(concept = list(CONCEPT_ID = 316866),
#'            includeDescendants = TRUE)
#'     ))
#'   )
#'   }
#' @param costMeasures Character vector of cost columns to aggregate.
#'   Defaults to \code{"total_charge"}.
#'   Valid values are those returned by \code{.validCostMeasures()}:
#'   \code{"total_charge"}, \code{"total_cost"}, \code{"total_paid"},
#'   \code{"paid_by_payer"}, \code{"paid_by_patient"},
#'   \code{"paid_patient_copay"}, \code{"paid_patient_coinsurance"}, and
#'   \code{"paid_patient_deductible"}.
#' @param sourceTable Character string.
#'   Name of the table that will hold the computed results.
#'   Defaults to \code{"#cost_by_concept_set"} (a temporary table).
#'   Supply a fully qualified name (e.g.,
#'   \code{"work_schema.cost_by_concept_set"}) to persist the output.
#' @param excludeNegativeCosts Logical.
#'   If \code{TRUE} (default), rows with negative cost values are excluded
#'   from the aggregation.
#' @param domainsToUse Character vector of OMOP CDM domain names to
#'   include in the analysis, or \code{NULL} (default) to iterate over all
#'   domains in the OMOP CDM model: \code{"Condition"},
#'   \code{"Drug"}, \code{"Procedure"}, \code{"Device"},
#'   \code{"Measurement"}, \code{"Observation"}, \code{"Visit"}.
#'   Supplying a subset reduces the number of SQL iterations and focuses
#'   the cost attribution on clinically relevant domains.
#' @param sessionPrefix Character string.
#'   Prefix appended to internal temporary table names used by this function
#'   (for example \code{#<sessionPrefix>concept_sets}).
#'   Defaults to \code{""}.
#'
#' @return Called for its side effect.
#'   The function creates (or replaces) the table specified by
#'   \code{sourceTable} in the database and returns \code{invisible(NULL)}.
#'   Progress messages are emitted via the internal messaging system
#'   (see \code{.ocm_message()}).
#'
#' @details
#' \subsection{Processing pipeline}{
#' \enumerate{
#'   \item \strong{Concept-set resolution} — Each element of
#'     \code{conceptSets} is converted to SQL via
#'     \code{\link{buildConceptSetQueries}} and materialised into a
#'     temporary lookup table (\code{#<sessionPrefix>concept_sets}) via
#'     \code{\link{createConceptSetTempTable}}.
#'     Empty queries are silently dropped; an error is raised if all
#'     queries are empty.
#'   \item \strong{Domain \eqn{\times}{x} measure \eqn{\times}{x}
#'     concept-set iteration} — For every combination of OMOP CDM domain,
#'     cost measure in
#'     \code{costMeasures}, and concept-set name, the parameterised SQL
#'     template \file{ComputeCostByConceptSet.sql} is rendered, translated
#'     for the target DBMS, and executed.
#'     The template joins against the materialised concept-set temp table
#'     rather than embedding inline SQL.
#'   \item \strong{Cleanup} — The concept-set lookup temp table is dropped
#'     after all iterations complete.
#'   \item \strong{Output} — All domain/measure/concept-set results are
#'     accumulated in \code{sourceTable}.
#' }
#' }
#'
#' \subsection{SQL template parameters}{
#' The following substitution tokens are passed to
#' \code{\link[SqlRender]{loadRenderTranslateSql}}:
#' \tabular{ll}{
#'   \code{cdm_database_schema}    \tab \code{cdmDatabaseSchema}                       \cr
#'   \code{work_database_schema}   \tab \code{workDatabaseSchema}                      \cr
#'   \code{concept_set_table}      \tab Name of the materialised concept-set temp table \cr
#'   \code{concept_set_name}       \tab Current concept-set label                       \cr
#'   \code{domain_name}            \tab Current domain name                             \cr
#'   \code{domain_id}              \tab Current domain name (used as identifier)        \cr
#'   \code{domain_table}           \tab CDM table for the domain                        \cr
#'   \code{domain_date_column}     \tab Date column in the domain table                 \cr
#'   \code{domain_id_column}       \tab Primary-key column in the domain table          \cr
#'   \code{domain_concept_column}  \tab Concept column in the domain table              \cr
#'   \code{cost_measure}           \tab Current cost measure column name                \cr
#'   \code{cost_by_concept_set}    \tab \code{sourceTable}                              \cr
#'   \code{analysis_window}        \tab \code{paste0(sessionPrefix, "aw")}              \cr
#'   \code{exclude_negative}       \tab \code{"TRUE"} or \code{"FALSE"}                 \cr
#'   \code{cpi_adjustment}         \tab \code{"FALSE"} (CPI adjustment disabled)        \cr
#' }
#' }
#'
#' \subsection{Concept-set format}{
#' Concept sets follow the CIRCE JSON specification but are supplied as
#' native R lists.
#' Resolution to SQL is handled entirely in R by
#' \code{\link{buildConceptSetQueries}}; neither \pkg{CirceR} nor a Java
#' runtime is required.
#' }
#'
#' @section Errors:
#' \itemize{
#'   \item Stops if \code{conceptSets} is \code{NULL} or has length zero.
#'   \item Stops if every concept set resolves to an empty SQL query.
#' }
#'
#' @seealso
#' \code{\link{buildConceptSetQueries}} (and
#'   \code{\link{buildConceptSetQuery}}) for concept-set SQL generation,
#' \code{\link{createConceptSetTempTable}} for materialising concept sets,
#' \code{.validCostMeasures()} for the full list of recognised cost
#'   columns,
#' \code{.getDomainConceptColumn()} for domain-to-column mapping,
#' \code{\link[SqlRender]{loadRenderTranslateSql}},
#' \code{\link[DatabaseConnector]{executeSql}}.
#'
#' @examples
#' \dontrun{
#' library(DatabaseConnector)
#'
#' conn <- connect(
#'   dbms     = "postgresql",
#'   server   = "localhost/ohdsi",
#'   user     = "user",
#'   password = "pass"
#' )
#'
#' conceptSets <- list(
#'   diabetes = list(items = list(
#'     list(concept = list(CONCEPT_ID = 201820),
#'          includeDescendants = TRUE),
#'     list(concept = list(CONCEPT_ID = 433962))
#'   )),
#'   hypertension = list(items = list(
#'     list(concept = list(CONCEPT_ID = 316866),
#'          includeDescendants = TRUE)
#'   ))
#' )
#'
#' computeCostByConceptSet(
#'   connection           = conn,
#'   cdmDatabaseSchema    = "cdm_v5",
#'   workDatabaseSchema   = "scratch",
#'   conceptSets          = conceptSets,
#'   costMeasures         = c("total_charge", "paid_by_payer"),
#'   excludeNegativeCosts = TRUE
#' )
#'
#' result <- querySql(conn, "SELECT * FROM #cost_by_concept_set;")
#' head(result)
#'
#' disconnect(conn)
#' }
#'
#' @export
computeCostByConceptSet <- function(
    connection,
    cdmDatabaseSchema,
    workDatabaseSchema,
    tempEmulationSchema = NULL,
    conceptSets,
    costMeasures = "total_charge",
    sourceTable = "#cost_by_concept_set",
  excludeNegativeCosts = TRUE,
  domainsToUse = NULL,
  sessionPrefix = "") {
  .ocm_section("Concept Set Costs")
  # --- Validate concept sets ----------------------------------------------
  if (is.null(conceptSets) || length(conceptSets) == 0) {
    stop("conceptSets must be provided and contain at least one concept set",
         call. = FALSE)
  }
  # --- Validate domainsToUse ----------------------------------------------
  allDomains <- getCostDomains()
  if (!is.null(domainsToUse)) {
    bad <- setdiff(domainsToUse, names(allDomains))
    if (length(bad)) {
      stop(sprintf(
        "domainsToUse contains invalid domain(s): %s.\nValid: %s",
        paste(bad, collapse = ", "),
        paste(names(allDomains), collapse = ", ")
      ), call. = FALSE)
    }
  }
  # --- Build & materialise concept-set SQL --------------------------------
  csQueries <- buildConceptSetQueries(
    conceptSetList           = conceptSets,
    conceptSetNames          = names(conceptSets),
    vocabularyDatabaseSchema = cdmDatabaseSchema
  )
  csQueries <- Filter(function(x) is.character(x) && nchar(x) > 0, csQueries)

  if (length(csQueries) == 0) {
    stop("All concept sets resolved to empty queries", call. = FALSE)
  }

  conceptSetTempTable <- "#temp_cs_table"

  createConceptSetTempTable(
    connection               = connection,
    csQueries                = csQueries,
    vocabularyDatabaseSchema = cdmDatabaseSchema,
    tempEmulationSchema      = tempEmulationSchema
  )

  # Ensure cleanup on exit (even if an error occurs downstream)
  on.exit({
    tryCatch(
      DatabaseConnector::renderTranslateExecuteSql(
        connection          = connection,
        sql                 = sprintf(
          "IF OBJECT_ID('tempdb..%s', 'U') IS NOT NULL DROP TABLE %s;",
          conceptSetTempTable, conceptSetTempTable
        ),
        tempEmulationSchema = tempEmulationSchema
      ),
      error = function(e) {
        warning(sprintf("Could not drop %s: %s", conceptSetTempTable, e$message),
                call. = FALSE)
      }
    )
  }, add = TRUE)

  # --- Iterate: domain x measure x concept set ----------------------------

  domains     <- getCostDomains()
  if (!is.null(domainsToUse)) {
    domains <- domains[names(domains) %in% domainsToUse]
  }
  csNames     <- names(csQueries)
  nTotal      <- length(domains) * length(costMeasures) * length(csNames)
  nProcessed  <- 0L

  for (domain in names(domains)) {
    domainCfg <- domains[[domain]]

    for (measure in costMeasures) {
      for (csName in csNames) {
        nProcessed <- nProcessed + 1L
        .ocm_step(
          sprintf("[%d/%d] %s | %s | %s", nProcessed, nTotal, csName, domain, measure),
          indent = 1
        )

        sql <- SqlRender::loadRenderTranslateSql(
          sqlFilename           = "ComputeCostByConceptSet.sql",
          packageName           = "OdysseusCostModule",
          dbms                  = attr(connection, "dbms"),
          cdm_database_schema   = cdmDatabaseSchema,
          domain_id             = domain,
          domain_table          = domainCfg$table,
          domain_date_column    = domainCfg$dateColumn,
          domain_id_column      = domainCfg$idColumn,
          domain_concept_column = .getDomainConceptColumn(domain),
          cost_measure          = measure,
          exclude_negative      = if (excludeNegativeCosts) "TRUE" else "FALSE",
          tempEmulationSchema   = tempEmulationSchema
        )

        DatabaseConnector::executeSql(connection, sql)
      }
    }
  }

  .ocm_done("Concept set cost computation complete")
  invisible(NULL)
}
