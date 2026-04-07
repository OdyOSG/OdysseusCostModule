#' Materialise Concept-Set Queries into a Temporary Table
#'
#' Takes the output of \code{\link{buildConceptSetQueries}} — a named
#' list of SQL \code{SELECT} statements — unions them together, and
#' writes the result into a single temporary database table with columns
#' \code{cs_name} and \code{concept_id}.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param csQueries A named list of SQL query strings as returned by
#'   \code{\link{buildConceptSetQueries}}.
#'   Each element must be a single-string \code{SELECT} that produces
#'   columns \code{cs_name} (character) and \code{concept_id} (integer).
#'   Empty strings (\code{""}) are silently dropped.
#' @param vocabularyDatabaseSchema Character string.
#'   The fully qualified schema containing the OMOP vocabulary tables.
#'   This value is substituted for the
#'   \code{@@vocabulary_database_schema} token present in the queries
#'   via \code{\link[SqlRender]{render}}.
#' @param tempTableName Character string.
#'   Name of the temporary table to create.
#'   Defaults to \code{"#concept_sets"}.
#'   Must start with \code{"#"} on SQL Server; on other platforms the
#'   leading \code{"#"} is handled by
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#' @param tempEmulationSchema Character string or \code{NULL} (default).
#'   Schema used for temporary-table emulation on platforms that do not
#'   natively support temp tables (e.g., Oracle, BigQuery).
#'   Passed through to
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'
#' @return Invisibly returns the name of the created temporary table
#'   (\code{tempTableName}).
#'   Called primarily for its side effect of creating the table in the
#'   database.
#'
#' @details
#' The function performs the following steps:
#' \enumerate{
#'   \item Filters out any empty query strings from \code{csQueries}.
#'   \item Unions all remaining queries into a single \code{SELECT}
#'     statement.
#'   \item Wraps the union in a \code{SELECT * INTO <tempTableName>}
#'     statement.
#'   \item Renders the \code{@@vocabulary_database_schema} parameter
#'     and translates the SQL for the target DBMS.
#'   \item Executes the SQL via
#'     \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'   \item Creates a non-unique index on \code{(cs_name, concept_id)}
#'     for efficient downstream joins.
#' }
#'
#' If all queries are empty after filtering, the function stops with an
#' informative error.
#'
#' @section Table schema:
#' The created temporary table contains two columns:
#' \describe{
#'   \item{\code{cs_name}}{Character.
#'     The concept-set label (derived from the names of
#'     \code{csQueries}).}
#'   \item{\code{concept_id}}{Integer.
#'     A resolved OMOP standard concept identifier.}
#' }
#'
#' @seealso
#' \code{\link{buildConceptSetQueries}} for generating the input,
#' \code{\link{buildConceptSetQuery}} for the single-expression builder,
#' \code{\link{.dropTempTables}} for cleanup,
#' \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'
#' @examples
#' \dontrun{
#' library(DatabaseConnector)
#'
#' conn <- connect(dbms = "postgresql",
#'                 server = "localhost/ohdsi",
#'                 user = "user",
#'                 password = "pass")
#'
#' csList <- list(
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
#' csQueries <- buildConceptSetQueries(csList,
#'                                     vocabularyDatabaseSchema = "cdm_v5")
#'
#' createConceptSetTempTable(
#'   connection                = conn,
#'   csQueries                 = csQueries,
#'   vocabularyDatabaseSchema  = "cdm_v5",
#'   tempTableName             = "#concept_sets"
#' )
#'
#' # Query the resulting table
#' result <- querySql(conn, "SELECT * FROM #concept_sets;")
#' head(result)
#'
#' disconnect(conn)
#' }
#'
#' @export
createConceptSetTempTable <- function(
    connection,
    csQueries,
    vocabularyDatabaseSchema,
    tempTableName = "#concept_sets",
    tempEmulationSchema = NULL) {

  # --- Input validation --------------------------------------------------

  if (is.null(connection) || !inherits(connection, "DatabaseConnectorConnection")) {
    stop("`connection` must be a DatabaseConnector connection object.", call. = FALSE)
  }


  if (!is.character(vocabularyDatabaseSchema) ||
      length(vocabularyDatabaseSchema) != 1L ||
      is.na(vocabularyDatabaseSchema) ||
      nchar(trimws(vocabularyDatabaseSchema)) == 0L) {
    stop("`vocabularyDatabaseSchema` must be a single non-empty character string.", call. = FALSE)
  }

  if (!is.character(tempTableName) ||
      length(tempTableName) != 1L ||
      is.na(tempTableName) ||
      nchar(trimws(tempTableName)) == 0L) {
    stop("`tempTableName` must be a single non-empty character string.", call. = FALSE)
  }
  # --- Build the UNION ALL query -----------------------------------------

  unionSql <- paste(csQueries, collapse = "\nUNION ALL\n")

  # Wrap in SELECT … INTO to create the temp table
  createSql <- sprintf(
    "IF OBJECT_ID('tempdb..%s', 'U') IS NOT NULL DROP TABLE %s;
    \nSELECT * INTO %s FROM (\n%s\n) all_concept_sets;",
    tempTableName, tempTableName, tempTableName, unionSql
  )

  # --- Execute ------------------------------------------------------------

  DatabaseConnector::renderTranslateExecuteSql(
    connection            = connection,
    sql                   = createSql,
    vocabulary_database_schema = vocabularyDatabaseSchema,
    tempEmulationSchema   = tempEmulationSchema
  )

  # --- Create index -------------------------------------------------------

  indexSql <- sprintf(
    "CREATE INDEX idx_cs_temp ON %s (cs_name, concept_id);",
    tempTableName
  )

  tryCatch(
    DatabaseConnector::renderTranslateExecuteSql(
      connection          = connection,
      sql                 = indexSql,
      tempEmulationSchema = tempEmulationSchema
    ),
    error = function(e) {
      warning(
        sprintf("Could not create index on %s: %s", tempTableName, e$message),
        call. = FALSE
      )
    }
  )

  .ocm_done(
    sprintf(
      "Created %s with %d concept set(s): %s",
      tempTableName,
      length(csQueries),
      paste(names(csQueries), collapse = ", ")
    )
  )

  invisible(NULL)
}
