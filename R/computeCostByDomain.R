#' Compute Cost by Domain
#'
#' This function calculates healthcare costs aggregated by domain (such as drug, visit, or procedure)
#' using data from the OMOP CDM format.
#'
#' @param connection A DatabaseConnectorConnection object that contains the connection details
#'                   to the database where the CDM data is stored.
#' @param cdmDatabaseSchema Character string specifying the schema where the CDM data is located.
#' @param workDatabaseSchema Character string specifying the schema where temporary tables can be created.
#' @param tempEmulationSchema Character string specifying the schema used for temp table emulation.
#'                            Default is NULL, which means no specific emulation schema is used.
#' @param costMeasures Character vector specifying which cost measures to calculate.
#'                     Valid options are defined by .validCostMeasures(). Default is "total_charge".
#' @param excludeNegativeCosts Logical indicating whether negative costs should be excluded from calculations.
#'                             Default is TRUE.
#' @param sourceTable Character string specifying the name of the table where results will be stored.
#'                    Default is "#cost_by_domain".
#' @param domainsToUse Character vector specifying which domains to calculate costs for.
#'                     Must be a subset of the domains returned by getCostDomains().
#'                     Default is all available domains.
#' @return No return value. Results are written to the specified sourceTable in the workDatabaseSchema.
#'
#' @details This function calculates cost measures for each specified domain and populates the results
#'          in the sourceTable. The calculations are performed using SQL queries that join the domain
#'          tables with cost tables in the OMOP CDM.
#'
#' @examples
#' \dontrun{
#' # Connect to a database
#' connectionDetails <- DatabaseConnector::createConnectionDetails(
#'   dbms = "postgresql",
#'   server = "localhost/ohdsi",
#'   user = "postgres",
#'   password = "password"
#' )
#' connection <- DatabaseConnector::connect(connectionDetails)
#'
#' # Calculate costs by domain
#' computeCostByDomain(
#'   connection = connection,
#'   cdmDatabaseSchema = "cdm_schema",
#'   workDatabaseSchema = "work_schema",
#'   costMeasures = c("total_charge", "total_cost"),
#'   domainsToUse = c("Drug", "Visit", "Procedure")
#' )
#'
#' # Disconnect
#' DatabaseConnector::disconnect(connection)
#' }
#'
#' @seealso
#' \code{\link{getCostDomains}}, \code{\link{computeOverallCost}}
#'
#' @export
computeCostByDomain <- function(
    connection,
    cdmDatabaseSchema,
    workDatabaseSchema,
    tempEmulationSchema = NULL,
    costMeasures = "total_charge",
    excludeNegativeCosts = TRUE,
    sourceTable = "#cost_by_domain",
    domainsToUse = names(getCostDomains())) {
  # Input validation
  stopifnot(inherits(connection, "DatabaseConnectorConnection"))
  stopifnot(is.character(cdmDatabaseSchema), length(cdmDatabaseSchema) == 1)
  stopifnot(is.character(workDatabaseSchema), length(workDatabaseSchema) == 1)
  stopifnot(all(costMeasures %in% .validCostMeasures()))
  stopifnot(is.logical(excludeNegativeCosts), length(excludeNegativeCosts) == 1)

  .ocm_section("Domain Costs")

  domains <- getCostDomains()

  # Validate requested domains
  invalidDomains <- setdiff(domainsToUse, names(domains))
  if (length(invalidDomains) > 0) {
    stop(sprintf(
      "Invalid domains requested: %s. Valid domains: %s",
      paste(invalidDomains, collapse = ", "),
      paste(names(domains), collapse = ", ")
    ))
  }
  domains <- domains[names(domains) %in% domainsToUse]

  for (domain in names(domains)) {
    for (measure in costMeasures) {
      .ocm_step(sprintf("Domain %s | measure %s", domain, measure), indent = 1)

      sql <- SqlRender::loadRenderTranslateSql(
        sqlFilename = "ComputeCostByDomain.sql",
        packageName = "OdysseusCostModule",
        dbms = attr(connection, "dbms"),
        cdm_database_schema = cdmDatabaseSchema,
        domain_name = domain,
        cost_by_domain = sourceTable,
        domain_id = domain,
        domain_table = domains[[domain]]$table,
        domain_date_column = domains[[domain]]$dateColumn,
        domain_id_column = domains[[domain]]$idColumn,
        cost_measure = measure,
        analysis_window = "#an_window",
        cpi_adjustment = "FALSE",
        exclude_negative = if (excludeNegativeCosts) "TRUE" else "FALSE",
        tempEmulationSchema = tempEmulationSchema,
        warnOnMissingParameters = FALSE
      )

      DatabaseConnector::executeSql(connection, sql)
    }
  }

  .ocm_done("Domain cost computation complete")
}
