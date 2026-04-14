#' Plan a Cost Analysis
#'
#' @description
#' Builds and validates a structured cost-analysis plan that can be passed
#' directly to \code{\link{runAllCosts}}.  Each of the three sub-plans
#' (\code{useOverallCost}, \code{useDomainCost}, \code{useConceptSetCost})
#' controls one analysis tier.  Only tiers whose \code{compute} flag is
#' \code{TRUE} are included in the returned plan.
#'
#' @param useOverallCost A named list controlling the overall-cost analysis.
#'   Elements:
#'   \describe{
#'     \item{\code{compute}}{Logical. When \code{TRUE} the overall-cost tier
#'       is included in the plan.  Default: \code{TRUE}.}
#'     \item{\code{excludeZeroCostPatients}}{Logical. When \code{TRUE},
#'       patients whose summed cost over the analysis window equals zero are
#'       excluded before computing statistics.  Default: \code{FALSE}.}
#'     \item{\code{excludeNegativeCosts}}{Logical. When \code{TRUE}, rows
#'       with negative cost values are dropped before aggregation.
#'       Default: \code{TRUE}.}
#'     \item{\code{costMeasures}}{Character vector of cost columns to
#'       summarise.  Must be a subset of the values returned by
#'       \code{.validCostMeasures()}: \code{"total_charge"},
#'       \code{"total_cost"}, \code{"total_paid"}, \code{"paid_by_payer"},
#'       \code{"paid_by_patient"}, \code{"paid_patient_copay"},
#'       \code{"paid_patient_coinsurance"},
#'       \code{"paid_patient_deductible"}.
#'       Default: \code{c("total_charge", "total_cost")}.}
#'   }
#'
#' @param useDomainCost A named list controlling the domain-level cost
#'   analysis.
#'   Elements:
#'   \describe{
#'     \item{\code{compute}}{Logical.  Default: \code{TRUE}.}
#'     \item{\code{domainsToUse}}{Character vector of domain names to
#'       include, or \code{NULL} for all available domains.  Valid values
#'       are domain names in the OMOP CDM:
#'       \code{"Condition"}, \code{"Drug"}, \code{"Procedure"},"
#'       \code{"Device"}, \code{"Measurement"}, \code{"Observation"},
#'       \code{"Visit"}.  Default: \code{NULL} (all domains).}
#'     \item{\code{costMeasures}}{Character vector.  Same valid values as
#'       \code{useOverallCost$costMeasures}.
#'       Default: \code{c("total_charge", "total_cost")}.}
#'     \item{\code{excludeNegativeCosts}}{Logical.  Default: \code{TRUE}.}
#'   }
#'
#' @param useConceptSetCost A named list controlling the concept-set cost
#'   analysis.
#'   Elements:
#'   \describe{
#'     \item{\code{compute}}{Logical.  Default: \code{TRUE}.}
#'     \item{\code{conceptSets}}{Named list of CIRCE-format concept-set
#'       expressions.  Each element must be a list with an \code{items}
#'       element (or a JSON string parseable to one).  Every item must
#'       contain a \code{concept} list with at least a numeric
#'       \code{CONCEPT_ID}.  Optional per-item flags:
#'       \code{includeDescendants}, \code{includeMapped},
#'       \code{isExcluded} (all logical).
#'       Example:
#'       \preformatted{
#'       list(
#'         diabetes = list(items = list(
#'           list(concept = list(CONCEPT_ID = 201820L),
#'                includeDescendants = TRUE)
#'         ))
#'       )
#'       }}
#'     \item{\code{domains}}{Character vector of OMOP CDM domain names
#'       to search within when costing concept sets, or \code{NULL} to
#'       search across all available domains.  Valid values are the OMOP CDM
#'       domain names:
#'       \code{"Condition"}, \code{"Drug"}, \code{"Procedure"},
#'       \code{"Device"}, \code{"Measurement"}, \code{"Observation"},
#'       \code{"Visit"}.  Default: \code{NULL} (all domains).}
#'     \item{\code{costMeasures}}{Character vector.  Same valid values as
#'       above.  Default: \code{c("total_charge", "total_cost")}.}
#'     \item{\code{excludeNegativeCosts}}{Logical.  Default: \code{TRUE}.}
#'   }
#'
#' @param analysisWindows Optional. A single window specification (a list
#'   with \code{startWith}, \code{startOffset}, \code{endWith},
#'   \code{endOffset}), or a \emph{named} list of such windows for
#'   multi-window analysis. When provided, the windows are stored in the
#'   plan and used automatically by \code{\link{executeCostAnalysis}}.
#'   Default: \code{NULL} (windows must then be supplied at execution time).
#'
#' @return An object of class \code{CostAnalysisPlan}: a named list with
#'   the following elements assembled from the enabled sub-plans:
#'   \describe{
#'     \item{\code{which}}{Character vector of the analysis tiers to run:
#'       one or more of \code{"overall"}, \code{"domain"},
#'       \code{"conceptSet"}.}
#'     \item{\code{costMeasures}}{Combined, deduplicated character vector of
#'       all cost measures requested across enabled tiers.}
#'     \item{\code{excludeNegativeCosts}}{Logical. \code{TRUE} when
#'       \emph{any} enabled tier requests negative-cost exclusion.}
#'     \item{\code{excludeZeroCostPatients}}{Logical. Taken from
#'       \code{useOverallCost$excludeZeroCostPatients} (only meaningful when
#'       the overall tier is enabled).}
#'     \item{\code{domainsToUse}}{Character vector or \code{NULL}. Taken
#'       from \code{useDomainCost$domainsToUse}.}
#'     \item{\code{conceptSets}}{Named list or \code{NULL}. Taken from
#'       \code{useConceptSetCost$conceptSets}.}
#'     \item{\code{conceptSetDomains}}{Character vector or \code{NULL}.
#'       Domains to search within for concept-set costs.  Taken from
#'       \code{useConceptSetCost$domains}.}
#'   }
#'
#' @details
#' \subsection{Validation}{
#' \code{planAnalysis()} validates every parameter before assembling the plan:
#' \itemize{
#'   \item All \code{costMeasures} values must appear in
#'     \code{.validCostMeasures()}.
#'   \item All \code{domainsToUse} values (domain tier) must appear in
#'     the OMOP CDM domain names.
#'   \item All \code{domains} values (concept-set tier) must appear in
#'     the OMOP CDM domain names.
#'   \item Every concept set in \code{conceptSets} must be a list
#'     containing an \code{items} element, and every item must supply a
#'     numeric \code{CONCEPT_ID}.
#'   \item If the concept-set tier is enabled, \code{conceptSets} must be
#'     a non-empty named list.
#' }
#' }
#'
#' \subsection{Usage with \code{runAllCosts()}}{
#' \preformatted{
#' plan <- planAnalysis(
#'   useOverallCost    = list(compute = TRUE,
#'                            excludeZeroCostPatients = FALSE,
#'                            excludeNegativeCosts    = TRUE,
#'                            costMeasures = "total_charge"),
#'   useDomainCost     = list(compute = TRUE,
#'                            domainsToUse = c("Drug", "Visit"),
#'                            costMeasures = "total_charge",
#'                            excludeNegativeCosts = TRUE),
#'   useConceptSetCost = list(compute = FALSE)
#' )
#'
#' results <- runAllCosts(
#'   connectionDetails    = connectionDetails,
#'   cdmDatabaseSchema    = "cdm_schema",
#'   cohortDatabaseSchema = "results",
#'   cohortTable          = "cohort",
#'   window               = list(startWith = "start", startOffset = 0,
#'                               endWith   = "end",   endOffset   = 0),
#'   which                    = plan$which,
#'   costMeasures             = plan$costMeasures,
#'   domainsToUse             = plan$domainsToUse,
#'   conceptSets              = plan$conceptSets,
#'   conceptSetDomains        = plan$conceptSetDomains,
#'   excludeNegativeCosts     = plan$excludeNegativeCosts,
#'   excludeZeroCostPatients  = plan$excludeZeroCostPatients
#' )
#' }
#' }
#'
#' @seealso
#' \code{\link{runAllCosts}},
#' \code{\link{computeOverallCost}},
#' \code{\link{computeCostByDomain}},
#' \code{\link{computeCostByConceptSet}}
#'
#' @examples
#' # Overall + domain cost only (no concept sets)
#' plan <- planAnalysis(
#'   useOverallCost    = list(compute = TRUE,
#'                            excludeZeroCostPatients = FALSE,
#'                            excludeNegativeCosts    = TRUE,
#'                            costMeasures = c("total_charge", "total_cost")),
#'   useDomainCost     = list(compute = TRUE,
#'                            domainsToUse = c("Drug", "Procedure", "Visit"),
#'                            costMeasures = c("total_charge", "total_cost"),
#'                            excludeNegativeCosts = TRUE),
#'   useConceptSetCost = list(compute = FALSE)
#' )
#' plan$which          # c("overall", "domain")
#' plan$costMeasures   # c("total_charge", "total_cost")
#'
#' # All three tiers with a diabetes concept set
#' plan2 <- planAnalysis(
#'   useConceptSetCost = list(
#'     compute      = TRUE,
#'     conceptSets  = list(
#'       diabetes = list(items = list(
#'         list(concept = list(CONCEPT_ID = 201820L),
#'              includeDescendants = TRUE)
#'       ))
#'     ),
#'     costMeasures         = c("total_charge", "total_cost"),
#'     excludeNegativeCosts = TRUE
#'   )
#' )
#'
#' @export
planAnalysis <- function(
    useOverallCost = list(
      compute = TRUE,
      excludeZeroCostPatients = FALSE,
      excludeNegativeCosts = TRUE,
      costMeasures = c("total_charge", "total_cost")
    ),
    useDomainCost = list(
      compute = TRUE,
      domainsToUse = NULL, # NULL means all domains
      costMeasures = c("total_charge", "total_cost"),
      excludeNegativeCosts = TRUE
    ),
    useConceptSetCost = list(
      compute = TRUE,
      conceptSets = list(
        diabetes = list(
          items = list(
            list(concept = list(CONCEPT_ID = 201820L),
                 includeDescendants = TRUE)
          )
        )
      ),
      domains = NULL, # NULL means all domains
      costMeasures = c("total_charge", "total_cost"),
      excludeNegativeCosts = TRUE
    ),
    analysisWindows = NULL
) {
  # ---- helpers ---------------------------------------------------------------
  .defaultBool <- function(x, default) {
    if (is.null(x)) default else isTRUE(x)
  }

  validMeasures <- .validCostMeasures()
  validDomains  <- names(getCostDomains())

  # ---- overall sub-plan ------------------------------------------------------
  overallCompute <- .defaultBool(useOverallCost[["compute"]], TRUE)
  if (overallCompute) {
    overallMeasures <- useOverallCost[["costMeasures"]]
    if (is.null(overallMeasures)) overallMeasures <- c("total_charge", "total_cost")
    bad <- setdiff(overallMeasures, validMeasures)
    if (length(bad)) {
      stop(sprintf(
        "useOverallCost$costMeasures contains invalid value(s): %s.\nValid: %s",
        paste(bad, collapse = ", "), paste(validMeasures, collapse = ", ")
      ))
    }
    overallExcludeNeg  <- .defaultBool(useOverallCost[["excludeNegativeCosts"]], TRUE)
    overallExcludeZero <- .defaultBool(useOverallCost[["excludeZeroCostPatients"]], FALSE)
  } else {
    overallMeasures    <- character(0)
    overallExcludeNeg  <- FALSE
    overallExcludeZero <- FALSE
  }

  # ---- domain sub-plan -------------------------------------------------------
  domainCompute <- .defaultBool(useDomainCost[["compute"]], TRUE)
  if (domainCompute) {
    domainMeasures <- useDomainCost[["costMeasures"]]
    if (is.null(domainMeasures)) domainMeasures <- c("total_charge", "total_cost")
    bad <- setdiff(domainMeasures, validMeasures)
    if (length(bad)) {
      stop(sprintf(
        "useDomainCost$costMeasures contains invalid value(s): %s.\nValid: %s",
        paste(bad, collapse = ", "), paste(validMeasures, collapse = ", ")
      ))
    }
    domainExcludeNeg  <- .defaultBool(useDomainCost[["excludeNegativeCosts"]], TRUE)
    domainExcludeZero <- .defaultBool(useDomainCost[["excludeZeroCostPatients"]], FALSE)
    domainsToUse      <- useDomainCost[["domainsToUse"]]
    if (!is.null(domainsToUse)) {
      bad <- setdiff(domainsToUse, validDomains)
      if (length(bad)) {
        stop(sprintf(
          "useDomainCost$domainsToUse contains invalid domain(s): %s.\nValid: %s",
          paste(bad, collapse = ", "), paste(validDomains, collapse = ", ")
        ))
      }
    }
  } else {
    domainMeasures    <- character(0)
    domainExcludeNeg  <- FALSE
    domainExcludeZero <- FALSE
    domainsToUse      <- NULL
  }

  # ---- concept-set sub-plan --------------------------------------------------
  csCompute <- .defaultBool(useConceptSetCost[["compute"]], TRUE)
  if (csCompute) {
    conceptSets <- useConceptSetCost[["conceptSets"]]
    if (is.null(conceptSets) || length(conceptSets) == 0) {
      stop("useConceptSetCost$conceptSets must be a non-empty named list when compute = TRUE.")
    }
    if (is.null(names(conceptSets)) || any(names(conceptSets) == "")) {
      stop("Every element of useConceptSetCost$conceptSets must be named.")
    }
    for (csName in names(conceptSets)) {
      cs <- conceptSets[[csName]]
      if (!is.list(cs) || is.null(cs[["items"]])) {
        stop(sprintf(
          "Concept set '%s' must be a list with an 'items' element.", csName
        ))
      }
      for (i in seq_along(cs$items)) {
        item <- cs$items[[i]]
        if (is.null(item[["concept"]]) || is.null(item[["concept"]][["CONCEPT_ID"]])) {
          stop(sprintf(
            "Item %d of concept set '%s' must contain concept$CONCEPT_ID.", i, csName
          ))
        }
        if (!is.numeric(item[["concept"]][["CONCEPT_ID"]])) {
          stop(sprintf(
            "concept$CONCEPT_ID in item %d of concept set '%s' must be numeric.", i, csName
          ))
        }
      }
    }
    csMeasures <- useConceptSetCost[["costMeasures"]]
    if (is.null(csMeasures)) csMeasures <- c("total_charge", "total_cost")
    bad <- setdiff(csMeasures, validMeasures)
    if (length(bad)) {
      stop(sprintf(
        "useConceptSetCost$costMeasures contains invalid value(s): %s.\nValid: %s",
        paste(bad, collapse = ", "), paste(validMeasures, collapse = ", ")
      ))
    }
    csExcludeNeg   <- .defaultBool(useConceptSetCost[["excludeNegativeCosts"]], TRUE)
    csExcludeZero  <- .defaultBool(useConceptSetCost[["excludeZeroCostPatients"]], FALSE)
    csDomainsToUse <- useConceptSetCost[["domains"]]
    if (!is.null(csDomainsToUse)) {
      bad <- setdiff(csDomainsToUse, validDomains)
      if (length(bad)) {
        stop(sprintf(
          "useConceptSetCost$domains contains invalid domain(s): %s.\nValid: %s",
          paste(bad, collapse = ", "), paste(validDomains, collapse = ", ")
        ))
      }
    }
  } else {
    conceptSets    <- NULL
    csMeasures     <- character(0)
    csExcludeNeg   <- FALSE
    csExcludeZero  <- FALSE
    csDomainsToUse <- NULL
  }

  # ---- assemble plan ---------------------------------------------------------
  which <- c(
    if (overallCompute) "overall",
    if (domainCompute)  "domain",
    if (csCompute)      "conceptSet"
  )

  if (length(which) == 0L) {
    stop("At least one of useOverallCost, useDomainCost, or useConceptSetCost must have compute = TRUE.")
  }

  costMeasures         <- unique(c(overallMeasures, domainMeasures, csMeasures))
  excludeNegative      <- overallExcludeNeg  || domainExcludeNeg  || csExcludeNeg
  excludeZeroCost      <- overallExcludeZero || domainExcludeZero || csExcludeZero

  # ---- validate analysis windows (if provided) ------------------------------
  validatedWindows <- NULL
  if (!is.null(analysisWindows)) {
    validatedWindows <- .normalizeWindows(analysisWindows)
  }

  structure(
    list(
      which                   = which,
      costMeasures            = costMeasures,
      excludeNegativeCosts    = excludeNegative,
      excludeZeroCostPatients = excludeZeroCost,
      domainsToUse            = domainsToUse,
      conceptSets             = conceptSets,
      conceptSetDomains       = csDomainsToUse,
      analysisWindows         = validatedWindows
    ),
    class = "CostAnalysisPlan"
  )
}


#' Print a CostAnalysisPlan
#'
#' @description
#' Compact display of a \code{CostAnalysisPlan} object created by
#' \code{\link{planAnalysis}}.
#'
#' @param x A \code{CostAnalysisPlan} object.
#' @param ... Ignored.
#'
#' @return \code{x}, invisibly.
#'
#' @method print CostAnalysisPlan
#' @export
print.CostAnalysisPlan <- function(x, ...) {
  cat("Cost Analysis Plan\n")
  cat("  Tiers          :", paste(x$which, collapse = ", "), "\n")
  cat("  Cost measures  :", paste(x$costMeasures, collapse = ", "), "\n")
  cat("  Excl. negative :", x$excludeNegativeCosts, "\n")
  cat("  Excl. zero-cost:", x$excludeZeroCostPatients, "\n")
  if (!is.null(x$domainsToUse)) {
    cat("  Domains        :", paste(x$domainsToUse, collapse = ", "), "\n")
  } else {
    cat("  Domains        : all\n")
  }
  if (!is.null(x$conceptSets)) {
    cat("  Concept sets   :", paste(names(x$conceptSets), collapse = ", "), "\n")
  }
  if (!is.null(x$conceptSetDomains)) {
    cat("  CS domains     :", paste(x$conceptSetDomains, collapse = ", "), "\n")
  } else if (!is.null(x$conceptSets)) {
    cat("  CS domains     : all\n")
  }
  if (!is.null(x$analysisWindows)) {
    cat("  Windows        :", paste(names(x$analysisWindows), collapse = ", "), "\n")
  } else {
    cat("  Windows        : (set at execution time)\n")
  }
  invisible(x)
}
