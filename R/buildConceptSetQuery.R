#' Build SQL to Resolve a CIRCE Concept-Set Expression
#'
#' Translates a single CIRCE-format concept-set expression into a
#' stand-alone SQL query that resolves to the set of
#' \code{concept_id} values implied by the expression.
#' The function handles the four combination of per-item flags
#' (\code{includeDescendants}, \code{includeMapped}) as well as
#' concept exclusion (\code{isExcluded}), and does \emph{not} require
#' Java or the \pkg{CirceR} package.
#'
#' @param conceptSetExpression A concept-set expression in one of two
#'   forms:
#'   \describe{
#'     \item{List}{An R list with an \code{items} element.
#'       Each item is itself a list containing at minimum a
#'       \code{concept} list with a numeric \code{CONCEPT_ID}.
#'       Optional per-item logical flags:
#'       \code{includeDescendants}, \code{includeMapped},
#'       \code{isExcluded}.}
#'     \item{JSON string}{A single character string of valid JSON that
#'       parses to the list structure described above (via
#'       \code{\link[jsonlite]{fromJSON}}).}
#'   }
#'   See \strong{Details} for the full item specification.
#' @param conceptSetName Character string.
#'   A label embedded in the output SQL as the \code{cs_name} column
#'   value, useful for distinguishing results when multiple concept sets
#'   are unioned together.
#'   Defaults to \code{"plug"}.
#' @param vocabularyDatabaseSchema Character string.
#'   The fully qualified schema containing the OMOP vocabulary tables
#'   (\code{CONCEPT}, \code{CONCEPT_ANCESTOR},
#'   \code{CONCEPT_RELATIONSHIP}).
#'   Defaults to \code{"@vocabulary_database_schema"} so that the
#'   returned SQL can be further parameterised with
#'   \code{\link[SqlRender]{render}}.
#'
#' @return A single character string containing a SQL \code{SELECT}
#'   statement that produces two columns: \code{cs_name} (the concept-set
#'   label) and \code{concept_id}.
#'   Returns \code{""} (an empty string) when \code{items} is an empty
#'   list or when all items are excluded and no included items remain.
#'
#' @details
#' \subsection{Item specification}{
#' Each element of \code{conceptSetExpression$items} must be a list with
#' the following structure:
#' \describe{
#'   \item{\code{concept}}{Required list.
#'     Must contain \code{CONCEPT_ID} — a single, non-\code{NA},
#'     whole-number numeric value.}
#'   \item{\code{includeDescendants}}{Optional logical scalar.
#'     When \code{TRUE}, all descendant concepts (via
#'     \code{CONCEPT_ANCESTOR}) are included.
#'     Defaults to \code{FALSE} when absent.}
#'   \item{\code{includeMapped}}{Optional logical scalar.
#'     When \code{TRUE}, concepts reached through \code{"Maps to"}
#'     relationships (via \code{CONCEPT_RELATIONSHIP}) are included.
#'     Defaults to \code{FALSE} when absent.}
#'   \item{\code{isExcluded}}{Optional logical scalar.
#'     When \code{TRUE}, the resolved concepts for this item are
#'     \emph{removed} from the final set via a \code{LEFT JOIN …
#'     WHERE … IS NULL} anti-join pattern.
#'     Defaults to \code{FALSE} when absent.}
#' }
#' }
#'
#' \subsection{Resolution logic}{
#' Items are first partitioned into \emph{included} and \emph{excluded}
#' groups based on \code{isExcluded}.
#' Within each group, items are further classified into four categories
#' by their flag combinations:
#' \enumerate{
#'   \item \strong{Plain} — neither descendants nor mapped.
#'   \item \strong{Descendants only} — \code{includeDescendants = TRUE}.
#'   \item \strong{Mapped only} — \code{includeMapped = TRUE}.
#'   \item \strong{Descendants and mapped} — both flags \code{TRUE}.
#' }
#' A \code{UNION} of the appropriate SQL blocks is built for each group.
#' If excluded items exist, the excluded set is anti-joined against the
#' included set.
#' }
#'
#' \subsection{SQL rendering}{
#' The \code{conceptSetName} value is injected into the SQL via
#' \code{\link[SqlRender]{render}} using the \code{@@cs_name} token.
#' The \code{vocabularyDatabaseSchema} is interpolated directly via
#' \code{\link{sprintf}}.
#' }
#'
#' @section Input validation:
#' The function performs extensive validation of all inputs and stops
#' with an informative error message if:
#' \itemize{
#'   \item \code{vocabularyDatabaseSchema} is not a single non-empty
#'     character string.
#'   \item \code{conceptSetExpression} is neither a list nor a valid
#'     JSON string.
#'   \item The \code{items} element is missing or is not a list.
#'   \item Any item lacks a \code{concept} element or a valid
#'     \code{CONCEPT_ID}.
#'   \item Any optional logical flag is present but not a single
#'     logical value.
#' }
#' A warning is issued when a logical flag is \code{NA} (treated as
#' \code{FALSE}).
#'
#' @seealso
#' \code{\link{buildConceptSetQueries}} for batch resolution of multiple
#'   concept sets,
#' \code{\link{getCostDomains}} for the domain configuration used in
#'   cost analyses,
#' \code{\link[SqlRender]{render}} for SQL parameterisation,
#' \code{\link[jsonlite]{fromJSON}} for JSON parsing.
#'
#' @examples
#' \dontrun{
#' # A concept set with descendants
#' expr <- list(items = list(
#'   list(concept = list(CONCEPT_ID = 201820),
#'        includeDescendants = TRUE),
#'   list(concept = list(CONCEPT_ID = 433962))
#' ))
#'
#' sql <- buildConceptSetQuery(
#'   conceptSetExpression    = expr,
#'   conceptSetName          = "diabetes",
#'   vocabularyDatabaseSchema = "cdm_v5"
#' )
#' cat(sql)
#'
#' # From a JSON string
#' json <- '{"items":[{"concept":{"CONCEPT_ID":316866},"includeDescendants":true}]}'
#' sql2 <- buildConceptSetQuery(json, conceptSetName = "hypertension")
#' cat(sql2)
#'
#' # Exclusion example
#' expr_excl <- list(items = list(
#'   list(concept = list(CONCEPT_ID = 201820),
#'        includeDescendants = TRUE),
#'   list(concept = list(CONCEPT_ID = 201254),
#'        isExcluded = TRUE)
#' ))
#' sql3 <- buildConceptSetQuery(expr_excl, conceptSetName = "diabetes_refined")
#' cat(sql3)
#' }
#'
#' @export
buildConceptSetQuery <- function(
    conceptSetExpression,
    conceptSetName = "plug",
    vocabularyDatabaseSchema = "@vocabulary_database_schema") {
  # --- Argument validation ---

  # vocabularyDatabaseSchema
  if (!is.character(vocabularyDatabaseSchema) || length(vocabularyDatabaseSchema) != 1L) {
    stop("`vocabularyDatabaseSchema` must be a single character string.", call. = FALSE)
  }
  if (is.na(vocabularyDatabaseSchema) || nchar(trimws(vocabularyDatabaseSchema)) == 0L) {
    stop("`vocabularyDatabaseSchema` must not be NA or empty.", call. = FALSE)
  }

  # conceptSetExpression: accept JSON string or list
  if (is.character(conceptSetExpression)) {
    if (length(conceptSetExpression) != 1L || is.na(conceptSetExpression)) {
      stop("`conceptSetExpression` when provided as character must be a single non-NA JSON string.", call. = FALSE)
    }
    conceptSetExpression <- tryCatch(
      jsonlite::fromJSON(conceptSetExpression, simplifyVector = FALSE),
      error = function(e) {
        stop(
          "`conceptSetExpression` is not valid JSON: ", conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }

  if (!is.list(conceptSetExpression)) {
    stop(
      "`conceptSetExpression` must be a list or a JSON character string. Got: ",
      class(conceptSetExpression)[1L],
      call. = FALSE
    )
  }

  items <- conceptSetExpression$items

  if (is.null(items)) {
    stop(
      "`conceptSetExpression` must contain an `items` element.",
      call. = FALSE
    )
  }

  if (!is.list(items)) {
    stop("`conceptSetExpression$items` must be a list.", call. = FALSE)
  }

  # Validate each item
  for (i in seq_along(items)) {
    item <- items[[i]]
    prefix <- sprintf("`conceptSetExpression$items[[%d]]`", i)

    if (!is.list(item)) {
      stop(prefix, " must be a list.", call. = FALSE)
    }

    # concept element
    if (is.null(item$concept)) {
      stop(prefix, " must contain a `concept` element.", call. = FALSE)
    }
    if (!is.list(item$concept)) {
      stop(prefix, "$concept must be a list.", call. = FALSE)
    }

    # CONCEPT_ID
    cid <- item$concept$CONCEPT_ID
    if (is.null(cid)) {
      stop(prefix, "$concept must contain a `CONCEPT_ID`.", call. = FALSE)
    }
    if (!is.numeric(cid) || length(cid) != 1L || is.na(cid)) {
      stop(prefix, "$concept$CONCEPT_ID must be a single non-NA numeric value.", call. = FALSE)
    }
    if (cid != as.integer(cid)) {
      stop(prefix, "$concept$CONCEPT_ID must be a whole number.", call. = FALSE)
    }

    # Optional logical flags
    logicalFields <- c("includeDescendants", "includeMapped", "isExcluded")
    for (field in logicalFields) {
      val <- item[[field]]
      if (!is.null(val)) {
        if (!is.logical(val) || length(val) != 1L) {
          stop(prefix, "$", field, " must be a single logical value (TRUE/FALSE) or NULL.", call. = FALSE)
        }
        if (is.na(val)) {
          warning(prefix, "$", field, " is NA; treating as FALSE.", call. = FALSE)
        }
      }
    }
  }

  # --- End argument validation ---

  if (length(items) == 0L) {
    return("")
  }

  # Separate included vs excluded items
  includedItems <- list()
  excludedItems <- list()

  for (item in items) {
    isExcluded <- isTRUE(item$isExcluded)
    if (isExcluded) {
      excludedItems <- c(excludedItems, list(item))
    } else {
      includedItems <- c(includedItems, list(item))
    }
  }

  # Helper: collect concept IDs by flags
  classifyItems <- function(itemList) {
    plain <- c() # no descendants, no mapped
    descendants <- c() # includeDescendants = TRUE
    mapped <- c() # includeMapped = TRUE
    descAndMapped <- c() # both

    for (item in itemList) {
      cid <- item$concept$CONCEPT_ID
      hasDesc <- isTRUE(item$includeDescendants)
      hasMapped <- isTRUE(item$includeMapped)

      if (hasDesc && hasMapped) {
        descAndMapped <- c(descAndMapped, cid)
      } else if (hasDesc) {
        descendants <- c(descendants, cid)
      } else if (hasMapped) {
        mapped <- c(mapped, cid)
      } else {
        plain <- c(plain, cid)
      }
    }

    list(plain = plain, descendants = descendants, mapped = mapped, descAndMapped = descAndMapped)
  }

  # Helper: build UNION blocks for a classified set of items
  buildUnionBlocks <- function(classified, vocabSchema) {
    blocks <- c()

    # All concept IDs that appear directly (plain + descendants + mapped + descAndMapped)
    allDirect <- c(classified$plain, classified$descendants, classified$mapped, classified$descAndMapped)

    if (length(allDirect) > 0) {
      idList <- paste(allDirect, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select concept_id from %s.CONCEPT where (concept_id in (%s))",
        vocabSchema, idList
      ))
    }

    # Descendants (includeDescendants only, no mapped)
    descOnly <- c(classified$descendants, classified$descAndMapped)
    if (length(descOnly) > 0) {
      idList <- paste(descOnly, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select c.concept_id\n  from %s.CONCEPT c\n  join %s.CONCEPT_ANCESTOR ca on c.concept_id = ca.descendant_concept_id\n  WHERE c.invalid_reason is null\n  and (ca.ancestor_concept_id in (%s))",
        vocabSchema, vocabSchema, idList
      ))
    }

    # Mapped (includeMapped only, no descendants)
    if (length(classified$mapped) > 0) {
      idList <- paste(classified$mapped, collapse = ",")
      blocks <- c(blocks, sprintf(
        "  select cr.concept_id_2 as concept_id\n  from %s.CONCEPT_RELATIONSHIP cr\n  join %s.CONCEPT c on cr.concept_id_2 = c.concept_id\n  WHERE cr.relationship_id = 'Maps to'\n  and cr.invalid_reason is null\n  and c.invalid_reason is null\n  and (cr.concept_id_1 in (%s))",
        vocabSchema, vocabSchema, idList
      ))
    }

    # Both descendants AND mapped
    if (length(classified$descAndMapped) > 0) {
      idList <- paste(classified$descAndMapped, collapse = ",")
      # Mapped from descendants
      blocks <- c(blocks, sprintf(
        "  select cr.concept_id_2 as concept_id\n  from %s.CONCEPT_RELATIONSHIP cr\n  join %s.CONCEPT c on cr.concept_id_2 = c.concept_id\n  join %s.CONCEPT_ANCESTOR ca on cr.concept_id_1 = ca.descendant_concept_id\n  WHERE cr.relationship_id = 'Maps to'\n  and cr.invalid_reason is null\n  and c.invalid_reason is null\n  and (ca.ancestor_concept_id in (%s))",
        vocabSchema, vocabSchema, vocabSchema, idList
      ))
    }

    blocks
  }

  # --- Build INCLUDED ---
  inclClassified <- classifyItems(includedItems)
  inclBlocks <- buildUnionBlocks(inclClassified, vocabularyDatabaseSchema)

  if (length(inclBlocks) == 0) {
    return("")
  }

  inclSql <- paste(inclBlocks, collapse = "\nUNION\n")

  # --- Build EXCLUDED ---
  exclClassified <- classifyItems(excludedItems)
  exclBlocks <- buildUnionBlocks(exclClassified, vocabularyDatabaseSchema)

  if (length(exclBlocks) == 0) {
    sql <- sprintf("select distinct '@cs_name' as cs_name, I.concept_id FROM\n( \n%s\n) I\n", inclSql)
  } else {
    exclSql <- paste(exclBlocks, collapse = "\nUNION\n")
    sql <- sprintf(
      "select distinct '@cs_name'as cs_name,  I.concept_id FROM\n( \n%s\n) I\nLEFT JOIN\n(\n%s\n) E ON I.concept_id = E.concept_id\nWHERE E.concept_id is null\n",
      inclSql, exclSql
    )
  }

  return(SqlRender::render(sql, cs_name = conceptSetName))
}


#' Build SQL for Multiple Concept-Set Expressions
#'
#' A convenience wrapper around \code{\link{buildConceptSetQuery}} that
#' resolves every element of a named list of concept-set expressions to
#' SQL in a single call.
#'
#' @param conceptSetList A named list of concept-set expressions.
#'   Each element must conform to the format accepted by
#'   \code{\link{buildConceptSetQuery}} (an R list with an \code{items}
#'   element, or a JSON character string).
#'   The names of the list are used as the \code{conceptSetName} for
#'   each query.
#' @param conceptSetNames Character vector of concept-set labels, one
#'   per element of \code{conceptSetList}.
#'   Defaults to \code{names(conceptSetList)}.
#'   These values are embedded in the output SQL as the \code{cs_name}
#'   column.
#' @param vocabularyDatabaseSchema Character string.
#'   The fully qualified schema containing the OMOP vocabulary tables.
#'   Passed through to \code{\link{buildConceptSetQuery}}.
#'   Defaults to \code{"@vocabulary_database_schema"} for deferred
#'   rendering with \code{\link[SqlRender]{render}}.
#'
#' @return A named list of character strings, each containing the SQL
#'   query for the corresponding concept set.
#'   Names match those of \code{conceptSetList}.
#'   Elements whose concept sets resolve to no included concepts are
#'   returned as \code{""} (empty strings).
#'
#' @details
#' The function iterates over \code{conceptSetList} and
#' \code{conceptSetNames} in parallel using \code{\link{map2}},
#' calling \code{\link{buildConceptSetQuery}} for each pair.
#'
#' @seealso
#' \code{\link{buildConceptSetQuery}} for the single-expression
#'   resolver and full documentation of the expression format,
#' \code{\link{computeCostByConceptSet}} which consumes the output of
#'   this function.
#'
#' @examples
#' \dontrun{
#' csList <- list(
#'   diabetes = list(items = list(
#'     list(concept = list(CONCEPT_ID = 201820),
#'          includeDescendants = TRUE)
#'   )),
#'   hypertension = list(items = list(
#'     list(concept = list(CONCEPT_ID = 316866),
#'          includeDescendants = TRUE)
#'   ))
#' )
#'
#' queries <- buildConceptSetQueries(
#'   csList,
#'   vocabularyDatabaseSchema = "cdm_v5"
#' )
#'
#' # Each element is a SQL string
#' cat(queries$diabetes)
#' cat(queries$hypertension)
#' }
#'
#' @export
buildConceptSetQueries <- function(
    conceptSetList,
    conceptSetNames = names(conceptSetList),
    vocabularyDatabaseSchema = "@vocabulary_database_schema") {
  map2(conceptSetList, conceptSetNames, ~ buildConceptSetQuery(.x, .y, vocabularyDatabaseSchema = vocabularyDatabaseSchema))
}
