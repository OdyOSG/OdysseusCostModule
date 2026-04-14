#' Check Whether ANSI Styling Is Available
#'
#' Determines whether the current session supports ANSI escape codes for
#' styled terminal output.
#'
#' The function first checks the package-specific option
#' \code{OdysseusCostModule.useAnsi}.
#' If the option is set, its logical value is returned directly.
#' Otherwise, styling is enabled when the session is interactive
#' (i.e., \code{\link{interactive}()} returns \code{TRUE}).
#'
#' @return A single logical value: \code{TRUE} if ANSI styling should be
#'   used, \code{FALSE} otherwise.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCostModule.useAnsi}}{Logical.
#'     When set, overrides the default behaviour.
#'     Set to \code{TRUE} to force ANSI output or \code{FALSE} to suppress it.}
#' }
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_style}}
#'
#' @keywords internal
#' @noRd
.ocm_can_style <- function() {

  opt <- getOption("OdysseusCostModule.useAnsi", NULL)
  if (!is.null(opt)) {
    return(isTRUE(opt))
  }

  interactive()
}
#' Check Whether Unicode Symbols Are Available
#'
#' Determines whether the current locale supports UTF-8 encoded Unicode
#' characters for use in console messages.
#'
#' The function first checks the package-specific option
#' \code{OdysseusCostModule.useUnicode}.
#' If the option is set, its logical value is returned directly.
#' Otherwise, the result of \code{\link{l10n_info}()[["UTF-8"]]} is used.
#'
#' @return A single logical value: \code{TRUE} if Unicode symbols should be
#'   used, \code{FALSE} otherwise.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCostModule.useUnicode}}{Logical.
#'     When set, overrides the default locale-based detection.
#'     Set to \code{TRUE} to force Unicode symbols or \code{FALSE} to use
#'     ASCII fallbacks.}
#' }
#'
#' @seealso \code{\link{.ocm_can_style}}, \code{\link{.ocm_symbols}}
#'
#' @keywords internal
#' @noRd
.ocm_can_unicode <- function() {
  opt <- getOption("OdysseusCostModule.useUnicode", NULL)
  if (!is.null(opt)) {
    return(isTRUE(opt))
  }

  l10n_info()[["UTF-8"]]
}


#' Apply ANSI Colour / Style Code to Text
#'
#' Wraps \code{text} in ANSI Select Graphic Rendition (SGR) escape sequences
#' when styling is available.
#' If \code{code} is \code{NULL} or the session does not support ANSI
#' (as determined by \code{\link{.ocm_can_style}}), the text is returned
#' unchanged.
#'
#' @param text Character string to style.
#' @param code Character string containing one or more ANSI SGR parameter
#'   codes (e.g., \code{"1;36"} for bold cyan, \code{"32"} for green).
#'   If \code{NULL}, no styling is applied.
#'
#' @return A character string, possibly wrapped in ANSI escape sequences.
#'
#' @details
#' The function emits the escape sequence
#' \code{\\033[<code>m<text>\\033[39m}, which sets the foreground colour
#' (and optionally weight) for \code{text} and then resets the foreground
#' colour to the terminal default.
#'
#' @seealso \code{\link{.ocm_can_style}}
#'
#' @keywords internal
#' @noRd
.ocm_style <- function(text, code = NULL) {
  if (is.null(code) || !.ocm_can_style()) {
    return(text)
  }

  paste0("\033[", code, "m", text, "\033[39m")
}


#' Get Console Symbol Set
#'
#' Returns a named list of symbols used as bullet-point prefixes in
#' console messages.
#' When the session supports Unicode (see \code{\link{.ocm_can_unicode}}),
#' typographic symbols are used; otherwise plain ASCII fallbacks are
#' returned.
#'
#' @return A named list with the following character elements:
#' \describe{
#'   \item{\code{start}}{Symbol for section / pipeline start
#'     (\code{"\u25b6"} or \code{">"}).}
#'   \item{\code{step}}{Symbol for an informational step
#'     (\code{"\u2022"} or \code{"-"}).}
#'   \item{\code{done}}{Symbol for a successfully completed step
#'     (\code{"\u2713"} or \code{"v"}).}
#'   \item{\code{skip}}{Symbol for a skipped step
#'     (\code{"\u25cb"} or \code{"o"}).}
#'   \item{\code{warn}}{Symbol for a warning (\code{"!"}).}
#' }
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_prefix}}
#'
#' @keywords internal
#' @noRd
.ocm_symbols <- function() {
  if (.ocm_can_unicode()) {
    list(start = "\u25b6", step = "\u2022", done = "\u2713", skip = "\u25cb", warn = "!")
  } else {
    list(start = ">", step = "-", done = "v", skip = "o", warn = "!")
  }
}


#' Build a Styled Message Prefix
#'
#' Constructs a prefix string consisting of an optional indentation,
#' a coloured symbol, and a trailing space.
#' The symbol and colour are determined by \code{level}.
#'
#' @param level Character string indicating the message severity.
#'   Must be one of \code{"start"}, \code{"step"}, \code{"done"},
#'   \code{"skip"}, or \code{"warn"}.
#' @param indent Non-negative integer specifying the indentation depth.
#'   Each unit adds two spaces of leading whitespace.
#'
#' @return A single character string suitable for prepending to a
#'   console message.
#'
#' @details
#' Colour codes applied per level (when ANSI is available):
#' \describe{
#'   \item{\code{start}}{Bold cyan (\code{"1;36"}).}
#'   \item{\code{step}}{Blue (\code{"34"}).}
#'   \item{\code{done}}{Green (\code{"32"}).}
#'   \item{\code{skip}}{Grey (\code{"90"}).}
#'   \item{\code{warn}}{Yellow (\code{"33"}).}
#' }
#'
#' @seealso \code{.ocm_symbols()}, \code{.ocm_style()},
#'   \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_prefix <- function(level = c("start", "step", "done", "skip", "warn"), indent = 0) {
  level <- match.arg(level)
  symbol <- .ocm_symbols()[[level]]
  symbol <- switch(level,
                   start = .ocm_style(symbol, "1;36"),
                   step = .ocm_style(symbol, "34"),
                   done = .ocm_style(symbol, "32"),
                   skip = .ocm_style(symbol, "90"),
                   warn = .ocm_style(symbol, "33"),
                   symbol
  )

  paste0(strrep("  ", indent), symbol, " ")
}


#' Emit a Styled Console Message
#'
#' Sends a message to the user via \code{\link{message}}, prefixed with a
#' level-appropriate symbol and optional indentation.
#' Messages are silenced when the option \code{OdysseusCostModule.quiet} is
#' \code{TRUE}.
#'
#' @param ... Character strings that are concatenated (with no separator)
#'   to form the message body.
#' @param level Character string indicating the message severity.
#'   Must be one of \code{"step"} (default), \code{"start"}, \code{"done"},
#'   \code{"skip"}, or \code{"warn"}.
#' @param indent Non-negative integer specifying the indentation depth.
#'   Each unit adds two spaces of leading whitespace.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @section Options:
#' \describe{
#'   \item{\code{OdysseusCostModule.quiet}}{Logical.
#'     When \code{TRUE}, all messages emitted by this function are
#'     suppressed.
#'     Defaults to \code{FALSE}.}
#' }
#'
#' @seealso \code{\link{.ocm_prefix}}, \code{\link{.ocm_section}},
#'   \code{\link{.ocm_step}}, \code{\link{.ocm_done}},
#'   \code{\link{.ocm_skip}}
#'
#' @keywords internal
#' @noRd
.ocm_message <- function(..., level = c("step", "start", "done", "skip", "warn"), indent = 0) {
  level <- match.arg(level)

  if (isTRUE(getOption("OdysseusCostModule.quiet", FALSE))) {
    return(invisible(NULL))
  }

  message(.ocm_prefix(level = level, indent = indent), paste0(..., collapse = ""))
  invisible(NULL)
}


#' Create a Section Rule Line
#'
#' Builds a horizontal rule string with an embedded label, suitable for
#' visually separating sections in console output.
#' The total width is fixed at approximately 60 characters.
#'
#' @param label Character string to embed in the rule.
#'
#' @return A single character string of the form
#'   \code{"== <label> ====..."} (Unicode) or
#'   \code{"-- <label> ----..."} (ASCII).
#'
#' @seealso \code{\link{.ocm_can_unicode}}, \code{\link{.ocm_section}}
#'
#' @keywords internal
#' @noRd
.ocm_rule <- function(label) {
  width <- max(1L, 56L - nchar(label, type = "width"))
  if (.ocm_can_unicode()) {
    paste0("== ", label, " ", strrep("=", width))
  } else {
    paste0("-- ", label, " ", strrep("-", width))
  }
}


#' Emit a Section Header Message
#'
#' Convenience wrapper that emits a section-level message consisting of a
#' horizontal rule with an embedded title.
#'
#' @param title Character string used as the section heading.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{.ocm_rule()}, \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_section <- function(title) {
  .ocm_message(.ocm_rule(title), level = "start")
}


#' Emit a Step-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"step"} level.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{.ocm_message()}
#'
#' @keywords internal
#' @noRd
.ocm_step <- function(text, indent = 0) {
  .ocm_message(text, level = "step", indent = indent)
}


#' Emit a Done-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"done"} level, indicating successful completion.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{\link{.ocm_message}}
#'
#' @keywords internal
#' @noRd
.ocm_done <- function(text, indent = 0) {
  .ocm_message(text, level = "done", indent = indent)
}


#' Emit a Skip-Level Message
#'
#' Convenience wrapper around \code{\link{.ocm_message}} that emits a
#' message at the \code{"skip"} level, indicating a step was bypassed.
#'
#' @param text Character string containing the message body.
#' @param indent Non-negative integer specifying the indentation depth.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @seealso \code{\link{.ocm_message}}
#'
#' @keywords internal
#' @noRd
.ocm_skip <- function(text, indent = 0) {
  .ocm_message(text, level = "skip", indent = indent)
}


#' Persist a Temporary Table to a Permanent Schema
#'
#' Copies the contents of a SQL Server-style temporary table
#' (\code{#<tableName>}) into a permanent table in the specified schema
#' and creates a composite index on \code{cohort_definition_id} and
#' \code{subject_id} for efficient downstream querying.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param workDatabaseSchema Character string.
#'   The fully qualified schema name (e.g., \code{"scratch.dbo"}) where the
#'   permanent table will be created.
#' @param tableName Character string.
#'   The base name of both the source temporary table and the target
#'   permanent table.
#'   The temporary table is referenced as \code{#<tableName>}.
#' @param tempEmulationSchema Character string or \code{NULL}.
#'   Schema used for temporary-table emulation on platforms that do not
#'   natively support temp tables (e.g., Oracle, BigQuery).
#'   Passed through to
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'
#' @return Called for its side effect; returns \code{invisible(NULL)}
#'   implicitly.
#'   A confirmation message is emitted via \code{.ocm_done()}.
#'
#' @details
#' Two SQL statements are executed sequentially:
#' \enumerate{
#'   \item \code{SELECT * INTO <schema>.<table> FROM #<table>} — creates
#'     the permanent table.
#'   \item \code{CREATE INDEX idx_<table>_cohort ON <schema>.<table>
#'     (cohort_definition_id, subject_id)} — adds the index.
#' }
#' Both statements are rendered and translated for the target DBMS via
#' \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'
#' @seealso \code{\link{.dropTempTables}},
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}
#'
#' @keywords internal
.persistTempTable <- function(
    connection,
    workDatabaseSchema,
    tableName,
    tempEmulationSchema = NULL) {
  sql <- sprintf("SELECT * INTO %s.%s FROM #%s;", workDatabaseSchema, tableName, tableName)
  DatabaseConnector::renderTranslateExecuteSql(
    connection,
    sql = sql,
    tempEmulationSchema = tempEmulationSchema,
    dbms = attr(connection, "dbms")
  )
  # Create indexes
  indexSql <- sprintf(
    "CREATE INDEX idx_%s_cohort ON %s.%s (cohort_definition_id, subject_id);",
    tableName, workDatabaseSchema, tableName
  )
  DatabaseConnector::renderTranslateExecuteSql(
    connection,
    sql = indexSql,
    tempEmulationSchema = tempEmulationSchema,
    dbms = attr(connection, "dbms")
  )
  .ocm_done(sprintf("Persisted table %s.%s", workDatabaseSchema, tableName))
}


#' Drop Temporary Tables
#'
#' Drops one or more temporary tables from the database.
#' In addition to the tables specified in \code{tablesToDrop}, the function
#' automatically attempts to drop common utility temporary tables created
#' during a session, identified by \code{sessionPrefix}.
#'
#' @param connection A \code{\link[DatabaseConnector]{connect}} database
#'   connection object.
#' @param tablesToDrop Character vector of temporary table names to drop.
#'   Names should include the leading \code{#} if they are true temporary
#'   tables.
#' @param tempEmulationSchema Character string or \code{NULL}.
#'   Schema used for temporary-table emulation on platforms that do not
#'   natively support temp tables.
#'   Passed through to
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}.
#'
#' @return Called for its side effect; returns \code{invisible(NULL)}
#'   implicitly.
#'   A warning is issued for each table that cannot be dropped.
#'
#' @details
#' For each table, the function executes a conditional drop:
#' \preformatted{
#'   IF OBJECT_ID('tempdb..<table>', 'U') IS NOT NULL
#'     DROP TABLE <table>;
#' }
#' Errors during individual drops are caught and converted to warnings
#' so that remaining tables are still processed.
#'
#' @seealso \code{\link{.persistTempTable}},
#'   \code{\link[DatabaseConnector]{renderTranslateExecuteSql}}
#'
#' @keywords internal
.dropTempTables <- function(connection, tablesToDrop, tempEmulationSchema = NULL) {
  tables <- c(
    "#cost_aw_tmp",
    "#person_time_tmp"
  ) |> union(tablesToDrop)


  for (tbl in tables) {
    sql <- sprintf("IF OBJECT_ID('tempdb..%s', 'U') IS NOT NULL DROP TABLE %s;", tbl, tbl)
    tryCatch(
      {
        DatabaseConnector::renderTranslateExecuteSql(
          connection,
          sql = sql,
          tempEmulationSchema = tempEmulationSchema
        )
      },
      error = function(e) {
        warning(sprintf("Could not drop %s: %s", tbl, e$message))
      }
    )
  }
}


#' Get Cost Domain Configuration
#'
#' Returns the configuration for all OMOP CDM cost domains used in
#' cost analyses, including the domain identifier, source table name,
#' date column, primary-key column, and concept column for each domain.
#'
#' @return A named \code{list} of domain configurations.
#'   Each element is itself a list with the following components:
#'   \describe{
#'     \item{\code{id}}{Integer.
#'       The OMOP CDM domain identifier.}
#'     \item{\code{table}}{Character.
#'       The CDM table name (e.g., \code{"drug_exposure"}).}
#'     \item{\code{dateColumn}}{Character.
#'       The column containing the event start date.}
#'     \item{\code{idColumn}}{Character.
#'       The primary-key column of the table.}
#'     \item{\code{conceptColumn}}{Character.
#'       The column containing the standard concept identifier.}
#'   }
#'
#'   The following domains are included:
#'   \code{Condition}, \code{Drug}, \code{Procedure}, \code{Device},
#'   \code{Measurement}, \code{Observation}, and \code{Visit}.
#'
#' @examples
#' \dontrun{
#' domains <- getCostDomains()
#' domains$Drug$table
#' # [1] "drug_exposure"
#' }
#'
#' @seealso \code{.getDomainConceptColumn()}
#'
#' @keywords internal
#' @noRd
getCostDomains <- function() {
  list(
    Condition = list(
      id = 19,
      table = "condition_occurrence",
      dateColumn = "condition_start_date",
      idColumn = "condition_occurrence_id",
      conceptColumn = "condition_concept_id"
    ),
    Drug = list(
      id = 13,
      table = "drug_exposure",
      dateColumn = "drug_exposure_start_date",
      idColumn = "drug_exposure_id",
      conceptColumn = "drug_concept_id"
    ),
    Procedure = list(
      id = 10,
      table = "procedure_occurrence",
      dateColumn = "procedure_date",
      idColumn = "procedure_occurrence_id",
      conceptColumn = "procedure_concept_id"
    ),
    Device = list(
      id = 17,
      table = "device_exposure",
      dateColumn = "device_exposure_start_date",
      idColumn = "device_exposure_id",
      conceptColumn = "device_concept_id"
    ),
    Measurement = list(
      id = 21,
      table = "measurement",
      dateColumn = "measurement_date",
      idColumn = "measurement_id",
      conceptColumn = "measurement_concept_id"
    ),
    Observation = list(
      id = 27,
      table = "observation",
      dateColumn = "observation_date",
      idColumn = "observation_id",
      conceptColumn = "observation_concept_id"
    ),
    Visit = list(
      id = 8,
      table = "visit_occurrence",
      dateColumn = "visit_start_date",
      idColumn = "visit_occurrence_id",
      conceptColumn = "visit_concept_id"
    )
  )
}


#' Get the Concept Column Name for a Domain
#'
#' Retrieves the name of the standard concept identifier column for a
#' specified OMOP CDM domain.
#'
#' @param domain Character string.
#'   The domain name, which must match one of the names returned by
#'   \code{\link{getCostDomains}} (e.g., \code{"Drug"},
#'   \code{"Procedure"}).
#'   Matching is case-sensitive.
#'
#' @return A single character string containing the concept column name
#'   (e.g., \code{"drug_concept_id"}).
#'
#' @examples
#' \dontrun{
#' .getDomainConceptColumn("Drug")
#' # [1] "drug_concept_id"
#' }
#'
#' @seealso \code{\link{getCostDomains}}
#'
#' @keywords internal
#' @noRd
.getDomainConceptColumn <- function(domain) {
  domains <- getCostDomains()
  if (!domain %in% names(domains)) {
    stop(sprintf("Unknown domain: %s", domain))
  }
  return(domains[[domain]]$conceptColumn)
}


#' List Valid Cost Measures
#'
#' Returns the complete set of cost-measure column names recognised by the
#' package.
#' These correspond to columns in the OMOP CDM \code{cost} table.
#'
#' @return A character vector of valid cost measure names:
#'   \code{"total_charge"}, \code{"total_cost"}, \code{"total_paid"},
#'   \code{"paid_by_payer"}, \code{"paid_by_patient"},
#'   \code{"paid_patient_copay"}, \code{"paid_patient_coinsurance"},
#'   and \code{"paid_patient_deductible"}.
#'
#' @seealso \code{\link{getCostDomains}}
#'
#' @keywords internal
#' @noRd
.validCostMeasures <- function() {
  c(
    "total_charge",
    "total_cost", "total_paid", "paid_by_payer", "paid_by_patient",
    "paid_patient_copay", "paid_patient_coinsurance",
    "paid_patient_deductible"
  )
}


#' Validate a Time-Window Specification
#'
#' Checks that a time-window list contains all required fields and that
#' each field is of the correct type and value.
#' The function is intended to be called at the top of user-facing
#' functions that accept a \code{window} argument.
#'
#' @param window A list with at least four named elements:
#'   \describe{
#'     \item{\code{startWith}}{Character, either \code{"start"} or
#'       \code{"end"}.
#'       Indicates which cohort date anchors the window start.}
#'     \item{\code{startOffset}}{Integer-valued numeric scalar.
#'       Number of days to offset from the anchor date for the window
#'       start (negative values look before the anchor).}
#'     \item{\code{endWith}}{Character, either \code{"start"} or
#'       \code{"end"}.
#'       Indicates which cohort date anchors the window end.}
#'     \item{\code{endOffset}}{Integer-valued numeric scalar.
#'       Number of days to offset from the anchor date for the window
#'       end.}
#'   }
#'
#' @return \code{invisible(TRUE)} if all validations pass.
#'
#' @section Errors:
#' The function calls \code{\link{stop}} with a descriptive message if:
#' \itemize{
#'   \item \code{window} is not a list or has fewer than four elements.
#'   \item Any of the required fields is missing.
#'   \item \code{startWith} or \code{endWith} is not one of
#'     \code{"start"} / \code{"end"}.
#'   \item \code{startOffset} or \code{endOffset} is not a single,
#'     non-missing, integer-valued numeric value.
#' }
#'
#' @examples
#' \dontrun{
#' .validateWindow(list(
#'   startWith   = "start",
#'   startOffset = -30L,
#'   endWith     = "end",
#'   endOffset   = 0L
#' ))
#' # invisible(TRUE)
#' }
#'
#' @keywords internal
#' @noRd
.validateWindow <- function(window) {
  requiredNames <- c("startWith", "startOffset", "endWith", "endOffset")

  if (!is.list(window) || length(window) < 4) {
    stop("`window` must be a list with at least 4 elements", call. = FALSE)
  }

  missingNames <- setdiff(requiredNames, names(window))
  if (length(missingNames) > 0) {
    stop(
      sprintf("`window` is missing required fields: %s", paste(missingNames, collapse = ", ")),
      call. = FALSE
    )
  }

  if (!is.character(window$startWith) || length(window$startWith) != 1 ||
      is.na(window$startWith) || !window$startWith %in% c("start", "end")) {
    stop("`window$startWith` must be either 'start' or 'end'", call. = FALSE)
  }

  if (!is.character(window$endWith) || length(window$endWith) != 1 ||
      is.na(window$endWith) || !window$endWith %in% c("start", "end")) {
    stop("`window$endWith` must be either 'start' or 'end'", call. = FALSE)
  }

  if (!is.numeric(window$startOffset) || length(window$startOffset) != 1 ||
      is.na(window$startOffset) || window$startOffset != as.integer(window$startOffset)) {
    stop("`window$startOffset` must be a single integer-like value", call. = FALSE)
  }

  if (!is.numeric(window$endOffset) || length(window$endOffset) != 1 ||
      is.na(window$endOffset) || window$endOffset != as.integer(window$endOffset)) {
    stop("`window$endOffset` must be a single integer-like value", call. = FALSE)
  }

  invisible(TRUE)
}


#' Normalise Window(s) to a Named List
#'
#' Accepts either a single analysis-window list or a list of windows and
#' returns a named list of validated windows.  When a single window is given
#' it is wrapped in a one-element list with the name \code{"default"}.
#'
#' @param windows A single window list (with elements \code{startWith},
#'   \code{startOffset}, \code{endWith}, \code{endOffset}) **or** a list
#'   of such window lists.
#'
#' @return A named list of validated window lists.
#'
#' @keywords internal
#' @noRd
.normalizeWindows <- function(windows) {
  # Single window: a list with the 4 known elements
  if (is.list(windows) && all(c("startWith", "startOffset", "endWith", "endOffset") %in% names(windows))) {
    .validateWindow(windows)
    return(list(default = windows))
  }

  # Multiple windows: must be a list of lists

  if (!is.list(windows) || length(windows) == 0L) {
    stop("`windows` must be a non-empty list of window specifications.", call. = FALSE)
  }

  # Assign default names if missing
  if (is.null(names(windows))) {
    names(windows) <- paste0("window_", seq_along(windows))
  } else {
    unnamed <- names(windows) == ""
    if (any(unnamed)) {
      names(windows)[unnamed] <- paste0("window_", which(unnamed))
    }
  }

  # Validate each window
  for (nm in names(windows)) {
    tryCatch(
      .validateWindow(windows[[nm]]),
      error = function(e) {
        stop(sprintf("Window '%s': %s", nm, conditionMessage(e)), call. = FALSE)
      }
    )
  }

  windows
}


#' Check Required Packages and Minimum Versions
#'
#' Verifies that one or more packages are installed and, optionally, that
#' they meet minimum (or exact) version requirements.
#' When packages are missing or outdated, the function can invoke a custom
#' action, offer an interactive installation prompt, or stop with an
#' informative error message.
#'
#' @param pkg Character vector of package names to check.
#' @param reason Optional character string providing context for why the
#'   packages are needed.
#'   Included in error / prompt messages when packages are missing.
#' @param version Optional character vector of required package versions,
#'   recycled to the length of \code{pkg}.
#'   Use \code{NA} for entries where no version constraint is needed.
#' @param compare Optional character vector of comparison operators
#'   (e.g., \code{">="}, \code{"=="}, \code{">"}, \code{"<="}, \code{"<"},
#'   \code{"!="}) recycled to the length of \code{pkg}.
#'   Defaults to \code{">="} when \code{version} is supplied without
#'   \code{compare}.
#' @param action Optional function to call when packages are missing or
#'   outdated.
#'   The function receives named arguments \code{pkg} (character vector of
#'   packages that need attention), \code{version}, \code{compare}, and
#'   \code{reason}.
#'   When provided, no interactive prompt or error is raised by
#'   \code{check_installed} itself.
#' @param call The call to include in error messages.
#'   Defaults to \code{sys.call(-1L)} (the caller's call).
#'
#' @return \code{invisible(TRUE)} if all packages are installed and meet
#'   version requirements.
#'   \code{invisible(FALSE)} if a custom \code{action} was invoked.
#'   Otherwise the function does not return (it calls \code{\link{stop}}).
#'
#' @details
#' The checking proceeds in three phases:
#' \enumerate{
#'   \item \strong{Availability} — each package is tested with
#'     \code{\link{requireNamespace}}.
#'   \item \strong{Version} — for packages that are installed, the
#'     installed version is compared against the required version using
#'     \code{\link[utils]{compareVersion}}.
#'   \item \strong{Resolution} — if any packages are missing or outdated:
#'     \itemize{
#'       \item If \code{action} is a function, it is called and the
#'         function returns \code{invisible(FALSE)}.
#'       \item In an interactive session, the user is prompted via
#'         \code{\link[utils]{menu}} to install / update.
#'         After installation the packages are re-checked; an error is
#'         thrown if installation failed.
#'       \item In a non-interactive session (or if the user declines),
#'         an error is thrown with an \code{install.packages()} command
#'         the user can copy-paste.
#'     }
#' }
#'
#' @examples
#' \dontrun{
#' # Simple availability check
#' check_installed("ggplot2")
#'
#' # With version requirement
#' check_installed("dplyr", version = "1.1.0")
#'
#' # Multiple packages with mixed requirements
#' check_installed(
#'   pkg     = c("rlang", "cli"),
#'   version = c("1.0.0", NA),
#'   reason  = "for tidy evaluation support"
#' )
#' }
#'
#' @seealso \code{\link{requireNamespace}},
#'   \code{\link[utils]{packageVersion}},
#'   \code{\link[utils]{compareVersion}},
#'   \code{\link[utils]{install.packages}}
#'
#' @keywords internal
#' @noRd
check_installed <- function(pkg,
                            reason = NULL,
                            version = NULL,
                            compare = NULL,
                            action = NULL,
                            call = sys.call(-1L)) {

  # --- input validation ---

  if (!is.character(pkg) || length(pkg) == 0L) {
    stop("`pkg` must be a character vector of package names.", call. = FALSE)
  }

  if (!is.null(version)) {
    version <- rep_len(as.character(version), length(pkg))
  }

  if (!is.null(compare)) {
    compare <- rep_len(as.character(compare), length(pkg))
  } else if (!is.null(version)) {
    compare <- rep_len(">=", length(pkg))
  }

  # --- check each package ---
  missing_pkg     <- character(0L)
  needs_update    <- character(0L)
  missing_reasons <- character(0L)

  for (i in seq_along(pkg)) {
    p <- pkg[i]

    if (!requireNamespace(p, quietly = TRUE)) {
      missing_pkg <- c(missing_pkg, p)
      next
    }

    # version check
    if (!is.null(version) && !is.na(version[i])) {
      cmp <- if (!is.null(compare)) compare[i] else ">="
      current <- as.character(utils::packageVersion(p))
      satisfied <- utils::compareVersion(current, version[i])

      ok <- switch(cmp,
                   ">="  = satisfied >= 0L,
                   ">"   = satisfied >  0L,
                   "=="  = satisfied == 0L,
                   "<="  = satisfied <= 0L,
                   "<"   = satisfied <  0L,
                   "!="  = satisfied != 0L,
                   stop(sprintf("Unknown comparison operator `%s`.", cmp), call. = FALSE)
      )

      if (!ok) {
        needs_update <- c(needs_update, p)
        missing_reasons <- c(
          missing_reasons,
          sprintf(
            "  - %s (installed: %s, required: %s %s)",
            p, current, cmp, version[i]
          )
        )
      }
    }
  }

  # --- nothing to do ---
  if (length(missing_pkg) == 0L && length(needs_update) == 0L) {
    return(invisible(TRUE))
  }

  # --- build informative message ---
  parts <- character(0L)

  if (length(missing_pkg) > 0L) {
    noun <- if (length(missing_pkg) == 1L) "package" else "packages"
    parts <- c(parts, sprintf(
      "The following %s %s required but not installed:\n  - %s",
      noun,
      if (length(missing_pkg) == 1L) "is" else "are",
      paste(missing_pkg, collapse = "\n  - ")
    ))
  }

  if (length(needs_update) > 0L) {
    noun <- if (length(needs_update) == 1L) "package" else "packages"
    parts <- c(parts, sprintf(
      "The following %s %s installed but %s an update:\n%s",
      noun,
      if (length(needs_update) == 1L) "is" else "are",
      if (length(needs_update) == 1L) "needs" else "need",
      paste(missing_reasons, collapse = "\n")
    ))
  }

  msg <- paste(parts, collapse = "\n\n")

  if (!is.null(reason)) {
    msg <- paste0(msg, "\n\nReason: ", reason)
  }

  # --- custom action ---
  if (is.function(action)) {
    action(pkg      = c(missing_pkg, needs_update),
           version  = version,
           compare  = compare,
           reason   = reason)
    return(invisible(FALSE))
  }

  # --- interactive: offer to install ---
  all_needed <- unique(c(missing_pkg, needs_update))

  if (interactive()) {
    message(msg)
    ans <- utils::menu(
      choices = c("Yes", "No"),
      title   = sprintf(
        "\nWould you like to install/update %s now?",
        paste(all_needed, collapse = ", ")
      )
    )

    if (identical(ans, 1L)) {
      utils::install.packages(all_needed)

      # re-check after installation
      still_bad <- character(0L)
      for (p in all_needed) {
        if (!requireNamespace(p, quietly = TRUE)) {
          still_bad <- c(still_bad, p)
        }
      }
      if (length(still_bad) > 0L) {
        stop(
          sprintf(
            "Installation failed for: %s",
            paste(still_bad, collapse = ", ")
          ),
          call. = FALSE
        )
      }
      return(invisible(TRUE))
    }
  }

  # --- non-interactive or user declined ---
  install_cmd <- sprintf(
    'install.packages(%s)',
    if (length(all_needed) == 1L) {
      sprintf('"%s"', all_needed)
    } else {
      sprintf('c(%s)', paste(sprintf('"%s"', all_needed), collapse = ", "))
    }
  )

  stop(
    sprintf("%s\n\nRun `%s` to install.", msg, install_cmd),
    call. = FALSE
  )
}

