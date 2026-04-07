#' Create Mock OMOP CDM 5.4 Data in DuckDB
#'
#' Creates a synthetic OMOP CDM 5.4-like schema in DuckDB for package testing,
#' including all standard table names and populated rows for key clinical,
#' vocabulary, and cost tables.
#'
#' @param dbPath Path to the DuckDB database file. Use ":memory:" for in-memory.
#' @param nPersons Number of synthetic persons to generate. Default is 100.
#' @param seed Random seed for reproducible data generation.
#'
#' @return A list with:
#' \describe{
#'   \item{connection}{An open DuckDB DBI connection.}
#'   \item{tableNames}{Character vector of created OMOP CDM 5.4 table names.}
#' }
#'
#' @export
createMockDuckdbOmopCdm <- function(dbPath = ":memory:", nPersons = 100L, seed = 1L) {

  check_installed("duckdb", "Please install the 'duckdb' package to use this function.")
  check_installed("DBI", "Please install the 'DBI' package to use this function.")

  if (!is.numeric(nPersons) || length(nPersons) != 1 || is.na(nPersons) ||
    nPersons != as.integer(nPersons) || nPersons < 1) {
    stop("`nPersons` must be a single positive integer.", call. = FALSE)
  }
  nPersons <- as.integer(nPersons)

  set.seed(seed)
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = dbPath, read_only = FALSE))

  # OMOP CDM 5.4 table set (standardized table names).
  tableNames <- c(
    "cdm_source",
    "person",
    "observation_period",
    "visit_occurrence",
    "visit_detail",
    "condition_occurrence",
    "drug_exposure",
    "procedure_occurrence",
    "device_exposure",
    "measurement",
    "observation",
    "death",
    "note",
    "note_nlp",
    "specimen",
    "fact_relationship",
    "location",
    "care_site",
    "provider",
    "payer_plan_period",
    "cost",
    "drug_era",
    "dose_era",
    "condition_era",
    "metadata",
    "episode",
    "episode_event",
    "concept",
    "vocabulary",
    "domain",
    "concept_class",
    "concept_relationship",
    "relationship",
    "concept_synonym",
    "concept_ancestor",
    "source_to_concept_map",
    "drug_strength"
  )

  # Core vocabulary tables used by concept set resolution.
  DBI::dbWriteTable(
    con,
    "domain",
    data.frame(
      domain_id = c("Condition", "Drug", "Procedure", "Device", "Measurement", "Observation", "Visit"),
      domain_name = c("Condition", "Drug", "Procedure", "Device", "Measurement", "Observation", "Visit"),
      domain_concept_id = as.integer(c(19, 13, 10, 17, 21, 27, 8)),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "vocabulary",
    data.frame(
      vocabulary_id = c("OMOP", "SNOMED"),
      vocabulary_name = c("OMOP generated", "SNOMED"),
      vocabulary_reference = c("mock", "mock"),
      vocabulary_version = c("v5.4", "v5.4"),
      vocabulary_concept_id = as.integer(c(0, 0)),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "concept_class",
    data.frame(
      concept_class_id = c("Clinical Finding", "Ingredient", "Procedure", "Visit"),
      concept_class_name = c("Clinical Finding", "Ingredient", "Procedure", "Visit"),
      concept_class_concept_id = as.integer(c(0, 0, 0, 0)),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  concepts <- data.frame(
    concept_id = as.integer(c(0, 8, 10, 13, 17, 19, 21, 27, 1001, 1002, 1003, 2001, 2002, 3001, 4001, 5001, 6001)),
    concept_name = c(
      "No matching concept",
      "Visit",
      "Procedure",
      "Drug",
      "Device",
      "Condition",
      "Measurement",
      "Observation",
      "Mock condition A",
      "Mock condition B",
      "Mock condition C",
      "Mock drug A",
      "Mock drug B",
      "Mock procedure A",
      "Mock device A",
      "Mock measurement A",
      "Mock observation A"
    ),
    domain_id = c(
      "Metadata",
      "Visit",
      "Procedure",
      "Drug",
      "Device",
      "Condition",
      "Measurement",
      "Observation",
      "Condition",
      "Condition",
      "Condition",
      "Drug",
      "Drug",
      "Procedure",
      "Device",
      "Measurement",
      "Observation"
    ),
    vocabulary_id = c(rep("OMOP", 8), rep("SNOMED", 9)),
    concept_class_id = c(
      rep("Clinical Finding", 7),
      "Clinical Finding",
      "Clinical Finding",
      "Clinical Finding",
      "Clinical Finding",
      "Ingredient",
      "Ingredient",
      "Procedure",
      "Procedure",
      "Clinical Finding",
      "Clinical Finding"
    ),
    standard_concept = c(rep("S", 17)),
    concept_code = as.character(c(0, 8, 10, 13, 17, 19, 21, 27, 1001, 1002, 1003, 2001, 2002, 3001, 4001, 5001, 6001)),
    valid_start_date = as.Date(rep("1970-01-01", 17)),
    valid_end_date = as.Date(rep("2099-12-31", 17)),
    invalid_reason = rep(NA_character_, 17),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "concept", concepts, overwrite = TRUE)

  conceptAncestor <- data.frame(
    ancestor_concept_id = as.integer(c(1001, 1001, 2001, 2001)),
    descendant_concept_id = as.integer(c(1001, 1002, 2001, 2002)),
    min_levels_of_separation = as.integer(c(0, 1, 0, 1)),
    max_levels_of_separation = as.integer(c(0, 1, 0, 1))
  )
  DBI::dbWriteTable(con, "concept_ancestor", conceptAncestor, overwrite = TRUE)

  DBI::dbWriteTable(
    con,
    "concept_relationship",
    data.frame(
      concept_id_1 = integer(),
      concept_id_2 = integer(),
      relationship_id = character(),
      valid_start_date = as.Date(character()),
      valid_end_date = as.Date(character()),
      invalid_reason = character(),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "relationship",
    data.frame(
      relationship_id = character(),
      relationship_name = character(),
      is_hierarchical = character(),
      defines_ancestry = character(),
      reverse_relationship_id = character(),
      relationship_concept_id = integer(),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "concept_synonym",
    data.frame(
      concept_id = integer(),
      concept_synonym_name = character(),
      language_concept_id = integer(),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "source_to_concept_map",
    data.frame(
      source_code = character(),
      source_concept_id = integer(),
      source_vocabulary_id = character(),
      source_code_description = character(),
      target_concept_id = integer(),
      target_vocabulary_id = character(),
      valid_start_date = as.Date(character()),
      valid_end_date = as.Date(character()),
      invalid_reason = character(),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  DBI::dbWriteTable(
    con,
    "drug_strength",
    data.frame(
      drug_concept_id = integer(),
      ingredient_concept_id = integer(),
      amount_value = numeric(),
      amount_unit_concept_id = integer(),
      numerator_value = numeric(),
      numerator_unit_concept_id = integer(),
      denominator_value = numeric(),
      denominator_unit_concept_id = integer(),
      box_size = integer(),
      valid_start_date = as.Date(character()),
      valid_end_date = as.Date(character()),
      invalid_reason = character(),
      stringsAsFactors = FALSE
    ),
    overwrite = TRUE
  )

  personIds <- as.integer(seq_len(nPersons))
  birthYear <- sample(1940:2010, nPersons, replace = TRUE)
  genderConcept <- sample(c(8507L, 8532L), nPersons, replace = TRUE)

  person <- data.frame(
    person_id = personIds,
    gender_concept_id = genderConcept,
    year_of_birth = as.integer(birthYear),
    month_of_birth = as.integer(sample(1:12, nPersons, replace = TRUE)),
    day_of_birth = as.integer(sample(1:28, nPersons, replace = TRUE)),
    birth_datetime = as.POSIXct(sprintf("%d-01-01", birthYear), tz = "UTC"),
    race_concept_id = as.integer(8527L),
    ethnicity_concept_id = as.integer(38003564L),
    location_id = as.integer(1L),
    provider_id = as.integer(1L),
    care_site_id = as.integer(1L),
    person_source_value = paste0("P", personIds),
    gender_source_value = ifelse(genderConcept == 8507L, "M", "F"),
    gender_source_concept_id = as.integer(genderConcept),
    race_source_value = rep("Unknown", nPersons),
    race_source_concept_id = as.integer(0L),
    ethnicity_source_value = rep("Unknown", nPersons),
    ethnicity_source_concept_id = as.integer(0L),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "person", person, overwrite = TRUE)

  observationPeriod <- data.frame(
    observation_period_id = personIds,
    person_id = personIds,
    observation_period_start_date = as.Date("2019-01-01"),
    observation_period_end_date = as.Date("2022-12-31"),
    period_type_concept_id = as.integer(32817L)
  )
  DBI::dbWriteTable(con, "observation_period", observationPeriod, overwrite = TRUE)

  visitIds <- as.integer(seq_len(nPersons * 2L))
  visitPerson <- rep(personIds, each = 2)
  visitStart <- as.Date("2020-01-01") + sample(0:730, length(visitIds), replace = TRUE)
  visitEnd <- visitStart + sample(0:3, length(visitIds), replace = TRUE)

  visitOccurrence <- data.frame(
    visit_occurrence_id = visitIds,
    person_id = as.integer(visitPerson),
    visit_concept_id = as.integer(sample(c(9201L, 9202L, 9203L), length(visitIds), replace = TRUE)),
    visit_start_date = visitStart,
    visit_start_datetime = as.POSIXct(visitStart),
    visit_end_date = visitEnd,
    visit_end_datetime = as.POSIXct(visitEnd),
    visit_type_concept_id = as.integer(44818518L),
    provider_id = as.integer(1L),
    care_site_id = as.integer(1L),
    visit_source_value = paste0("V", visitIds),
    visit_source_concept_id = as.integer(0L),
    admitted_from_concept_id = as.integer(0L),
    admitted_from_source_value = rep("", length(visitIds)),
    discharged_to_concept_id = as.integer(0L),
    discharged_to_source_value = rep("", length(visitIds)),
    preceding_visit_occurrence_id = as.integer(NA),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "visit_occurrence", visitOccurrence, overwrite = TRUE)

  conditionOccurrence <- data.frame(
    condition_occurrence_id = personIds,
    person_id = personIds,
    condition_concept_id = as.integer(sample(c(1001L, 1002L, 1003L), nPersons, replace = TRUE)),
    condition_start_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    condition_start_datetime = as.POSIXct(NA),
    condition_end_date = as.Date("2020-01-01") + sample(1:730, nPersons, replace = TRUE),
    condition_end_datetime = as.POSIXct(NA),
    condition_type_concept_id = as.integer(32817L),
    condition_status_concept_id = as.integer(0L),
    stop_reason = rep(NA_character_, nPersons),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    condition_source_value = paste0("C", personIds),
    condition_source_concept_id = as.integer(0L),
    condition_status_source_value = rep(NA_character_, nPersons),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "condition_occurrence", conditionOccurrence, overwrite = TRUE)

  drugExposure <- data.frame(
    drug_exposure_id = personIds,
    person_id = personIds,
    drug_concept_id = as.integer(sample(c(2001L, 2002L), nPersons, replace = TRUE)),
    drug_exposure_start_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    drug_exposure_start_datetime = as.POSIXct(NA),
    drug_exposure_end_date = as.Date("2020-01-01") + sample(1:730, nPersons, replace = TRUE),
    drug_exposure_end_datetime = as.POSIXct(NA),
    verbatim_end_date = as.Date(NA),
    drug_type_concept_id = as.integer(38000177L),
    stop_reason = rep(NA_character_, nPersons),
    refills = as.integer(0L),
    quantity = as.numeric(1),
    days_supply = as.integer(30L),
    sig = rep(NA_character_, nPersons),
    route_concept_id = as.integer(0L),
    lot_number = rep(NA_character_, nPersons),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    drug_source_value = paste0("D", personIds),
    drug_source_concept_id = as.integer(0L),
    route_source_value = rep(NA_character_, nPersons),
    dose_unit_source_value = rep(NA_character_, nPersons),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "drug_exposure", drugExposure, overwrite = TRUE)

  procedureOccurrence <- data.frame(
    procedure_occurrence_id = personIds,
    person_id = personIds,
    procedure_concept_id = as.integer(3001L),
    procedure_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    procedure_datetime = as.POSIXct(NA),
    procedure_end_date = as.Date(NA),
    procedure_end_datetime = as.POSIXct(NA),
    procedure_type_concept_id = as.integer(32817L),
    modifier_concept_id = as.integer(0L),
    quantity = as.integer(1L),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    procedure_source_value = paste0("PR", personIds),
    procedure_source_concept_id = as.integer(0L),
    modifier_source_value = rep(NA_character_, nPersons),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "procedure_occurrence", procedureOccurrence, overwrite = TRUE)

  deviceExposure <- data.frame(
    device_exposure_id = personIds,
    person_id = personIds,
    device_concept_id = as.integer(4001L),
    device_exposure_start_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    device_exposure_start_datetime = as.POSIXct(NA),
    device_exposure_end_date = as.Date(NA),
    device_exposure_end_datetime = as.POSIXct(NA),
    device_type_concept_id = as.integer(32817L),
    unique_device_id = paste0("U", personIds),
    quantity = as.integer(1L),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    device_source_value = paste0("DV", personIds),
    device_source_concept_id = as.integer(0L),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "device_exposure", deviceExposure, overwrite = TRUE)

  measurement <- data.frame(
    measurement_id = personIds,
    person_id = personIds,
    measurement_concept_id = as.integer(5001L),
    measurement_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    measurement_datetime = as.POSIXct(NA),
    measurement_time = rep(NA_character_, nPersons),
    measurement_type_concept_id = as.integer(32817L),
    operator_concept_id = as.integer(0L),
    value_as_number = stats::runif(nPersons, min = 1, max = 100),
    value_as_concept_id = as.integer(0L),
    unit_concept_id = as.integer(0L),
    range_low = as.numeric(0),
    range_high = as.numeric(100),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    measurement_source_value = paste0("M", personIds),
    measurement_source_concept_id = as.integer(0L),
    unit_source_value = rep(NA_character_, nPersons),
    value_source_value = rep(NA_character_, nPersons),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "measurement", measurement, overwrite = TRUE)

  observation <- data.frame(
    observation_id = personIds,
    person_id = personIds,
    observation_concept_id = as.integer(6001L),
    observation_date = as.Date("2020-01-01") + sample(0:700, nPersons, replace = TRUE),
    observation_datetime = as.POSIXct(NA),
    observation_type_concept_id = as.integer(32817L),
    value_as_number = as.numeric(NA),
    value_as_string = rep(NA_character_, nPersons),
    value_as_concept_id = as.integer(0L),
    qualifier_concept_id = as.integer(0L),
    unit_concept_id = as.integer(0L),
    provider_id = as.integer(1L),
    visit_occurrence_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    visit_detail_id = as.integer(NA),
    observation_source_value = paste0("O", personIds),
    observation_source_concept_id = as.integer(0L),
    unit_source_value = rep(NA_character_, nPersons),
    qualifier_source_value = rep(NA_character_, nPersons),
    value_source_value = rep(NA_character_, nPersons),
    observation_event_id = as.integer(NA),
    obs_event_field_concept_id = as.integer(NA),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "observation", observation, overwrite = TRUE)

  cost <- data.frame(
    cost_id = personIds,
    cost_event_id = as.integer(sample(visitIds, nPersons, replace = TRUE)),
    cost_domain_id = rep("Visit", nPersons),
    cost_type_concept_id = as.integer(32817L),
    currency_concept_id = as.integer(44818668L),
    total_charge = round(stats::runif(nPersons, min = 100, max = 10000), 2),
    total_cost = round(stats::runif(nPersons, min = 80, max = 9000), 2),
    total_paid = round(stats::runif(nPersons, min = 50, max = 8000), 2),
    paid_by_payer = round(stats::runif(nPersons, min = 30, max = 6000), 2),
    paid_by_patient = round(stats::runif(nPersons, min = 10, max = 2000), 2),
    paid_patient_copay = round(stats::runif(nPersons, min = 0, max = 400), 2),
    paid_patient_coinsurance = round(stats::runif(nPersons, min = 0, max = 400), 2),
    paid_patient_deductible = round(stats::runif(nPersons, min = 0, max = 500), 2),
    paid_by_primary = as.numeric(NA),
    paid_ingredient_cost = as.numeric(NA),
    paid_dispensing_fee = as.numeric(NA),
    payer_plan_period_id = as.integer(NA),
    amount_allowed = as.numeric(NA),
    revenue_code_concept_id = as.integer(0L),
    revenue_code_source_value = rep(NA_character_, nPersons),
    drg_concept_id = as.integer(0L),
    drg_source_value = rep(NA_character_, nPersons),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "cost", cost, overwrite = TRUE)

  DBI::dbWriteTable(
    con,
    "cdm_source",
    data.frame(
      cdm_source_name = "Mock DuckDB OMOP CDM 5.4",
      cdm_source_abbreviation = "MOCK54",
      cdm_holder = "OdysseusCostModule",
      source_description = "Synthetic test data",
      source_documentation_reference = "",
      cdm_etl_reference = "",
      source_release_date = as.Date("2026-01-01"),
      cdm_release_date = as.Date("2026-01-01"),
      cdm_version = "5.4",
      vocabulary_version = "mock-v1"
    ),
    overwrite = TRUE
  )

  emptyTableSql <- c(
    "CREATE OR REPLACE TABLE visit_detail (visit_detail_id INTEGER, person_id INTEGER, visit_detail_concept_id INTEGER, visit_detail_start_date DATE, visit_detail_end_date DATE, visit_detail_type_concept_id INTEGER, provider_id INTEGER, care_site_id INTEGER, visit_detail_source_value VARCHAR, visit_detail_source_concept_id INTEGER, admitted_from_concept_id INTEGER, admitted_from_source_value VARCHAR, discharged_to_source_value VARCHAR, discharged_to_concept_id INTEGER, preceding_visit_detail_id INTEGER, visit_detail_parent_id INTEGER, visit_occurrence_id INTEGER)",
    "CREATE OR REPLACE TABLE death (person_id INTEGER, death_date DATE, death_datetime TIMESTAMP, death_type_concept_id INTEGER, cause_concept_id INTEGER, cause_source_value VARCHAR, cause_source_concept_id INTEGER)",
    "CREATE OR REPLACE TABLE note (note_id INTEGER, person_id INTEGER, note_date DATE, note_datetime TIMESTAMP, note_type_concept_id INTEGER, note_class_concept_id INTEGER, note_title VARCHAR, note_text VARCHAR, encoding_concept_id INTEGER, language_concept_id INTEGER, provider_id INTEGER, visit_occurrence_id INTEGER, visit_detail_id INTEGER, note_source_value VARCHAR)",
    "CREATE OR REPLACE TABLE note_nlp (note_nlp_id INTEGER, note_id INTEGER, section_concept_id INTEGER, snippet VARCHAR, \"offset\" VARCHAR, lexical_variant VARCHAR, note_nlp_concept_id INTEGER, note_nlp_source_concept_id INTEGER, nlp_system VARCHAR, nlp_date DATE, nlp_datetime TIMESTAMP, term_exists VARCHAR, term_temporal VARCHAR, term_modifiers VARCHAR)",
    "CREATE OR REPLACE TABLE specimen (specimen_id INTEGER, person_id INTEGER, specimen_concept_id INTEGER, specimen_type_concept_id INTEGER, specimen_date DATE, specimen_datetime TIMESTAMP, quantity DOUBLE, unit_concept_id INTEGER, anatomic_site_concept_id INTEGER, disease_status_concept_id INTEGER, specimen_source_id VARCHAR, specimen_source_value VARCHAR, unit_source_value VARCHAR, anatomic_site_source_value VARCHAR, disease_status_source_value VARCHAR)",
    "CREATE OR REPLACE TABLE fact_relationship (domain_concept_id_1 INTEGER, fact_id_1 INTEGER, domain_concept_id_2 INTEGER, fact_id_2 INTEGER, relationship_concept_id INTEGER)",
    "CREATE OR REPLACE TABLE location (location_id INTEGER, address_1 VARCHAR, address_2 VARCHAR, city VARCHAR, state VARCHAR, zip VARCHAR, county VARCHAR, location_source_value VARCHAR, country_concept_id INTEGER, country_source_value VARCHAR, latitude DOUBLE, longitude DOUBLE)",
    "CREATE OR REPLACE TABLE care_site (care_site_id INTEGER, care_site_name VARCHAR, place_of_service_concept_id INTEGER, location_id INTEGER, care_site_source_value VARCHAR, place_of_service_source_value VARCHAR)",
    "CREATE OR REPLACE TABLE provider (provider_id INTEGER, provider_name VARCHAR, npi VARCHAR, dea VARCHAR, specialty_concept_id INTEGER, care_site_id INTEGER, year_of_birth INTEGER, gender_concept_id INTEGER, provider_source_value VARCHAR, specialty_source_value VARCHAR, specialty_source_concept_id INTEGER, gender_source_value VARCHAR, gender_source_concept_id INTEGER)",
    "CREATE OR REPLACE TABLE payer_plan_period (payer_plan_period_id INTEGER, person_id INTEGER, payer_plan_period_start_date DATE, payer_plan_period_end_date DATE, payer_concept_id INTEGER, payer_source_value VARCHAR, payer_source_concept_id INTEGER, plan_concept_id INTEGER, plan_source_value VARCHAR, plan_source_concept_id INTEGER, sponsor_concept_id INTEGER, sponsor_source_value VARCHAR, sponsor_source_concept_id INTEGER, family_source_value VARCHAR, stop_reason_concept_id INTEGER, stop_reason_source_value VARCHAR, stop_reason_source_concept_id INTEGER)",
    "CREATE OR REPLACE TABLE drug_era (drug_era_id INTEGER, person_id INTEGER, drug_concept_id INTEGER, drug_era_start_date DATE, drug_era_end_date DATE, drug_exposure_count INTEGER, gap_days INTEGER)",
    "CREATE OR REPLACE TABLE dose_era (dose_era_id INTEGER, person_id INTEGER, drug_concept_id INTEGER, unit_concept_id INTEGER, dose_value DOUBLE, dose_era_start_date DATE, dose_era_end_date DATE)",
    "CREATE OR REPLACE TABLE condition_era (condition_era_id INTEGER, person_id INTEGER, condition_concept_id INTEGER, condition_era_start_date DATE, condition_era_end_date DATE, condition_occurrence_count INTEGER)",
    "CREATE OR REPLACE TABLE metadata (metadata_concept_id INTEGER, metadata_type_concept_id INTEGER, name VARCHAR, value_as_string VARCHAR, value_as_concept_id INTEGER, value_as_number DOUBLE, metadata_date DATE, metadata_datetime TIMESTAMP)",
    "CREATE OR REPLACE TABLE episode (episode_id INTEGER, person_id INTEGER, episode_concept_id INTEGER, episode_start_date DATE, episode_start_datetime TIMESTAMP, episode_end_date DATE, episode_end_datetime TIMESTAMP, episode_parent_id INTEGER, episode_number INTEGER, episode_object_concept_id INTEGER, episode_type_concept_id INTEGER, episode_source_value VARCHAR, episode_source_concept_id INTEGER)",
    "CREATE OR REPLACE TABLE episode_event (episode_id INTEGER, event_id INTEGER, episode_event_field_concept_id INTEGER)"
  )
  invisible(lapply(emptyTableSql, function(sql) DBI::dbExecute(con, sql)))

  list(connection = con, tableNames = tableNames)
}
