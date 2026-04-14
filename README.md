# OdysseusCostModule

> Healthcare Cost Analysis Module for OMOP Common Data Model

[![R](https://img.shields.io/badge/R-%3E%3D%204.2.0-blue)](https://cran.r-project.org/)
[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](LICENSE)

---

## Overview

**OdysseusCostModule** computes healthcare cost metrics for patient cohorts stored in observational databases that conform to the [OMOP CDM](https://ohdsi.github.io/CommonDataModel/) (v5.4). It provides a structured plan-execute workflow for calculating:

- **Overall costs** — aggregate cost statistics across the full cohort
- **Domain-level costs** — costs broken down by clinical domain (Condition, Drug, Procedure, Visit, etc.)
- **Concept-set costs** — costs attributed to specific clinical concepts or concept hierarchies

Results are normalised to per-person-per-year (PPPY) and per-person-per-month (PPPM) estimates and include distributional statistics (mean, median, percentiles). Multiple analysis windows (e.g., baseline, first year, full cohort) can be computed in a single run, with each window's results tagged by `window_id`.

---

## Installation

```r
# Install from GitHub
remotes::install_github("AlexanderAlexeyuk/OdysseusCostModule")
```

**Dependencies** (installed automatically):

| Package             | Role                                  |
|---------------------|---------------------------------------|
| `DatabaseConnector` | Database connectivity (multi-backend) |
| `SqlRender`         | SQL dialect translation               |
| `jsonlite`          | Concept-set JSON parsing              |

Optional (for testing and vignettes): `duckdb`, `DBI`, `testthat`, `knitr`, `rmarkdown`.

---

## Quick Start

### 1. Create a connection

```r
library(OdysseusCostModule)
library(DatabaseConnector)

connectionDetails <- DatabaseConnector::createConnectionDetails(
  dbms     = "postgresql",
  server   = "your-server/your-database",
  user     = "your_user",
  password = "your_password",
  port     = 5432
)
```

### 2. Define analysis windows

```r
windows <- list(
  baseline = list(
    startWith   = "start",
    startOffset = -365,
    endWith     = "start",
    endOffset   = -1
  ),
  first_year = list(
    startWith   = "start",
    startOffset = 0,
    endWith     = "start",
    endOffset   = 365
  ),
  full_cohort = list(
    startWith   = "start",
    startOffset = 0,
    endWith     = "end",
    endOffset   = 0
  )
)
```

Each window is defined relative to the cohort entry (`"start"`) or exit (`"end"`) date, with offsets in days. Negative offsets go backward in time.

### 3. Build an analysis plan

```r
plan <- planAnalysis(
  useOverallCost = list(
    compute                 = TRUE,
    excludeZeroCostPatients = TRUE,
    excludeNegativeCosts    = TRUE,
    costMeasures            = c("total_charge", "total_paid")
  ),
  useDomainCost = list(
    compute                 = TRUE,
    domainsToUse            = c("Condition", "Drug", "Procedure", "Visit"),
    costMeasures            = c("total_charge", "total_paid"),
    excludeNegativeCosts    = TRUE
  ),
  useConceptSetCost = list(
    compute      = TRUE,
    conceptSets  = list(
      diabetes = list(items = list(
        list(concept = list(CONCEPT_ID = 201826L), includeDescendants = TRUE),
        list(concept = list(CONCEPT_ID = 443238L), includeDescendants = TRUE)
      )),
      hypertension = list(items = list(
        list(concept = list(CONCEPT_ID = 1718517L), includeDescendants = TRUE)
      ))
    ),
    domains              = c("Condition"),
    costMeasures         = c("total_charge", "total_paid"),
    excludeNegativeCosts = TRUE
  ),
  analysisWindows = windows   # optional: embed windows in the plan
)

print(plan)
```

### 4. Execute the analysis

```r
results <- executeCostAnalysis(
  plan                 = plan,
  connectionDetails    = connectionDetails,
  cdmDatabaseSchema    = "cdm",
  cohortDatabaseSchema = "results",
  cohortTable          = "cohort",
  cohortIds            = c(1L, 2L),
  workDatabaseSchema   = "results",
  aggregateResults     = TRUE
)
```

### 5. Inspect results

```r
# Cost statistics per window
head(results$costMetrics)

# Distributional statistics (percentiles)
head(results$costDistribution)
```

Result data frames include a `window_id` column and the window boundary columns (`start_with`, `start_offset`, `end_with`, `end_offset`) so you can pivot or filter by window easily.

---

## Analysis Windows

A window specification controls which days relative to cohort entry/exit are included in the cost calculation:

| Field          | Type      | Description                                          |
|----------------|-----------|------------------------------------------------------|
| `startWith`    | character | Anchor for the window start: `"start"` or `"end"`   |
| `startOffset`  | integer   | Days offset from the anchor (negative = before)      |
| `endWith`      | character | Anchor for the window end: `"start"` or `"end"`     |
| `endOffset`    | integer   | Days offset from the anchor                          |

**Examples:**

```r
# 30-day post-index window
list(startWith = "start", startOffset = 0, endWith = "start", endOffset = 30)

# 365-day pre-index baseline
list(startWith = "start", startOffset = -365, endWith = "start", endOffset = -1)

# Full cohort observation period
list(startWith = "start", startOffset = 0, endWith = "end", endOffset = 0)
```

---

## Cost Measures

The following cost columns from the OMOP CDM `cost` table are supported:

| Measure                       | Description                          |
|-------------------------------|--------------------------------------|
| `total_charge`                | Total billed amount                  |
| `total_cost`                  | Total cost to provider               |
| `total_paid`                  | Total amount paid                    |
| `paid_by_payer`               | Amount paid by the payer             |
| `paid_by_patient`             | Amount paid by the patient           |
| `paid_patient_copay`          | Patient copay portion                |
| `paid_patient_coinsurance`    | Patient coinsurance portion          |
| `paid_patient_deductible`     | Patient deductible portion           |

---

## Database Backends

OdysseusCostModule works with any database backend supported by [`DatabaseConnector`](https://ohdsi.github.io/DatabaseConnector/):

- PostgreSQL
- Microsoft SQL Server
- Oracle
- Google BigQuery
- Amazon Redshift
- DuckDB (for local/testing use)

SQL is automatically translated to the target dialect via [`SqlRender`](https://ohdsi.github.io/SqlRender/).

---

## Low-Level API

For advanced use, the individual computation functions can be called directly:

```r
connection <- DatabaseConnector::connect(connectionDetails)

# Overall cohort costs
computeOverallCost(connection, cdmDatabaseSchema, cohortDatabaseSchema,
                   cohortTable, cohortIds, costMeasures = "total_paid")

# Domain-level costs
computeCostByDomain(connection, cdmDatabaseSchema, cohortDatabaseSchema,
                    cohortTable, cohortIds, domainsToUse = c("Drug", "Procedure"),
                    costMeasures = "total_paid")

# Concept-set costs
computeCostByConceptSet(connection, cdmDatabaseSchema, cohortDatabaseSchema,
                        cohortTable, cohortIds, conceptSets = myConceptSets,
                        costMeasures = "total_paid")

DatabaseConnector::disconnect(connection)
```

---

## Testing with Mock Data

A built-in DuckDB mock CDM is available for local development and testing:

```r
mock <- createMockDuckdbOmopCdm(nPersons = 200, seed = 42)

results <- runAllCosts(
  connection           = mock$connection,
  cdmDatabaseSchema    = "main",
  cohortDatabaseSchema = "main",
  cohortTable          = "cohort",
  cohortIds            = 1L,
  workDatabaseSchema   = "main",
  windows              = list(
    full = list(startWith = "start", startOffset = 0,
                endWith   = "end",   endOffset   = 0)
  ),
  which        = c("overall", "domain"),
  costMeasures = "total_charge"
)

DBI::dbDisconnect(mock$connection, shutdown = TRUE)
```

---

## Package Structure

```
R/
  plan.R                  # planAnalysis(), print.CostAnalysisPlan()
  executeCostAnalysis.R   # executeCostAnalysis()
  runAllCosts.R           # runAllCosts() — main orchestration
  computeOverallCost.R    # computeOverallCost()
  computeCostByDomain.R   # computeCostByDomain()
  computeCostByConceptSet.R # computeCostByConceptSet()
  computeCostStatistics.R # computeCostStatistics()
  buildConceptSetQuery.R  # buildConceptSetQuery(), buildConceptSetQueries()
  createWindows.R         # .createAnalysisWindows() (internal)
  calculatePersonTime.R   # .calculatePersonTime() (internal)
  mockDuckdbOmop.R        # createMockDuckdbOmopCdm()
  utils.R                 # internal helpers
inst/sql/sql_server/      # SqlRender-parameterised SQL templates
```

---

## License

Apache License 2.0 — see [LICENSE](LICENSE) for details.

## Author

Alexander Alexeyuk — <AlexanderAlexeyuk@gmail.com>
