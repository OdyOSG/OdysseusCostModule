<!-- README.md is generated from README.Rmd. Please edit that file -->



# OdysseusCostModule

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R CMD check](https://github.com/OdysseusAnalytics/OdysseusCostModule/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/OdysseusAnalytics/OdysseusCostModule/actions/workflows/R-CMD-check.yaml)
[![Codecov](https://codecov.io/gh/OdysseusAnalytics/OdysseusCostModule/branch/main/graph/badge.svg)](https://codecov.io/gh/OdysseusAnalytics/OdysseusCostModule)
<!-- badges: end -->

**OdysseusCostModule** computes healthcare cost metrics for cohorts stored in
observational databases that conform to the
[OMOP Common Data Model](https://ohdsi.github.io/CommonDataModel/).
It is part of the [Odysseus](https://odysseusinc.com/) ecosystem of OHDSI
analytical tools.

Key capabilities:

- **Overall, domain-level, and concept-set-level costs** in a single call
- **Per-person-per-year (PPPY) / per-person-per-month (PPPM)** normalised estimates
- **Full distributional statistics** — mean, SD, P10/P25/median/P75/P90
- **Encounter-based disease-attributed costs** (Samant et al. 2024 methodology)
- **Java-free concept set resolution** — CIRCE expressions resolved in pure R, no CirceR needed
- **Database-agnostic** — PostgreSQL, SQL Server, Oracle, BigQuery, Spark, and more

---

## Installation

Install the development version from GitHub:


``` r
# install.packages("remotes")
remotes::install_github("OdysseusAnalytics/OdysseusCostModule")
```

---

## Quick Start


``` r
library(OdysseusCostModule)
library(DatabaseConnector)

connectionDetails <- createConnectionDetails(
  dbms     = "postgresql",
  server   = "localhost/ohdsi",
  user     = "ohdsi_admin",
  password = Sys.getenv("DB_PASSWORD")
)

# 1-year post-index cost analysis for cohort 101
results <- runAllCosts(
  connectionDetails    = connectionDetails,
  cdmDatabaseSchema    = "cdm_v5",
  cohortDatabaseSchema = "results",
  cohortTable          = "cohort",
  cohortIds            = 101L,
  window = list(
    startWith   = "start",
    startOffset = 0L,
    endWith     = "start",
    endOffset   = 365L
  ),
  costMeasures = c("total_charge", "paid_by_patient"),
  which        = c("overall", "domain")
)

# results[[1]] — PPPY / PPPM normalised metrics
# results[[2]] — distributional statistics (mean, SD, deciles)
```

---

## Analysis Types

| `which` value | Function used | What it computes |
|---------------|---------------|-----------------|
| `"overall"` | `computeOverallCost()` | All-domain costs per person |
| `"domain"` | `computeCostByDomain()` | Costs partitioned by clinical domain |
| `"conceptSet"` | `computeCostByConceptSet()` | Costs for records matching CIRCE concept sets |

---

## Supported Cost Measures

Pass any combination to `costMeasures`:

| Value | Description |
|-------|-------------|
| `total_charge` | Amount billed by the provider |
| `total_cost` | Insurer's allowed / adjudicated amount |
| `total_paid` | Total amount paid (payer + patient) |
| `paid_by_payer` | Portion paid by the primary insurer |
| `paid_by_patient` | Total patient out-of-pocket |
| `paid_patient_copay` | Patient copayment |
| `paid_patient_coinsurance` | Patient coinsurance |
| `paid_patient_deductible` | Patient deductible contribution |

---

## Concept Sets Without Java

Concept set expressions exported from ATLAS (CIRCE JSON format) can be passed
directly as R lists or JSON strings. No CirceR or JVM required.


``` r
# Type 2 Diabetes — concept 201826 and all its SNOMED descendants
t2dm <- list(
  items = list(
    list(concept = list(CONCEPT_ID = 201826), includeDescendants = TRUE)
  )
)

results <- runAllCosts(
  connectionDetails    = connectionDetails,
  cdmDatabaseSchema    = "cdm_v5",
  cohortDatabaseSchema = "results",
  cohortTable          = "cohort",
  cohortIds            = 101L,
  window       = list(startWith = "start", startOffset = 0L,
                      endWith   = "start", endOffset   = 365L),
  costMeasures = "total_charge",
  which        = "conceptSet",
  conceptSets  = list(t2dm = t2dm)
)
```

---

## Analysis Windows

Define any time window relative to cohort entry (`"start"`) or exit (`"end"`):


``` r
# 30-day post-index
window_30d  <- list(startWith = "start", startOffset = 0L,
                    endWith   = "start", endOffset   = 30L)

# 6-month pre-index baseline
window_pre  <- list(startWith = "start", startOffset = -180L,
                    endWith   = "start", endOffset   = -1L)

# Full cohort observation period
window_full <- list(startWith = "start", startOffset = 0L,
                    endWith   = "end",   endOffset   = 0L)
```

---

## Disease-Related Costs

Compute encounter-based, disease-attributed costs following
[Samant et al. (2024)](https://doi.org/10.36469/jheor.2024.94505) — includes all
costs for inpatient / outpatient / ED encounters where the disease concept appears
as a primary or secondary diagnosis:


``` r
hf_cs <- list(items = list(
  list(concept = list(CONCEPT_ID = 316139L), includeDescendants = TRUE)
))

computeDiseaseRelatedCost(
  connection        = connection,
  cdmDatabaseSchema = "cdm_v5",
  conceptSet        = hf_cs,
  costMeasures      = "total_charge"
)
```

---

## Package Options

| Option | Effect |
|--------|--------|
| `OdysseusCostModule.quiet` | Suppress all progress messages |
| `OdysseusCostModule.useAnsi` | Force on/off ANSI terminal colours |
| `OdysseusCostModule.useUnicode` | Force on/off Unicode symbols |


``` r
# Suppress messages in batch jobs or R Markdown reports
withr::with_options(
  list(OdysseusCostModule.quiet = TRUE),
  runAllCosts(...)
)
```

---

## Vignettes

| Vignette | Topic |
|----------|-------|
| `vignette("introduction", package = "OdysseusCostModule")` | Architecture, OMOP cost domain overview, package options |
| `vignette("getting-started", package = "OdysseusCostModule")` | Full walkthrough: connection → analysis → results |
| `vignette("concept-sets", package = "OdysseusCostModule")` | CIRCE format, building concept set expressions, Java-free resolution |
| `vignette("advanced", package = "OdysseusCostModule")` | Outlier trimming, disease-related costs, Oracle/BigQuery setup, visualisation |

---

## License

Apache License 2.0 — see [LICENSE.md](LICENSE.md).

