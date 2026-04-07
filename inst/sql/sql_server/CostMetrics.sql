-- ============================================================
-- Calculate Cost Metrics with Normalization
-- ============================================================
-- ============================================================
-- 1. Overall Cost Metrics (All Domains Combined)
-- ============================================================

CREATE TABLE IF NOT EXISTS @result_table (
  cohort_definition_id BIGINT NOT NULL,
  analysis_type VARCHAR(20) DEFAULT 'cost_metrics' NOT NULL,
  cost_domain_id VARCHAR(50) NOT NULL,
  cost_measure VARCHAR(50) NOT NULL,
  -- Original cost metrics
  total_cost  BIGINT,
  cost_pppy DECIMAL(18, 1) NULL,
  cost_pppq DECIMAL(18, 1) NULL,
  cost_pppm DECIMAL(18, 1) NULL,
  -- Adjusted cost metrics
  total_adjusted_cost BIGINT,
  adjusted_cost_pppy DECIMAL(18, 1) NULL,
  adjusted_cost_pppq DECIMAL(18, 1) NULL,
  adjusted_cost_pppm DECIMAL(18, 1) NULL,
  -- Denominators
  total_person_years DECIMAL(18, 1) NULL,
  total_person_quarters DECIMAL(18, 1) NULL,
  total_person_months DECIMAL(18, 1) NULL,  -- FIXED
  total_person_days INT NULL,
  person_count INT NULL
);

INSERT INTO @result_table (
  cohort_definition_id,
  analysis_type,
  cost_domain_id,  -- ADDED
  cost_measure,
  total_cost,
  cost_pppy,
  cost_pppq,
  cost_pppm,
  total_adjusted_cost,
  adjusted_cost_pppy,
  adjusted_cost_pppq,
  adjusted_cost_pppm,
  total_person_years,
  total_person_quarters,
  total_person_months,
  total_person_days,
  person_count
)
SELECT
  oc.cohort_definition_id,
  oc.analysis_type,
  oc.cost_domain_id,  -- ADDED
  oc.cost_measure,
  -- Original cost metrics
  COALESCE(SUM(oc.cost_value), 0) AS total_cost,
  COALESCE(SUM(oc.cost_value) / NULLIF(SUM(pt.person_years), 0), 0) AS cost_pppy,
  COALESCE(SUM(oc.cost_value) / NULLIF(SUM(pt.person_quarters), 0), 0) AS cost_pppq,
  COALESCE(SUM(oc.cost_value) / NULLIF(SUM(pt.person_months), 0), 0) AS cost_pppm,
  -- Adjusted cost metrics
  COALESCE(SUM(oc.adjusted_cost_value), 0) AS total_adjusted_cost,
  COALESCE(SUM(oc.adjusted_cost_value) / NULLIF(SUM(pt.person_years), 0), 0) AS adjusted_cost_pppy,
  COALESCE(SUM(oc.adjusted_cost_value) / NULLIF(SUM(pt.person_quarters), 0), 0) AS adjusted_cost_pppq,
  COALESCE(SUM(oc.adjusted_cost_value) / NULLIF(SUM(pt.person_months), 0), 0) AS adjusted_cost_pppm,
  -- Denominators
  SUM(pt.person_years) AS total_person_years,
  SUM(pt.person_quarters) AS total_person_quarters,
  SUM(pt.person_months) AS total_person_months,
  SUM(pt.person_days) AS total_person_days,
  COUNT(DISTINCT oc.subject_id) AS person_count
FROM @source_table oc
INNER JOIN #@person_time pt
  ON pt.person_id = oc.subject_id
 AND pt.cohort_definition_id = oc.cohort_definition_id
GROUP BY
  oc.cohort_definition_id,
  oc.analysis_type,
  oc.cost_domain_id,  -- ADDED
  oc.cost_measure;
