-- ============================================================
-- Compute Disease-Related Medical Costs (Article-Based)
-- ============================================================
-- METHODOLOGY (Samant et al., 2024):
-- 1. Identify Visits: Any Inpatient, Outpatient, or ED visit where the
--    disease diagnosis appears (matches "Primary or First 5 positions").
-- 2. Sum Costs: Include Visit, Procedure, Device, Observation, Measurement.
-- 3. Exclusions:
--    - Configurable excluded domains (default: Drug / Pharmacy)
--    - Negative or Zero costs

{DEFAULT @excluded_cost_domains = 'Drug'}

-- ============================================================
-- 0) Create result table if it does not exist
-- ============================================================
CREATE TABLE IF NOT EXISTS @result_table (
    cohort_definition_id   BIGINT          NOT NULL,
    subject_id             BIGINT          NOT NULL,
    event_date             DATE            NOT NULL,
    cost_measure           VARCHAR(50)     NOT NULL,
    cost_domain_id         VARCHAR(50)     NOT NULL,
    cost_value             BIGINT  NULL,
    adjusted_cost_value    BIGINT NULL,
    analysis_type          VARCHAR(50)     NOT NULL DEFAULT 'disease_related'
);

-- ============================================================
-- 1) Identify Qualifying Visits (Broader definition)
-- ============================================================
WITH disease_encounters AS (
  SELECT DISTINCT
    vo.visit_occurrence_id,
    vo.person_id,
    vo.visit_start_date
  FROM @cdm_database_schema.visit_occurrence vo
  JOIN @cdm_database_schema.condition_occurrence co
    ON vo.visit_occurrence_id = co.visit_occurrence_id
  JOIN (
    @disease_concept_set_sql
  ) cs
    ON co.condition_concept_id = cs.concept_id
  -- Note: The strict "Primary Only" filter for Inpatient is removed
  -- to align with the article's "Primary or DX1-DX5" inclusion criteria.
)

-- ============================================================
-- 2) Sum Costs for these Encounters
-- ============================================================
INSERT INTO @result_table (
  cohort_definition_id,
  subject_id,
  event_date,
  cost_measure,
  cost_domain_id,
  cost_value,
  adjusted_cost_value
)
SELECT
  w.cohort_definition_id,
  de.person_id AS subject_id,
  de.visit_start_date AS event_date,
  '@cost_measure' AS cost_measure,
  c.cost_domain_id,
  CAST(SUM(
    CASE '@cost_measure'
      WHEN 'total_cost' THEN ISNULL(c.total_cost, 0)
      WHEN 'total_paid' THEN ISNULL(c.total_paid, 0)
      WHEN 'paid_by_payer' THEN ISNULL(c.paid_by_payer, 0)
      WHEN 'paid_by_patient' THEN ISNULL(c.paid_by_patient, 0)
      WHEN 'paid_patient_copay' THEN ISNULL(c.paid_patient_copay, 0)
      WHEN 'paid_patient_coinsurance' THEN ISNULL(c.paid_patient_coinsurance, 0)
      WHEN 'paid_patient_deductible' THEN ISNULL(c.paid_patient_deductible, 0)
      WHEN 'total_charge' THEN ISNULL(c.total_charge, 0)
      ELSE 0
    END
  ) AS DECIMAL(18,2)) AS cost_value,
  NULL AS adjusted_cost_value,
  'disease_related' AS analysis_type
FROM disease_encounters de
JOIN @analysis_window w
  ON de.person_id = w.person_id
  AND de.visit_start_date >= w.window_start_date
  AND de.visit_start_date <= w.window_end_date
JOIN @cdm_database_schema.cost c
  ON (
    -- Link Cost to Visit directly
    (c.cost_domain_id = 'Visit' AND c.cost_event_id = de.visit_occurrence_id)
    OR
    -- Link Cost to Procedure occurring in the same visit
    (c.cost_domain_id = 'Procedure' AND EXISTS (
        SELECT 1 FROM @cdm_database_schema.procedure_occurrence po
        WHERE po.procedure_occurrence_id = c.cost_event_id
        AND po.visit_occurrence_id = de.visit_occurrence_id
    ))
    OR
    -- Link Cost to Device occurring in the same visit
    (c.cost_domain_id = 'Device' AND EXISTS (
        SELECT 1 FROM @cdm_database_schema.device_exposure dev
        WHERE dev.device_exposure_id = c.cost_event_id
        AND dev.visit_occurrence_id = de.visit_occurrence_id
    ))
    OR
    -- Link Cost to Observation occurring in the same visit
    (c.cost_domain_id = 'Observation' AND EXISTS (
        SELECT 1 FROM @cdm_database_schema.observation obs
        WHERE obs.observation_id = c.cost_event_id
        AND obs.visit_occurrence_id = de.visit_occurrence_id
    ))
    OR
    -- Link Cost to Measurement occurring in the same visit
    (c.cost_domain_id = 'Measurement' AND EXISTS (
        SELECT 1 FROM @cdm_database_schema.measurement meas
        WHERE meas.measurement_id = c.cost_event_id
        AND meas.visit_occurrence_id = de.visit_occurrence_id
    ))
    OR
    -- Link Cost to Drug occurring in the same visit
    (c.cost_domain_id = 'Drug' AND EXISTS (
        SELECT 1 FROM @cdm_database_schema.drug_exposure d
        WHERE d.drug_exposure_id = c.cost_event_id
        AND d.visit_occurrence_id = de.visit_occurrence_id
    ))
  )
WHERE c.cost_domain_id NOT IN (@excluded_cost_domains)
  AND CASE '@cost_measure'
        WHEN 'total_cost' THEN c.total_cost
        WHEN 'total_paid' THEN c.total_paid
        WHEN 'paid_by_payer' THEN c.paid_by_payer
        WHEN 'paid_by_patient' THEN c.paid_by_patient
        WHEN 'paid_patient_copay' THEN c.paid_patient_copay
        WHEN 'paid_patient_coinsurance' THEN c.paid_patient_coinsurance
        WHEN 'paid_patient_deductible' THEN c.paid_patient_deductible
        WHEN 'total_charge' THEN c.total_charge
        ELSE 0
      END > 0
GROUP BY
  w.cohort_definition_id,
  de.person_id,
  de.visit_start_date,
  c.cost_domain_id;
