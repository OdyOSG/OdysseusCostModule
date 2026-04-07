--============================================================
-- 1) Create @overall_cost temp table
--============================================================
CREATE TABLE IF NOT EXISTS @overall_cost (
    cohort_definition_id   BIGINT          NOT NULL,
    subject_id             BIGINT          NOT NULL,
    event_date             DATE            NOT NULL,
    cost_measure           VARCHAR(50)     NOT NULL,
    cost_domain_id         VARCHAR(50)     NOT NULL,
    cost_value             DECIMAL(18, 2)  NULL,
    adjusted_cost_value    DECIMAL(18, 6)  NULL,
    analysis_type          VARCHAR(50)     NOT NULL DEFAULT 'overall'
);

--============================================================
-- 2) Insert overall cost for a single domain (@domain_id)
--    Parameterized: iterated per domain from R
--============================================================
INSERT INTO @overall_cost (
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
  w.person_id AS subject_id,
  evt.@domain_date_column AS event_date,
  '@cost_measure' AS cost_measure,
  'Overall' AS cost_domain_id,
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
  {@cpi_adjustment} ? {
  CAST(SUM(
    CASE '@cost_measure'
      WHEN 'total_cost' THEN ISNULL(c.total_cost, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'total_paid' THEN ISNULL(c.total_paid, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'paid_by_payer' THEN ISNULL(c.paid_by_payer, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'paid_by_patient' THEN ISNULL(c.paid_by_patient, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'paid_patient_copay' THEN ISNULL(c.paid_patient_copay, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'paid_patient_coinsurance' THEN ISNULL(c.paid_patient_coinsurance, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'paid_patient_deductible' THEN ISNULL(c.paid_patient_deductible, 0) * ISNULL(cpi.adjustment_factor, 1)
      WHEN 'total_charge' THEN ISNULL(c.total_charge, 0) * ISNULL(cpi.adjustment_factor, 1)
      ELSE 0
    END
  ) AS DECIMAL(18,6))} : {NULL} AS adjusted_cost_value
FROM @analysis_window w
INNER JOIN @cdm_database_schema.@domain_table evt
  ON evt.person_id = w.person_id
 AND evt.@domain_date_column >= w.window_start_date
 AND evt.@domain_date_column <= w.window_end_date
INNER JOIN @cdm_database_schema.cost c
  ON c.cost_domain_id = '@domain_id'
 AND c.cost_event_id  = evt.@domain_id_column
{@cpi_adjustment} ? {
LEFT JOIN @cpi_adj_table cpi
  ON cpi.year = YEAR(evt.@domain_date_column)
}
WHERE 1 = 1
  {@exclude_negative == 'TRUE'} ? {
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
        END >= 0
  }
GROUP BY
  w.cohort_definition_id,
  w.person_id,
  evt.@domain_date_column;
