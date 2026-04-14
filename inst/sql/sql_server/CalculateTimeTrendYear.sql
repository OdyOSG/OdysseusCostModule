WITH person_year_costs AS (
  SELECT
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,
    cost_measure,
    subject_id,
    YEAR(event_date) AS trend_year
      SUM(cost_value)   AS person_total_cost
  FROM #overall_cost_tmp
  WHERE event_date IS NOT NULL
    {@min_year_filter} ? { AND YEAR(event_date) >= @min_year }
    {@max_year_filter} ? { AND YEAR(event_date) <= @max_year }
  GROUP BY
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,
    cost_measure,
    subject_id,
    YEAR(event_date)
),
ranked_costs AS (
  SELECT
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,
    cost_measure,
    trend_year,
    person_total_cost,
    ROW_NUMBER() OVER (
      PARTITION BY cohort_definition_id, window_id, analysis_type, cost_domain_id, cost_measure, trend_year
      ORDER BY person_total_cost
    ) AS rn,
    COUNT(*) OVER (
      PARTITION BY cohort_definition_id, window_id, analysis_type, cost_domain_id, cost_measure, trend_year
    ) AS cnt
  FROM person_year_costs
)
SELECT
  pyc.cohort_definition_id,
  pyc.window_id,
  pyc.analysis_type,
  pyc.cost_domain_id,
  pyc.cost_measure,
  pyc.trend_year,
  CAST(COALESCE(SUM(pyc.person_total_cost), 0) AS DECIMAL(18, 6)) AS total_cost,
  CAST(COALESCE(AVG(pyc.person_total_cost), 0) AS DECIMAL(18, 6)) AS avg_cost_per_person,
  CAST(MAX(CASE WHEN rc.rn = CEILING(rc.cnt * 0.5) THEN rc.person_total_cost END) AS DECIMAL(18, 6)) AS median_cost_per_person,
  COUNT(DISTINCT pyc.subject_id) AS person_count,
  CAST(COUNT(*) AS INT) AS event_count
FROM person_year_costs pyc
LEFT JOIN ranked_costs rc
  ON rc.cohort_definition_id = pyc.cohort_definition_id
  AND rc.window_id = pyc.window_id
  AND rc.analysis_type = pyc.analysis_type
  AND rc.cost_domain_id = pyc.cost_domain_id
  AND rc.cost_measure = pyc.cost_measure
  AND rc.trend_year = pyc.trend_year
GROUP BY
  pyc.cohort_definition_id,
  pyc.window_id,
  pyc.analysis_type,
  pyc.cost_domain_id,
  pyc.cost_measure,
  pyc.trend_year;
