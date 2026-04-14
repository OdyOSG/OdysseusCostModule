-- Create the result table
IF OBJECT_ID('tempdb..#cost_dist_tmp', 'U') IS NOT NULL
  DROP TABLE #cost_dist_tmp;

CREATE TABLE #cost_dist_tmp (
  cohort_definition_id BIGINT,
  window_id VARCHAR(255),
  analysis_type VARCHAR(20),
  cost_domain_id VARCHAR(50),
  avg_value FLOAT,
  stdev_value FLOAT,
  min_value FLOAT,
  p10_value FLOAT,
  p25_value FLOAT,
  median_value FLOAT,
  p75_value FLOAT,
  p90_value FLOAT,
  max_value FLOAT
);

-- Insert using CTEs (more compatible)
WITH ranked_data AS (
  SELECT
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,  -- ADDED
    @stat_column AS value_cost,
    ROW_NUMBER() OVER (PARTITION BY cohort_definition_id, window_id, analysis_type, cost_domain_id ORDER BY @stat_column) AS rn,  -- ADDED cost_domain_id
    COUNT(*) OVER (PARTITION BY cohort_definition_id, window_id, analysis_type, cost_domain_id) AS cnt  -- ADDED cost_domain_id
  FROM #overall_cost_tmp
  WHERE @stat_column IS NOT NULL
),
percentile_values AS (
  SELECT
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,  -- ADDED
    MAX(CASE WHEN rn = CEILING(cnt * 0.10) THEN value_cost END) AS p10_value,
    MAX(CASE WHEN rn = CEILING(cnt * 0.25) THEN value_cost END) AS p25_value,
    MAX(CASE WHEN rn = CEILING(cnt * 0.50) THEN value_cost END) AS median_value,
    MAX(CASE WHEN rn = CEILING(cnt * 0.75) THEN value_cost END) AS p75_value,
    MAX(CASE WHEN rn = CEILING(cnt * 0.90) THEN value_cost END) AS p90_value
  FROM ranked_data
  GROUP BY cohort_definition_id, window_id, analysis_type, cost_domain_id
),
basic_stats AS (
  SELECT
    cohort_definition_id,
    window_id,
    analysis_type,
    cost_domain_id,
    AVG(CAST(@stat_column AS FLOAT)) AS avg_value,
    STDEV(@stat_column) AS stdev_value,
    MIN(@stat_column) AS min_value,
    MAX(@stat_column) AS max_value
  FROM #overall_cost_tmp
  WHERE @stat_column IS NOT NULL
  GROUP BY cohort_definition_id, window_id, analysis_type, cost_domain_id
)
INSERT INTO #cost_dist_tmp (
  cohort_definition_id,
  window_id,
  analysis_type,
  cost_domain_id,
  avg_value,
  stdev_value,
  min_value,
  p10_value,
  p25_value,
  median_value,
  p75_value,
  p90_value,
  max_value
)
SELECT
  b.cohort_definition_id,
  b.window_id,
  b.analysis_type,
  b.cost_domain_id,
  b.avg_value,
  b.stdev_value,
  b.min_value,
  p.p10_value,
  p.p25_value,
  p.median_value,
  p.p75_value,
  p.p90_value,
  b.max_value
FROM basic_stats b
INNER JOIN percentile_values p
  ON b.cohort_definition_id = p.cohort_definition_id
  AND b.window_id = p.window_id
  AND b.analysis_type = p.analysis_type
  AND b.cost_domain_id = p.cost_domain_id;
