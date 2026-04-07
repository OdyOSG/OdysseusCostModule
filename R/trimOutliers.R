# Internal helper: person-level total cost trimming (quantile-based, DB-agnostic)
.trimPersonTotalQuantile <- function(
    connection,
    workDatabaseSchema,
    overallCostTable,
    outlierUpperQuantile,
    outlierMinPersons,
    winsorizeInsteadOfDelete,
    tempEmulationSchema = NULL) {
  .ocm_step("Applying person-level total cost outlier trimming", indent = 1)

  # 1) Pull aggregated cost per person, per cohort, per cost_measure
  # SQL is DB-agnostic: SUM + GROUP BY only.
  aggSql <- SqlRender::render(
    "
    SELECT
      cohort_definition_id,
      subject_id,
      cost_measure,
      SUM(cost_value) AS total_cost
    FROM @overall_cost
    GROUP BY cohort_definition_id, subject_id, cost_measure;",
    overall_cost = overallCostTable
  )
  aggSql <- SqlRender::translate(
    aggSql,
    targetDialect = attr(connection, "dbms"),
    tempEmulationSchema = tempEmulationSchema
  )

  personCost <- DatabaseConnector::querySql(
    connection = connection,
    sql = aggSql
  )

  if (nrow(personCost) == 0) {
    .ocm_skip("No rows in overall cost table; skipping outlier trimming.", indent = 2)
    return(invisible(NULL))
  }

  # Normalize column names to lower case
  colnames(personCost) <- tolower(colnames(personCost))

  # 2) Compute thresholds in R (DB-agnostic)
  # For each cohort + cost_measure, compute the upper quantile.
  # Count records per group first
  groupCounts <- aggregate(
    list(n = personCost$total_cost),
    by = list(
      cohort_definition_id = personCost$cohort_definition_id,
      cost_measure = personCost$cost_measure
    ),
    FUN = length
  )

  # Filter groups with sufficient persons
  validGroups <- groupCounts[groupCounts$n >= outlierMinPersons, ]

  if (nrow(validGroups) == 0) {
    .ocm_skip("No strata with sufficient persons for outlier trimming; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # Compute thresholds for valid groups
  thresholds <- do.call(rbind, lapply(seq_len(nrow(validGroups)), function(i) {
    row <- validGroups[i, ]
    mask <- personCost$cohort_definition_id == row$cohort_definition_id &
      personCost$cost_measure == row$cost_measure
    subdata <- personCost[mask, ]
    threshold_val <- quantile(subdata$total_cost, probs = outlierUpperQuantile, na.rm = TRUE, names = FALSE)
    data.frame(
      cohort_definition_id = row$cohort_definition_id,
      cost_measure = row$cost_measure,
      threshold = as.numeric(threshold_val),
      stringsAsFactors = FALSE
    )
  }))

  if (nrow(thresholds) == 0) {
    .ocm_skip("No strata with sufficient persons for outlier trimming; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # 3) Flag outlier subjects in R
  personWithThreshold <- merge(
    personCost,
    thresholds,
    by = c("cohort_definition_id", "cost_measure"),
    all.x = FALSE
  )

  personWithFlag <- personWithThreshold[personWithThreshold$total_cost > personWithThreshold$threshold, ]

  if (nrow(personWithFlag) == 0) {
    .ocm_skip("No outlier persons detected at the chosen quantile; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # 4) Upload the set of outlier subjects into a temp table
  outlierTableName <- paste0("#oc_outliers_", as.integer(runif(1, 1, 1e6)))

  outlierUpload <- unique(personWithFlag[, c("cohort_definition_id", "subject_id", "cost_measure", "threshold")])

  DatabaseConnector::insertTable(
    connection = connection,
    tableName = outlierTableName,
    data = outlierUpload,
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE
  )

  # 5) Apply trimming in SQL: DELETE or winsorize in @overall_cost
  if (!winsorizeInsteadOfDelete) {
    # DELETE all cost rows for outlier persons in the affected strata
    delSql <- SqlRender::render(
      "
      DELETE FROM @overall_cost
      WHERE EXISTS (
        SELECT 1
        FROM @outlier_table o
        WHERE o.cohort_definition_id = @overall_cost.cohort_definition_id
          AND o.subject_id = @overall_cost.subject_id
          AND o.cost_measure = @overall_cost.cost_measure
      );",
      overall_cost = overallCostTable,
      outlier_table = outlierTableName
    )
    delSql <- SqlRender::translate(
      delSql,
      targetDialect = attr(connection, "dbms"),
      tempEmulationSchema = tempEmulationSchema
    )
    DatabaseConnector::executeSql(connection, delSql)
  } else {
    # Winsorization: cap cost_value at threshold for outlier persons
    updSql <- SqlRender::render(
      "
      UPDATE oc
      SET oc.cost_value = o.threshold
      FROM @overall_cost oc
      JOIN @outlier_table o
        ON oc.cohort_definition_id = o.cohort_definition_id
       AND oc.subject_id = o.subject_id
       AND oc.cost_measure = o.cost_measure
      WHERE oc.cost_value > o.threshold;",
      overall_cost = overallCostTable,
      outlier_table = outlierTableName
    )
    updSql <- SqlRender::translate(
      updSql,
      targetDialect = attr(connection, "dbms"),
      tempEmulationSchema = tempEmulationSchema
    )
    DatabaseConnector::executeSql(connection, updSql)
  }

  invisible(NULL)
}



# Internal helper: person-level total cost trimming by domain (quantile-based, DB-agnostic)
.trimDomainPersonTotalQuantile <- function(
    connection,
    workDatabaseSchema,
    domainCostTable,
    outlierUpperQuantile,
    outlierMinPersons,
    winsorizeInsteadOfDelete,
    tempEmulationSchema = NULL) {
  .ocm_step("Applying person-level total cost by domain outlier trimming", indent = 1)

  # 1) Pull aggregated cost per person, per cohort, per cost_measure, per domain
  #    SQL is DB-agnostic: SUM + GROUP BY only.
  aggSql <- SqlRender::render(
    "
    SELECT
      cohort_definition_id,
      subject_id,
      cost_measure,
      cost_domain_id,
      SUM(cost_value) AS total_cost
    FROM @domain_cost
    GROUP BY cohort_definition_id, subject_id, cost_measure, cost_domain_id;",
    domain_cost = domainCostTable
  )
  aggSql <- SqlRender::translate(
    aggSql,
    targetDialect = attr(connection, "dbms"),
    tempEmulationSchema = tempEmulationSchema
  )

  personDomainCost <- DatabaseConnector::querySql(
    connection = connection,
    sql = aggSql
  )

  if (nrow(personDomainCost) == 0) {
    .ocm_skip("No rows in domain cost table; skipping outlier trimming.", indent = 2)
    return(invisible(NULL))
  }

  # Normalize column names
  colnames(personDomainCost) <- tolower(colnames(personDomainCost))

  # 2) Compute thresholds in R (DB-agnostic)
  #    For each cohort + cost_measure + cost_domain_id, compute the upper quantile.
  # Count records per group first
  groupCounts <- aggregate(
    list(n = personDomainCost$total_cost),
    by = list(
      cohort_definition_id = personDomainCost$cohort_definition_id,
      cost_measure = personDomainCost$cost_measure,
      cost_domain_id = personDomainCost$cost_domain_id
    ),
    FUN = length
  )

  # Filter groups with sufficient persons
  validGroups <- groupCounts[groupCounts$n >= outlierMinPersons, ]

  if (nrow(validGroups) == 0) {
    .ocm_skip("No domain strata with sufficient persons for outlier trimming; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # Compute thresholds for valid groups
  thresholds <- do.call(rbind, lapply(seq_len(nrow(validGroups)), function(i) {
    row <- validGroups[i, ]
    mask <- personDomainCost$cohort_definition_id == row$cohort_definition_id &
      personDomainCost$cost_measure == row$cost_measure &
      personDomainCost$cost_domain_id == row$cost_domain_id
    subdata <- personDomainCost[mask, ]
    threshold_val <- quantile(subdata$total_cost, probs = outlierUpperQuantile, na.rm = TRUE, names = FALSE)
    data.frame(
      cohort_definition_id = row$cohort_definition_id,
      cost_measure = row$cost_measure,
      cost_domain_id = row$cost_domain_id,
      threshold = as.numeric(threshold_val),
      stringsAsFactors = FALSE
    )
  }))

  if (nrow(thresholds) == 0) {
    .ocm_skip("No domain strata with sufficient persons for outlier trimming; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # 3) Flag outlier subjects in R
  personWithThreshold <- merge(
    personDomainCost,
    thresholds,
    by = c("cohort_definition_id", "cost_measure", "cost_domain_id"),
    all.x = FALSE
  )

  personWithFlag <- personWithThreshold[personWithThreshold$total_cost > personWithThreshold$threshold, ]

  if (nrow(personWithFlag) == 0) {
    .ocm_skip("No outlier persons by domain detected at the chosen quantile; skipping.", indent = 2)
    return(invisible(NULL))
  }

  # 4) Upload the set of outlier subjects into a temp table
  outlierTableName <- paste0("#cbd_outliers_", as.integer(runif(1, 1, 1e6)))

  outlierUpload <- unique(personWithFlag[, c("cohort_definition_id", "subject_id", "cost_measure", "cost_domain_id", "threshold")])

  DatabaseConnector::insertTable(
    connection = connection,
    tableName = outlierTableName,
    data = outlierUpload,
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE
  )

  # 5) Apply trimming in SQL: DELETE or winsorize in @domain_cost
  if (!winsorizeInsteadOfDelete) {
    # DELETE all domain cost rows for outlier persons in the affected strata
    delSql <- SqlRender::render(
      "
      DELETE FROM @domain_cost
      WHERE EXISTS (
        SELECT 1
        FROM @outlier_table o
        WHERE o.cohort_definition_id = @domain_cost.cohort_definition_id
          AND o.subject_id = @domain_cost.subject_id
          AND o.cost_measure = @domain_cost.cost_measure
          AND o.cost_domain_id = @domain_cost.cost_domain_id
      );",
      domain_cost = domainCostTable,
      outlier_table = outlierTableName
    )
    delSql <- SqlRender::translate(
      delSql,
      targetDialect = attr(connection, "dbms"),
      tempEmulationSchema = tempEmulationSchema
    )
    DatabaseConnector::executeSql(connection, delSql)
  } else {
    # Winsorization: cap cost_value at threshold for outlier persons within domain
    updSql <- SqlRender::render(
      "
      UPDATE dc
      SET dc.cost_value = o.threshold
      FROM @domain_cost dc
      JOIN @outlier_table o
        ON dc.cohort_definition_id = o.cohort_definition_id
       AND dc.subject_id = o.subject_id
       AND dc.cost_measure = o.cost_measure
       AND dc.cost_domain_id = o.cost_domain_id
      WHERE dc.cost_value > o.threshold;",
      domain_cost = domainCostTable,
      outlier_table = outlierTableName
    )
    updSql <- SqlRender::translate(
      updSql,
      targetDialect = attr(connection, "dbms"),
      tempEmulationSchema = tempEmulationSchema
    )
    DatabaseConnector::executeSql(connection, updSql)
  }

  invisible(NULL)
}
