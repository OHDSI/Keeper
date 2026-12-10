# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of Keeper
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

hasStratificationInfo <- function(connection, 
                                  sensitiveCohortDatabaseSchema,
                                  sensitiveCohortTable, 
                                  tempEmulationSchema) {
  if (is.null(sensitiveCohortDatabaseSchema)) {
    cohortTable <- sensitiveCohortTable 
  } else {
    cohortTable <- paste(sensitiveCohortDatabaseSchema, sensitiveCohortTable, sep = ".")
  }
  sql <- "SELECT TOP 1 * FROM @cohort_table;"
  row <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = sql,
    cohort_table = cohortTable,
    tempEmulationSchema = tempEmulationSchema
  )
  return("doi_bin" %in% colnames(row))
}

#' Create the sensitive cohort table
#'
#' @template Connection
#'
#' @param sensitiveCohortDatabaseSchema The name of the database schema that is the location where the
#'                                      cohort will be stored.
#' @param sensitiveCohortTable          The table name where the cohort will be stored.
#' @param addStratificationInfo         Add columns to the cohort table that can be used for stratified sampling? 
#'                                      Generating the stratification information will take more time.
#'
#' @returns
#' Does not return anything. Is executed to create the table on the server.
#'
#' @export
createSensitiveCohortTable <- function(connectionDetails = NULL,
                                       connection = NULL,
                                       sensitiveCohortDatabaseSchema,
                                       sensitiveCohortTable,
                                       addStratificationInfo = TRUE) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(sensitiveCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(sensitiveCohortTable, len = 1, add = errorMessages)
  checkmate::assertLogical(addStratificationInfo, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  message("Creating cohort table")
  sql <- "
      DROP TABLE IF EXISTS @cohort_database_schema.@cohort_table;

      CREATE TABLE @cohort_database_schema.@cohort_table (
        cohort_definition_id BIGINT,
        subject_id BIGINT,
        cohort_start_date DATE,
        cohort_end_date DATE
      {@add_stratification_info} ? {
        ,doi_bin INT
        ,category_bin INT
      }
      );
    "
  DatabaseConnector::renderTranslateExecuteSql(
    connection = connection,
    sql = sql,
    cohort_database_schema = sensitiveCohortDatabaseSchema,
    cohort_table = sensitiveCohortTable,
    add_stratification_info = addStratificationInfo
  )
  invisible(NULL)
}

#' Create a highly-sensitive cohort for a phenotype
#'
#' @description
#' Creates a cohort that is highly sensitive. Nobody outside the cohort is expected to have the disease. As a
#' consequence, specificity inside the cohort is likely low.
#'
#' This cohort can be used to determine the sensitivity of a cohort definition.
#'
#' The cohort is constructed by combining two sets:
#'
#' 1. Anybody who has one of the condition concepts of the disease of interest, indexed on the first occurrence.
#' 
#' 2. Anybody who has 'highly specific concepts' from at least two Keeper categories (symptoms, drugs, etc.), indexed 
#' on the first occurrence.
#' 
#' Highly specific concepts are concepts where at least 10% of those who have that concept also have a condition concept 
#' for the disease of interest. 
#' 
#' Throws an error of class `NoPersonsWithDoiError` when there are no persons having the disease of interest in the data.
#'
#' @template Connection
#'
#' @template CdmDatabaseSchema
#'
#' @template TempEmulationSchema
#'
#' @param sensitiveCohortDatabaseSchema The name of the database schema that is the location where the
#'                                      cohort will be stored.
#' @param sensitiveCohortTable          The table name where the cohort will be stored.
#' @param createCohortTable             Create the cohort table. If `TRUE` and the table already exists it will first be
#'                                      deleted.
#' @param sensitiveCohortDefinitionId   The cohort definition ID that will be used for the cohort.
#' @param keeperConceptSets             A data frame with Keeper concept sets as generated by
#'                                      [generateKeeperConceptSets()].
#' @param minDoiPersons                 Minimum number of persons with DoI concepts. If the count is lower and the 
#'                                      `keeperConceptSets` has a 'hypernym' category that is used instead. Else, an 
#'                                      error is thrown.
#' @param addStratificationInfo         Add columns to the cohort table that can be used for stratified sampling? 
#'                                      Generating the stratification information will take more time.
#'
#' @returns
#' This function is primarily executed for instantiating the cohort in the cohort table. It does return a data frame
#' listing the concepts that were used to create the cohort.
#'
#' @export
createSensitiveCohort <- function(connectionDetails = NULL,
                                  connection = NULL,
                                  cdmDatabaseSchema,
                                  tempEmulationSchema = getOption("sqlRenderTempEmulationSchema"),
                                  sensitiveCohortDatabaseSchema,
                                  sensitiveCohortTable,
                                  createCohortTable = FALSE,
                                  sensitiveCohortDefinitionId,
                                  keeperConceptSets,
                                  minDoiPersons = 100,
                                  addStratificationInfo = TRUE) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(cdmDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(tempEmulationSchema, len = 1, null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(sensitiveCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(sensitiveCohortTable, len = 1, add = errorMessages)
  checkmate::assertLogical(createCohortTable, len = 1, add = errorMessages)
  checkmate::assertIntegerish(sensitiveCohortDefinitionId, len = 1, add = errorMessages)
  checkmate::assertDataFrame(keeperConceptSets, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(keeperConceptSets), must.include = c(
    "conceptId",
    "conceptName",
    "vocabularyId",
    "conceptSetName",
    "target"
  ), add = errorMessages)
  checkmate::assertInt(minDoiPersons, lower = 0, add = errorMessages)
  checkmate::assertLogical(addStratificationInfo, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  
  startTime <- Sys.time()
  
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  DatabaseConnector::assertTempEmulationSchemaSet(
    dbms = DatabaseConnector::dbms(connection),
    tempEmulationSchema = tempEmulationSchema
  )
  
  if (createCohortTable) {
    createSensitiveCohortTable(
      connection = connection,
      sensitiveCohortDatabaseSchema = sensitiveCohortDatabaseSchema,
      sensitiveCohortTable = sensitiveCohortTable,
      addStratificationInfo = addStratificationInfo
    )
  } else if (addStratificationInfo && !hasStratificationInfo(connection = connection, 
                                                             sensitiveCohortDatabaseSchema = sensitiveCohortDatabaseSchema, 
                                                             sensitiveCohortTable = sensitiveCohortTable, 
                                                             tempEmulationSchema = tempEmulationSchema)) {
    stop("User specified `addStratificationInfo = TRUE` but the existing table does not contain the additonal columns.")
  }
  
  message("Uploading concept sets")
  conceptSets <- keeperConceptSets |>
    filter(.data$target == "Disease of interest")
  DatabaseConnector::insertTable(
    connection = connection,
    tableName = "#concept_sets",
    data = conceptSets,
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE,
    camelCaseToSnakeCase = TRUE,
    tempEmulationSchema = tempEmulationSchema
  )
  # Count number of people with DoI concepts:
  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename = "CountDoiPersons.sql",
    packageName = "Keeper",
    dbms = DatabaseConnector::dbms(connection),
    cdm_database_schema = cdmDatabaseSchema,
    tempEmulationSchema = tempEmulationSchema
  )
  count <- DatabaseConnector::querySql(
    connection = connection,
    sql = sql,
    snakeCaseToCamelCase = TRUE
  )
  doiPersonCount <- count |>
    filter(.data$conceptSetName == "doi") |>
    pull(.data$personCount) |>
    first(default = 0)
  hypernymPersonCount <- count |>
    filter(.data$conceptSetName == "hypernym") |>
    pull(.data$personCount) |>
    first(default = 0)   
  doiSet <- "doi"
  if (doiPersonCount < minDoiPersons) {
    if (hypernymPersonCount < minDoiPersons) {
      error <- errorCondition(
        message = "Found too few people with the disease of interest or hypernym. Cannot construct sensitive cohort",
        class = "NoPersonsWithDoiError"
      )
      stop(error)
    } else {
      warning(sprintf("Found %d persons with the disease of interest concept(s) (<%s). Using hypernym concept(s) instead.",
                      doiPersonCount,
                      minDoiPersons))
      doiSet <- "hypernym"
    }
  }
  
  message("Computing concept positive predictive values")
  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename = "CreateSensCohortRatios.sql",
    packageName = "Keeper",
    dbms = DatabaseConnector::dbms(connection),
    cdm_database_schema = cdmDatabaseSchema,
    doi_set = doiSet,
    tempEmulationSchema = tempEmulationSchema
  )
  DatabaseConnector::executeSql(connection = connection, sql = sql)
  
  conceptRatios <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = "SELECT * FROM #concept_ratios",
    snakeCaseToCamelCase = TRUE,
    tempEmulationSchema = tempEmulationSchema
  )
  conceptRatios <- conceptRatios |>
    filter(.data$ppv > 0.1) |>
    select("conceptId", "conceptName", "conceptSetName")
  
  message("Constructing sensitive cohort")
  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename = "CreateSensitiveCohort.sql",
    packageName = "Keeper",
    dbms = DatabaseConnector::dbms(connection),
    cdm_database_schema = cdmDatabaseSchema,
    cohort_database_schema = sensitiveCohortDatabaseSchema,
    cohort_table = sensitiveCohortTable,
    cohort_definition_id = sensitiveCohortDefinitionId,
    doi_set = doiSet,
    add_stratification_info = addStratificationInfo,
    tempEmulationSchema = tempEmulationSchema
  )
  DatabaseConnector::executeSql(connection = connection, sql = sql)
  
  sql <- "SELECT COUNT(*) FROM @cohort_database_schema.@cohort_table WHERE cohort_definition_id = @cohort_definition_id;"
  count <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = sql,
    cohort_database_schema = sensitiveCohortDatabaseSchema,
    cohort_table = sensitiveCohortTable,
    cohort_definition_id = sensitiveCohortDefinitionId
  )
  sql <- "SELECT COUNT(*) FROM #doi_cohort;"
  countDoi <- DatabaseConnector::renderTranslateQuerySql(connection = connection, 
                                                         sql = sql,
                                                         tempEmulationSchema = tempEmulationSchema)
  sql <- "SELECT COUNT(*) FROM #combi_cohort;"
  countCombi <- DatabaseConnector::renderTranslateQuerySql(connection = connection,
                                                           sql = sql,
                                                           tempEmulationSchema = tempEmulationSchema)
  
  message("Removing temp tables")
  toDelete <- c("#concept_sets", "#doi_cohort", "#combi_cohort")
  sql <- paste(sprintf("DROP TABLE %s;", toDelete), collapse = "\n")
  DatabaseConnector::renderTranslateExecuteSql(
    connection = connection,
    sql = sql,
    tempEmulationSchema = tempEmulationSchema
  )
  
  delta <- Sys.time() - startTime
  message(paste0(
    "Generating sensitive cohort took ",
    round(delta, 1),
    " ",
    attr(delta, "units"),
    ". Cohort size is ",
    format(count[1, 1], scientific = FALSE, big.mark = ","),
    " persons, ",
    format(countDoi[1, 1], scientific = FALSE, big.mark = ","),
    " with the diagnosis, and ",
    format(countCombi[1, 1], scientific = FALSE, big.mark = ","),
    " with a combination of other markers."
  ))
  attr(conceptRatios, "count") <- count[1, 1]
  attr(conceptRatios, "countDoi") <- countDoi[1, 1]
  attr(conceptRatios, "countCombi") <- countCombi[1, 1]
  invisible(conceptRatios)
}

#' Create reference cohort table names
#' 
#' @description
#' Derives a metadata table and sensitive cohort table (for when using stratified sampling) name from the reference 
#' cohort table name in a systematic way.
#'
#' @param referenceCohortTable The name of the cohort table itself. The metadata table name will be derived from this
#'                             by appending '_metadata'.
#'
#' @returns
#' A list with `referenceCohortTable`, `referenceCohortMetadataTable`, and `referenceSensitiveCohortTable`
#'
#' @export
createReferenceCohortTableNames <- function(referenceCohortTable) {
  tableNames <- list(
    referenceCohortTable = referenceCohortTable,
    referenceCohortMetadataTable = paste0(referenceCohortTable, "_metadata"),
    referenceSensitiveCohortTable = paste0(referenceCohortTable, "_sensitive")
  )
  return(tableNames)
}

#' Create the reference cohort tables
#'
#' @template Connection
#'
#' @param referenceCohortDatabaseSchema  The name of the database schema where the reference
#'                                       cohort will be stored.
#' @param referenceCohortTableNames      The table names where the reference cohort and metadata will be stored. Should
#'                                       be created using [createReferenceCohortTableNames()].
#'
#' @returns
#' This function does not return a value. It is called for the side effect of creating the reference cohort tables on
#' the server
#'
#' @export
createReferenceCohortTables <- function(connectionDetails = NULL,
                                        connection = NULL,
                                        referenceCohortDatabaseSchema,
                                        referenceCohortTableNames) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(referenceCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertList(referenceCohortTableNames, len = 3, add = errorMessages)
  checkmate::assertNames(names(referenceCohortTableNames), must.include = c(
    "referenceCohortTable",
    "referenceCohortMetadataTable",
    "referenceSensitiveCohortTable"
  ), add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  message("Creating reference cohort tables")
  sql <- "
      DROP TABLE IF EXISTS @reference_cohort_database_schema.@reference_cohort_table;
      DROP TABLE IF EXISTS @reference_cohort_database_schema.@reference_cohort_metadata_table;
      DROP TABLE IF EXISTS @reference_cohort_database_schema.@reference_sensitive_cohort_table;

      CREATE TABLE @reference_cohort_database_schema.@reference_cohort_table (
        cohort_definition_id INT,
        subject_id BIGINT,
        cohort_start_date DATE,
        is_case INT,
        certainty VARCHAR(4),
        justification VARCHAR,
        observation_period_start_date DATE,
        observation_period_end_date DATE
      );

      CREATE TABLE @reference_cohort_database_schema.@reference_cohort_metadata_table (
        cohort_definition_id INT,
        phenotype VARCHAR,
        cohort_prevalence FLOAT,
        model VARCHAR,
        keeperVersion VARCHAR
      );
      
      CREATE TABLE @reference_cohort_database_schema.@reference_sensitive_cohort_table (
        cohort_definition_id INT,
        subject_id BIGINT,
        cohort_start_date DATE,
        stratum_id INT
      );
    "
  DatabaseConnector::renderTranslateExecuteSql(
    connection = connection,
    sql = sql,
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_table = referenceCohortTableNames$referenceCohortTable,
    reference_cohort_metadata_table = referenceCohortTableNames$referenceCohortMetadataTable,
    reference_sensitive_cohort_table = referenceCohortTableNames$referenceSensitiveCohortTable
  )
}

#' Upload a reference cohort
#'
#' @description
#' A reference cohort is typically a large sample (e.g. 10,000 persons) of a highly-sensitive cohort (as created using 
#' [createSensitiveCohort()]), reviewed by an LLM (using [reviewCases()]).
#' 
#' The reference cohort can be used to compute operating characteristics of a cohort definition for the same phenotype
#' using [computeCohortOperatingCharacteristics()].
#'
#' @template Connection
#'
#' @template TempEmulationSchema
#'
#' @param referenceCohortDatabaseSchema  The name of the database schema where the reference
#'                                       cohort will be stored.
#' @param referenceCohortTableNames      The table names where the reference cohort and metadata will be stored. Should
#'                                       be created using [createReferenceCohortTableNames()].
#' @param referenceCohortDefinitionId    The cohort definition ID that will be used for the
#'                                       reference cohort.
#' @param createReferenceCohortTables    Create the reference cohort and metadata tables? If `TRUE` and the tables
#'                                       already exists they will first be deleted.
#' @param reviews                        A data frame containing reviews as generated by [reviewCases()].
#'
#' @returns
#' This function does not return a value. It is called for the side effect of uploading
#' the reference cohort to the database.
#'
#' @export
uploadReferenceCohort <- function(connectionDetails = NULL,
                                  connection = NULL,
                                  tempEmulationSchema = getOption("sqlRenderTempEmulationSchema"),
                                  referenceCohortDatabaseSchema,
                                  referenceCohortTableNames,
                                  referenceCohortDefinitionId,
                                  createReferenceCohortTables = FALSE,
                                  reviews) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(referenceCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertList(referenceCohortTableNames, len = 3, add = errorMessages)
  checkmate::assertNames(names(referenceCohortTableNames), must.include = c(
    "referenceCohortTable",
    "referenceCohortMetadataTable",
    "referenceSensitiveCohortTable"
  ), add = errorMessages)
  checkmate::assertIntegerish(referenceCohortDefinitionId, len = 1, add = errorMessages)
  checkmate::assertLogical(createReferenceCohortTables, len = 1, add = errorMessages)
  checkmate::assertDataFrame(reviews, min.rows = 1, add = errorMessages)
  checkmate::assertNames(colnames(reviews), must.include = c(
    "generatedId",
    "phenotype",
    "isCase",
    "indexDay",
    "certainty",
    "justification",
    "personId",
    "cohortStartDate",
    "cohortPrevalence",
    "model",
    "keeperVersion"
  ), add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  metadata <- reviews |>
    distinct(.data$phenotype, .data$cohortPrevalence, .data$model, .data$keeperVersion)
  if (nrow(metadata) > 1) {
    stop("Non-unique metadata found. Please upload one cohort at a time")
  }
  
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  DatabaseConnector::assertTempEmulationSchemaSet(
    dbms = DatabaseConnector::dbms(connection),
    tempEmulationSchema = tempEmulationSchema
  )
  
  if (createReferenceCohortTables) {
    createReferenceCohortTables(
      connection = connection,
      referenceCohortDatabaseSchema = referenceCohortDatabaseSchema,
      referenceCohortTableNames = referenceCohortTableNames
    )
  }
  
  message("Uploading reference cohort")
  table <- reviews |>
    select(
      "personId",
      startDate = "cohortStartDate",
      "indexDay",
      "isCase",
      "certainty",
      "justification",
      "observationPeriodStartDay",
      "observationPeriodEndDay"
    ) |>
    mutate(
      isCase = if_else(.data$isCase == "yes", 1, 0),
      indexDay = if_else(is.na(.data$indexDay), 0, .data$indexDay),
      justification = gsub("'", "", gsub("[^\x01-\x7F]", "", .data$justification))
    )
  
  DatabaseConnector::insertTable(
    connection = connection,
    data = table,
    tableName = "#cohort_stage",
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE,
    tempEmulationSchema = tempEmulationSchema,
    progressBar = TRUE,
    camelCaseToSnakeCase = TRUE
  )
  DatabaseConnector::insertTable(
    connection = connection,
    data = metadata,
    tableName = "#metadata_stage",
    dropTableIfExists = TRUE,
    createTable = TRUE,
    tempTable = TRUE,
    tempEmulationSchema = tempEmulationSchema,
    progressBar = FALSE,
    camelCaseToSnakeCase = TRUE
  )
  sql <- "
    DELETE FROM @reference_cohort_database_schema.@reference_cohort_table
    WHERE cohort_definition_id = @reference_cohort_definition_id;

    DELETE FROM @reference_cohort_database_schema.@reference_cohort_metadata_table
    WHERE cohort_definition_id = @reference_cohort_definition_id;

    INSERT INTO @reference_cohort_database_schema.@reference_cohort_table (
      cohort_definition_id,
      subject_id,
      cohort_start_date,
      is_case,
      certainty,
      justification,
      observation_period_start_date,
      observation_period_end_date
    )
    SELECT
      CAST(@reference_cohort_definition_id AS INT) AS cohort_definition_id,
      CAST(person_id AS BIGINT) AS subject_id,
      CASE WHEN index_day = -9999 THEN NULL ELSE DATEADD(DAY, index_day, start_date) END AS cohort_start_date,
      is_case,
      certainty,
      justification,
      DATEADD(DAY, observation_period_start_day, start_date) AS observation_period_start_date,
      DATEADD(DAY, observation_period_end_day, start_date) AS observation_period_end_date
    FROM #cohort_stage;

    INSERT INTO @reference_cohort_database_schema.@reference_cohort_metadata_table (
      cohort_definition_id,
      phenotype,
      cohort_prevalence,
      model,
      keeperVersion
    )
    SELECT
      CAST(@reference_cohort_definition_id AS INT) AS cohort_definition_id,
      phenotype,
      cohort_prevalence,
      model,
      keeper_version
    FROM #metadata_stage;

    TRUNCATE TABLE #cohort_stage;
    DROP TABLE #cohort_stage;
    TRUNCATE TABLE #metadata_stage;
    DROP TABLE #metadata_stage;
  "
  DatabaseConnector::renderTranslateExecuteSql(
    connection = connection,
    sql = sql,
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_table = referenceCohortTableNames$referenceCohortTable,
    reference_cohort_metadata_table = referenceCohortTableNames$referenceCohortMetadataTable,
    reference_cohort_definition_id = referenceCohortDefinitionId,
    tempEmulationSchema = tempEmulationSchema,
    reportOverallTime = FALSE,
    progressBar = FALSE
  )
  invisible(NULL)
}

#' Compute cohort operating characteristics based on a Reference Cohort
#'
#' @description
#' This function is DEPRECATED. It only produces correct statistics when applied to a non-stratified reference cohort.
#' Use the `evaluateCohortUsingReferenceCohort()` function instead.
#'
#' @template Connection
#'
#' @param cohortDatabaseSchema           The name of the database schema containing the cohort
#'                                       to evaluate.
#' @param cohortTable                    The table name containing the cohort to evaluate.
#' @param cohortDefinitionId             The cohort definition ID of the cohort to evaluate.
#' @param referenceCohortDatabaseSchema  The name of the database schema containing the reference
#'                                       cohort (as uploaded by [uploadReferenceCohort()]).
#' @param referenceCohortTableNames      The table names where the reference cohort and metadata are stored. Should
#'                                       be created using [createReferenceCohortTableNames())].
#' @param referenceCohortDefinitionId    The cohort definition ID of the reference cohort.
#' @param type                           If `type = "incident"`, phenotypes are evaluated to also get the right cohort
#'                                       start date. If `type = "prevalent"`, the evaluation only asks whether the 
#'                                       phenotype correctly classified a person as case or non-case.
#' @param washoutPeriod                  The minimum required continuous observation time prior to index date for a 
#'                                       person to be included in the cohort. People with a cohort start date within
#'                                       the washout period will be removed before computing performance metrics.
#' @param stratifyByCertainty            Stratify the output by LLM certainty level? 
#'
#' @returns
#' A tibble with one row per certainty level (`"high"`, `"low"`, `"all"`) and columns for
#' true positives, false positives, true negatives, false negatives, sensitivity, specificity,
#' PPV, NPV (each with lower and upper confidence bounds), AUC, kappa, disease prevalence and certainty.
#' 
#' Specificity, NPV, and prevalence are computed both within the reference cohort, and, based on the prevalence of the highly-
#' sensitive cohort, also in the overall population.
#'
#' @export
computeCohortOperatingCharacteristics <- function(
    connectionDetails = NULL,
    connection = NULL,
    cohortDatabaseSchema,
    cohortTable,
    cohortDefinitionId,
    referenceCohortDatabaseSchema,
    referenceCohortTableNames,
    referenceCohortDefinitionId,
    type = "incident",
    washoutPeriod = 0,
    stratifyByCertainty = FALSE
) {
  .Deprecated("evaluateCohortUsingReferenceCohort")
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(cohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(cohortTable, len = 1, add = errorMessages)
  checkmate::assertIntegerish(cohortDefinitionId, len = 1, add = errorMessages)
  checkmate::assertCharacter(referenceCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertList(referenceCohortTableNames, len = 3, add = errorMessages)
  checkmate::assertNames(names(referenceCohortTableNames), must.include = c(
    "referenceCohortTable",
    "referenceCohortMetadataTable",
    "referenceSensitiveCohortTable"
  ), add = errorMessages)
  checkmate::assertIntegerish(referenceCohortDefinitionId, len = 1, add = errorMessages)
  checkmate::assertCharacter(type, len = 1, add = errorMessages)
  checkmate::assertChoice(type, choices = c("incident", "prevalent"), add = errorMessages)
  checkmate::assertIntegerish(washoutPeriod, len = 1, add = errorMessages)
  checkmate::assertLogical(stratifyByCertainty, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  metrics <- evaluateCohortUsingNonStratifiedSample(
    connection = connection,
    cohortDatabaseSchema = cohortDatabaseSchema,
    cohortTable = cohortTable,
    cohortDefinitionId = cohortDefinitionId,
    referenceCohortDatabaseSchema = referenceCohortDatabaseSchema,
    referenceCohortTableNames = referenceCohortTableNames,
    referenceCohortDefinitionId = referenceCohortDefinitionId,
    type = type,
    washoutPeriod = washoutPeriod,
    stratifyByCertainty = stratifyByCertainty
  ) 
  return(metrics)
}

evaluateCohortUsingNonStratifiedSample <- function(
    connection,
    cohortDatabaseSchema,
    cohortTable,
    cohortDefinitionId,
    referenceCohortDatabaseSchema,
    referenceCohortTableNames,
    referenceCohortDefinitionId,
    type,
    washoutPeriod,
    stratifyByCertainty
) {
  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename = "ComputeCohortConfusion.sql",
    packageName = "Keeper",
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_table = referenceCohortTableNames$referenceCohortTable,
    reference_cohort_definition_id = referenceCohortDefinitionId,
    cohort_database_schema = cohortDatabaseSchema,
    cohort_table = cohortTable,
    cohort_definition_id = cohortDefinitionId,
    type = type,
    washout_period = washoutPeriod
  )
  confusionCounts <- DatabaseConnector::querySql(
    connection = connection,
    sql = sql,
    snakeCaseToCamelCase = TRUE
  )
  sql <- "
    SELECT certainty,
      SUM(is_case) AS cases,
      COUNT(*) - SUM(is_case) AS non_cases
    FROM @reference_cohort_database_schema.@reference_cohort_table
    WHERE cohort_definition_id = @reference_cohort_definition_id
    GROUP BY certainty;
  "
  caseCounts <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = sql,
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_table = referenceCohortTableNames$referenceCohortTable,
    reference_cohort_definition_id = referenceCohortDefinitionId,
    snakeCaseToCamelCase = TRUE
  )  
  counts <- confusionCounts |>
    inner_join(caseCounts, by = join_by("certainty"))
  sql <- "
    SELECT *
    FROM @reference_cohort_database_schema.@reference_cohort_metadata_table
    WHERE cohort_definition_id = @reference_cohort_definition_id;
  "
  metadata <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = sql,
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_metadata_table = referenceCohortTableNames$referenceCohortMetadataTable,
    reference_cohort_definition_id = referenceCohortDefinitionId,
    snakeCaseToCamelCase = TRUE
  )
  metrics <- tibble()
  if (stratifyByCertainty) {
    certaintyLevels <- c(counts$certainty, "all")
  } else {
    certaintyLevels <- "all"
  }
  for (certainty in certaintyLevels) {
    if (certainty == "all") {
      subset <- counts |>
        summarise(
          truePositives = sum(.data$truePositives),
          trueNegatives = sum(.data$trueNegatives),
          falsePositives = sum(.data$falsePositives),
          falseNegatives = sum(.data$falseNegatives),
          cases = sum(.data$cases),
          nonCases = sum(.data$nonCases)
        )
    } else {
      subset <- counts |>
        filter(.data$certainty == !!certainty)
    }
    subsetMetrics <- computePerformanceMetrics(
      tp = subset$truePositives,
      tn = subset$trueNegatives,
      fp = subset$falsePositives,
      fn = subset$falseNegatives,
      cases = subset$cases,
      nonCases = subset$nonCases,
      cohortPrevalence = metadata$cohortPrevalence
    ) |>
      mutate(certainty = !!certainty) |>
      relocate("certainty")
    metrics <- bind_rows(metrics, subsetMetrics)
  }
  return(metrics)
}

computePerformanceMetrics <- function(tp, tn, fp, fn, cases, nonCases, cohortPrevalence) {
  safeBinomTest <- function(successes, trials) {
    if (trials == 0) {
      return(list(estimate = NA_real_, conf.int = c(NA_real_, NA_real_)))
    }
    binom.test(successes, trials)
  }
  
  safeDivide <- function(numerator, denominator) {
    if (denominator == 0) {
      return(NA_real_)
    }
    numerator / denominator
  }
  
  tnOverall <- round(tn / cohortPrevalence)
  sens <- safeBinomTest(tp, tp + fn)
  spec <- safeBinomTest(tn, tn + fp)
  specOverall <- safeBinomTest(tnOverall, tnOverall + fp)
  pospv <- safeBinomTest(tp, tp + fp)
  negpv <- safeBinomTest(tn, tn + fn)
  negpvOverall <- safeBinomTest(tnOverall, tnOverall + fn)
  n <- tp + tn + fp + fn
  prev <- as.numeric(cases) / (cases + nonCases)
  prevOverall <- as.numeric(cases) / ((cases + nonCases) / cohortPrevalence)
  observedAgreement <- safeDivide(tp + tn, n)
  
  pPosRater1 <- safeDivide(tp + fn, n)
  pNegRater1 <- safeDivide(tn + fp, n)
  pPosRater2 <- safeDivide(tp + fp, n)
  pNegRater2 <- safeDivide(tn + fn, n)
  expectedAgreement <- (pPosRater1 * pPosRater2) + (pNegRater1 * pNegRater2)
  
  kappa <- safeDivide(observedAgreement - expectedAgreement, 1 - expectedAgreement)
  
  metrics <- tibble(
    tp = tp,
    fp = fp,
    tn = tn,
    fn = fn,
    sensitivity = sens$estimate,
    sensitivityLb = sens$conf.int[1],
    sensitivityUb = sens$conf.int[2],
    specificity = spec$estimate,
    specificityLb = spec$conf.int[1],
    specificityUb = spec$conf.int[2],
    specificityOverall = specOverall$estimate,
    specificityOverallLb = specOverall$conf.int[1],
    specificityOverallUb = specOverall$conf.int[2],
    ppv = pospv$estimate,
    ppvLb = pospv$conf.int[1],
    ppvUb = pospv$conf.int[2],
    npv = negpv$estimate,
    npvLb = negpv$conf.int[1],
    npvUb = negpv$conf.int[2],
    npvOverall = negpvOverall$estimate,
    npvOverallLb = negpvOverall$conf.int[1],
    npvOverallUb = negpvOverall$conf.int[2],
    auc = (sens$estimate + spec$estimate) / 2,
    kappa = kappa,
    prevalence = prev,
    prevalenceOverall = prevOverall
  )
  return(metrics)
}

#' List the reference cohorts in the database
#'
#' @template Connection
#' @param referenceCohortDatabaseSchema  The name of the database schema where the reference cohorts are stored.
#' @param referenceCohortMetadataTable   The name of the reference cohort metadata table, as created using 
#'                                       [createReferenceCohortTableNames()].
#' @returns
#' A tibble with one row per reference cohort.
#' 
#' @export
listReferenceCohorts <- function(connectionDetails = NULL,
                                 connection = NULL,
                                 referenceCohortDatabaseSchema,
                                 referenceCohortMetadataTable) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(referenceCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(referenceCohortMetadataTable, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  sql <- "
    SELECT *
    FROM @reference_cohort_database_schema.@reference_cohort_metadata_table;
  "
  cohorts <- DatabaseConnector::renderTranslateQuerySql(
    connection = connection,
    sql = sql,
    reference_cohort_database_schema = referenceCohortDatabaseSchema,
    reference_cohort_metadata_table = referenceCohortMetadataTable,
    snakeCaseToCamelCase = TRUE
  )
  return(cohorts)
}

#' Evaluate a cohort when using stratified sampling
#'
#' @description
#' Computes operating characteristics (sensitivity, specificity, positive predictive value, and negative predictive
#' value) of a cohort definition by comparing it against a reference cohort created from LLM review of KEEPER profiles.
#' It assumes that stratified sampling was used. Specificity and negative predictive value are computed both within the
#' highly sensitive reference cohort population and, in the `*Overall` columns, extrapolated to the entire population
#' using the prevalence of the highly sensitive cohort. Confidence intervals are estimated using a parametric bootstrap.
#' 
#' This function automatically detects when a reference cohort was created using stratified sampling, and applies the
#' appropriate statistics.
#'
#' @template Connection
#'
#' @param cohortDatabaseSchema The name of the database schema containing the cohort to evaluate.
#' @param cohortTable The table name containing the cohort to evaluate.
#' @param cohortDefinitionId The cohort definition ID of the cohort to evaluate.
#' @param referenceCohortDatabaseSchema The name of the database schema containing the reference cohort and associated
#'                                      tables, as uploaded either by [uploadReferenceCohort()] or 
#'                                      [uploadReferenceCohortUsingStratifiedSample()].
#' @param referenceCohortTableNames A list of table names created using [createReferenceCohortTableNames()].
#' @param referenceCohortDefinitionId The cohort definition ID of the reference cohort.
#'
#' @returns
#' A one-row tibble with the estimated `ppv`, `sensitivity`, `specificity`, `specificityOverall`, `npv`, and
#' `npvOverall` values; lower and upper bootstrap interval columns are provided for each metric using the `Lb` and
#' `Ub` suffixes. The tibble also includes the aggregated `tp`, `tn`, `fp`, and `fn` review counts.
#'
#' @export
evaluateCohortUsingReferenceCohort <- function(
    connectionDetails = NULL,
    connection = NULL,
    cohortDatabaseSchema,
    cohortTable,
    cohortDefinitionId,
    referenceCohortDatabaseSchema,
    referenceCohortTableNames,
    referenceCohortDefinitionId
) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertClass(connectionDetails, "ConnectionDetails", null.ok = TRUE, add = errorMessages)
  checkmate::assertClass(connection, "DatabaseConnectorConnection", null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(cohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertCharacter(cohortTable, len = 1, add = errorMessages)
  checkmate::assertIntegerish(cohortDefinitionId, len = 1, add = errorMessages)
  checkmate::assertCharacter(referenceCohortDatabaseSchema, len = 1, add = errorMessages)
  checkmate::assertList(referenceCohortTableNames, len = 3, add = errorMessages)
  checkmate::assertNames(names(referenceCohortTableNames), must.include = c(
    "referenceCohortTable",
    "referenceSensitiveCohortTable",
    "referenceCohortMetadataTable"
  ), add = errorMessages)
  checkmate::assertIntegerish(referenceCohortDefinitionId, len = 1, add = errorMessages)
  checkmate::reportAssertions(errorMessages)
  if (is.null(connectionDetails) && is.null(connection)) {
    stop("Must provide either connectionDetails or a connection.")
  }
  if (is.null(connection)) {
    connection <- DatabaseConnector::connect(connectionDetails)
    on.exit(DatabaseConnector::disconnect(connection))
  }
  stratified <- usesStratifiedSampling(referenceCohortDefinitionId = referenceCohortDefinitionId, 
                                       connection = connection, 
                                       referenceCohortDatabaseSchema = referenceCohortDatabaseSchema,
                                       referenceCohortTableNames = referenceCohortTableNames)
  if (stratified) {
    message("Detected stratified sample")
    metrics <- evaluateCohortUsingStratifiedSample(
      connection = connection,
      cohortDatabaseSchema = cohortDatabaseSchema,
      cohortTable = cohortTable,
      cohortDefinitionId = cohortDefinitionId,
      referenceCohortDatabaseSchema = referenceCohortDatabaseSchema,
      referenceCohortTableNames = referenceCohortTableNames,
      referenceCohortDefinitionId = referenceCohortDefinitionId
    )
  } else {
    message("Detected non-stratified sample")
    metrics <- evaluateCohortUsingNonStratifiedSample (
      connection = connection,
      cohortDatabaseSchema = cohortDatabaseSchema,
      cohortTable = cohortTable,
      cohortDefinitionId = cohortDefinitionId,
      referenceCohortDatabaseSchema = referenceCohortDatabaseSchema,
      referenceCohortTableNames = referenceCohortTableNames,
      referenceCohortDefinitionId = referenceCohortDefinitionId,
      type = "incident",
      washoutPeriod = 0,
      stratifyByCertainty = FALSE
    )
  }
  return(metrics)
}

usesStratifiedSampling <- function(referenceCohortDefinitionId, 
                                   connection, 
                                   referenceCohortDatabaseSchema,
                                   referenceCohortTableNames) {
  table <- referenceCohortTableNames$referenceSensitiveCohortTable
  if (!DatabaseConnector::existsTable(connection = connection,
                                      databaseSchema = referenceCohortDatabaseSchema,
                                      tableName = table)) {
    return(FALSE)
  } else {
    sql <- "
      SELECT COUNT(*)
      FROM @database_schema.@table
      WHERE cohort_definition_id = @cohort_id;
    "
    sensitiveCohortCount <- DatabaseConnector::renderTranslateQuerySql(
      connection = connection,
      sql = sql,
      database_schema = referenceCohortDatabaseSchema,
      table = table,
      cohort_id = referenceCohortDefinitionId,
      snakeCaseToCamelCase = TRUE
    )[1, 1]
    return(sensitiveCohortCount > 0)
  }
}  
