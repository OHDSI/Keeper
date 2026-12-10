if (.Platform$OS.type != "windows" || Sys.getenv("CDM5_POSTGRESQL_SERVER") == "") {
  # Only run database tests on one OS to reduce load on test servers:
  testServers <- list()
} else {
  
  library(DatabaseConnector)

  # Download the JDBC drivers used in the tests ----------------------------------
  if (Sys.getenv("DONT_DOWNLOAD_JDBC_DRIVERS", "") != "TRUE") {
    oldJarFolder <- Sys.getenv("DATABASECONNECTOR_JAR_FOLDER")
    Sys.setenv("DATABASECONNECTOR_JAR_FOLDER" = tempfile("jdbcDrivers"))
    dir.create(Sys.getenv("DATABASECONNECTOR_JAR_FOLDER"))
    downloadJdbcDrivers("postgresql")
    downloadJdbcDrivers("sql server")
    downloadJdbcDrivers("oracle")
    downloadJdbcDrivers("redshift")
    downloadJdbcDrivers("spark")
    downloadJdbcDrivers("snowflake")
    downloadJdbcDrivers("bigquery")
    downloadJdbcDrivers("iris")
    
    if (testthat::is_testing()) {
      withr::defer({
        unlink(Sys.getenv("DATABASECONNECTOR_JAR_FOLDER"), recursive = TRUE, force = TRUE)
        Sys.setenv("DATABASECONNECTOR_JAR_FOLDER" = oldJarFolder)
      },
      testthat::teardown_env()
      )
    }
  }
  
  # Helper functions -------------------------------------------------------------
  addDbmsToLabel <- function(label, testServer) {
    # Test sections are not shown in R check, so also printing them here:
    writeLines(sprintf("Test: %s (%s)", label, testServer$connectionDetails$dbms))
    return(sprintf("%s (%s)", label, testServer$connectionDetails$dbms))
  }
  
  # Create a list with testing server details ------------------------------
  testServers <- list()
  
  # Postgres-----------------------------------------------------------------
  if (Sys.getenv("CDM5_POSTGRESQL_SERVER") != "") {
    parts <- unlist(strsplit(Sys.getenv("CDM5_POSTGRESQL_SERVER"), "/"))
    host <- parts[1]
    database <- parts[2]
    port <- "5432"
    connectionString <- paste0("jdbc:postgresql://", host, ":", port, "/", database)
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = createConnectionDetails(
        dbms = "postgresql",
        user = Sys.getenv("CDM5_POSTGRESQL_USER"),
        password = URLdecode(Sys.getenv("CDM5_POSTGRESQL_PASSWORD")),
        server = Sys.getenv("CDM5_POSTGRESQL_SERVER")
      ),
      connectionDetails2 = details <- createConnectionDetails(
        dbms = "postgresql",
        connectionString = !!connectionString,
        user = Sys.getenv("CDM5_POSTGRESQL_USER"),
        password = URLdecode(Sys.getenv("CDM5_POSTGRESQL_PASSWORD"))
      ),
      cdmDatabaseSchema = Sys.getenv("CDM5_POSTGRESQL_CDM54_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM5_POSTGRESQL_OHDSI_SCHEMA")
    )
  }
  
  # SQL Server ------------------------------------------------------------
  if (Sys.getenv("CDM5_SQL_SERVER_SERVER") != "") {
    connectionString <- paste0("jdbc:sqlserver://", Sys.getenv("CDM5_SQL_SERVER_SERVER"))
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = details <- createConnectionDetails(
        dbms = "sql server",
        user = Sys.getenv("CDM5_SQL_SERVER_USER"),
        password = URLdecode(Sys.getenv("CDM5_SQL_SERVER_PASSWORD")),
        server = Sys.getenv("CDM5_SQL_SERVER_SERVER")
      ),
      connectionDetails2 = details <- createConnectionDetails(
        dbms = "sql server",
        connectionString = !!connectionString,
        user = Sys.getenv("CDM5_SQL_SERVER_USER"),
        password = URLdecode(Sys.getenv("CDM5_SQL_SERVER_PASSWORD"))
      ),
      cdmDatabaseSchema = Sys.getenv("CDM5_SQL_SERVER_CDM54_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM5_SQL_SERVER_OHDSI_SCHEMA")
    )
  }
  
  # Oracle ----------------------------------------------------------------------
  if (Sys.getenv("CDM5_ORACLE_SERVER") != "") {
    port <- "1521"
    parts <- unlist(strsplit(Sys.getenv("CDM5_ORACLE_SERVER"), "/"))
    host <- parts[1]
    sid <- parts[2]
    connectionString <- paste0("jdbc:oracle:thin:@", host, ":", port, ":", sid)
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = details <- createConnectionDetails(
        dbms = "oracle",
        user = Sys.getenv("CDM5_ORACLE_USER"),
        password = URLdecode(Sys.getenv("CDM5_ORACLE_PASSWORD")),
        server = Sys.getenv("CDM5_ORACLE_SERVER")
      ),
      connectionDetails2 = details <- createConnectionDetails(
        dbms = "oracle",
        connectionString = !!connectionString,
        user = Sys.getenv("CDM5_ORACLE_USER"),
        password = URLdecode(Sys.getenv("CDM5_ORACLE_PASSWORD"))
      ),
      cdmDatabaseSchema = Sys.getenv("CDM5_ORACLE_CDM54_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM5_ORACLE_OHDSI_SCHEMA")
    )
  }
  
  # RedShift ----------------------------------------------------------------------
  if (Sys.getenv("CDM5_REDSHIFT_SERVER") != "") {
    parts <- unlist(strsplit(Sys.getenv("CDM5_REDSHIFT_SERVER"), "/"))
    host <- parts[1]
    database <- parts[2]
    port <- "5439"
    connectionString <- paste0("jdbc:redshift://", host, ":", port, "/", database)
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = details <- createConnectionDetails(
        dbms = "redshift",
        user = Sys.getenv("CDM5_REDSHIFT_USER"),
        password = URLdecode(Sys.getenv("CDM5_REDSHIFT_PASSWORD")),
        server = Sys.getenv("CDM5_REDSHIFT_SERVER")
      ),
      connectionDetails2 = details <- createConnectionDetails(
        dbms = "redshift",
        connectionString = connectionString,
        user = Sys.getenv("CDM5_REDSHIFT_USER"),
        password = URLdecode(Sys.getenv("CDM5_REDSHIFT_PASSWORD"))
      ),
      cdmDatabaseSchema = Sys.getenv("CDM5_REDSHIFT_CDM54_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM5_REDSHIFT_OHDSI_SCHEMA")
    )
  }
  
  # Snowflake --------------------------------------------------------------------
  # Disabling Snowflake testing while login problem with new security criteria is being resolved
  # if (Sys.getenv("CDM_SNOWFLAKE_CONNECTION_STRING") != "") {
  #   testServers[[length(testServers) + 1]] <- list(
  #     connectionDetails = details <- createConnectionDetails(
  #       dbms = "snowflake",
  #       user = Sys.getenv("CDM_SNOWFLAKE_USER"),
  #       password = URLdecode(Sys.getenv("CDM_SNOWFLAKE_PASSWORD")),
  #       connectionString = Sys.getenv("CDM_SNOWFLAKE_CONNECTION_STRING")
  #     ),
  #     NULL,
  #     cdmDatabaseSchema = Sys.getenv("CDM_SNOWFLAKE_CDM53_SCHEMA"),
  #     cohortDatabaseSchema = Sys.getenv("CDM_SNOWFLAKE_OHDSI_SCHEMA")
  #   )
  # }
  
  # Databricks (Spark) --------------------------------------------------------------------------
  if (Sys.getenv("CDM5_SPARK_CONNECTION_STRING") != "") {
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = details <- createConnectionDetails(
        dbms = "spark",
        user = Sys.getenv("CDM5_SPARK_USER"),
        password = URLdecode(Sys.getenv("CDM5_SPARK_PASSWORD")),
        connectionString = Sys.getenv("CDM5_SPARK_CONNECTION_STRING")
      ),
      NULL,
      cdmDatabaseSchema = Sys.getenv("CDM5_SPARK_CDM_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM5_SPARK_OHDSI_SCHEMA")
    )
  }
  
  # BigQuery ------------------------------------------------------------------
  if (Sys.getenv("CDM_BIG_QUERY_CONNECTION_STRING") != "") {
    bqKeyFile <- tempfile(fileext = ".json")
    writeLines(Sys.getenv("CDM_BIG_QUERY_KEY_FILE"), bqKeyFile)
    if (testthat::is_testing()) {
      withr::defer(unlink(bqKeyFile, force = TRUE), testthat::teardown_env())
    }
    bqConnectionString <- gsub("<keyfile path>",
                               normalizePath(bqKeyFile, winslash = "/"),
                               Sys.getenv("CDM_BIG_QUERY_CONNECTION_STRING"))
    testServers[[length(testServers) + 1]] <- list(
      connectionDetails = details <- createConnectionDetails(
        dbms = "bigquery",
        user = "",
        password = "",
        connectionString = !!bqConnectionString
      ),
      NULL,
      cdmDatabaseSchema = Sys.getenv("CDM_BIG_QUERY_CDM_SCHEMA"),
      cohortDatabaseSchema = Sys.getenv("CDM_BIG_QUERY_OHDSI_SCHEMA")
    )
  }
  
  # InterSystems IRIS -----------------------------------------------------------------
  # Disabling until license has been renewed (or IRIS support dropped)
  # if (Sys.getenv("CDM_IRIS_CONNECTION_STRING") != "") {
  #   testServers[[length(testServers) + 1]] <- list(
  #     connectionDetails = details <- createConnectionDetails(
  #       dbms = "iris",
  #       user = Sys.getenv("CDM_IRIS_USER"),
  #       password = URLdecode(Sys.getenv("CDM_IRIS_PASSWORD")),
  #       connectionString = Sys.getenv("CDM_IRIS_CONNECTION_STRING")
  #     ),
  #     NULL,
  #     cdmDatabaseSchema = Sys.getenv("CDM_IRIS_CDM_SCHEMA"),
  #     cohortDatabaseSchema = Sys.getenv("CDM_IRIS_OHDSI_SCHEMA")
  #   )
  # }
}
