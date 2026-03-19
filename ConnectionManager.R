##############################################################################################
# ConnectionManager.R
# Abstracts all data source access behind a consistent interface.
# Currently file-based (CSV/TXT); structured so future MSSQL / Oracle connections
# can be added here without changing any business-logic modules.
#
# Depends on: config, Logger, ErrorHandling, data.table
#
# Public API:
#   cm_load_main_data()  - Load primary churn dataset (FULL_REQ.txt)
#   cm_load_tree_data()  - Load decision-tree training sample (Train_Sample.csv)
#
# Reference: Architecture cross-cutting "Connection Manager" component.
##############################################################################################

# cm_load_main_data ----------------------------------------------------------------------------
# Returns the primary churn dataset as a data.table.
# Falls back to an empty data.table and logs the error if the file cannot be read.
cm_load_main_data <- function() {
  path <- file.path(config$data_dir, config$main_data_file)
  log_info("Loading main dataset: %s", path)

  result <- safe_call(
    {
      dt <- data.table::fread(path)
      validate_data(dt, "main dataset")
      log_info("Main dataset loaded: %d rows x %d cols", nrow(dt), ncol(dt))
      dt
    },
    fallback = data.table::data.table(),
    context  = "cm_load_main_data"
  )
  result
}

# cm_load_tree_data ----------------------------------------------------------------------------
# Returns the decision-tree training sample as a data.table with Churn_Status as factor.
# Falls back to an empty data.table on failure.
cm_load_tree_data <- function() {
  path <- file.path(config$data_dir, config$tree_data_file)
  log_info("Loading tree dataset: %s", path)

  result <- safe_call(
    {
      dt <- data.table::fread(path)
      validate_data(dt, "tree dataset")
      dt[[COL_CHURN_STATUS]] <- as.factor(dt[[COL_CHURN_STATUS]])
      log_info("Tree dataset loaded: %d rows x %d cols", nrow(dt), ncol(dt))
      dt
    },
    fallback = data.table::data.table(),
    context  = "cm_load_tree_data"
  )
  result
}

# ---------------------------------------------------------------------------
# Extension point: add database connections here when needed, e.g.:
#
# cm_connect_mssql <- function() {
#   DBI::dbConnect(
#     odbc::odbc(),
#     Driver   = Sys.getenv("MSSQL_DRIVER"),
#     Server   = Sys.getenv("MSSQL_SERVER"),
#     Database = Sys.getenv("MSSQL_DATABASE"),
#     UID      = Sys.getenv("MSSQL_USER"),
#     PWD      = Sys.getenv("MSSQL_PASSWORD")
#   )
# }
#
# cm_connect_oracle <- function() { ... }
# ---------------------------------------------------------------------------
