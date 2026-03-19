##############################################################################################
# config.R
# Environment-aware configuration — replaces all hardcoded Windows paths.
# Values are read from environment variables; sensible defaults are provided.
#
# Usage:
#   Set env vars before launching the app, e.g.:
#     export ANALYTICS_DATA_DIR=/path/to/data
#     export LOG_LEVEL=DEBUG
#   Or rely on defaults: data/ subdirectory next to this file.
#
# Reference: Architecture cross-cutting "Configuration Migration" component.
##############################################################################################

# --- App root resolution --------------------------------------------------------------------
# Prefer an explicit env var; fall back to the directory containing this script.
.script_dir <- tryCatch(
  normalizePath(dirname(sys.frame(1)$ofile), mustWork = FALSE),
  error = function(e) normalizePath(".", mustWork = FALSE)
)

APP_ROOT <- Sys.getenv("ANALYTICS_ROOT", unset = .script_dir)

# --- Configuration list ---------------------------------------------------------------------
config <- list(

  # Data paths
  data_dir       = Sys.getenv("ANALYTICS_DATA_DIR",  file.path(APP_ROOT, "data")),
  main_data_file = Sys.getenv("ANALYTICS_MAIN_FILE", "FULL_REQ.txt"),
  tree_data_file = Sys.getenv("ANALYTICS_TREE_FILE", "Train_Sample.csv"),

  # R display options
  scipen = 999,

  # Package management
  cran_repo = Sys.getenv("CRAN_REPO", "https://cran.rstudio.com/"),

  # Logging
  log_level = Sys.getenv("LOG_LEVEL", "INFO"),   # DEBUG | INFO | WARN | ERROR
  log_file  = Sys.getenv("LOG_FILE",  "")        # empty string = console only
)

rm(.script_dir)
