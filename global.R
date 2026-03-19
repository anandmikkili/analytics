##############################################################################################
# global.R
# Application bootstrap — sources all modules in strict dependency order.
# Executed once at Shiny startup before ui.R / server.R are evaluated.
#
# Dependency order:
#   1. constants  (no deps)
#   2. config     (no deps beyond base R)
#   3. Logger     (depends on config)
#   4. ErrorHandling (depends on Logger)
#   5. ConnectionManager (depends on config, Logger, ErrorHandling)
#   6. PkgLoader  (depends on config for CRAN repo)
#   7. Domain modules (depend on all of the above + packages)
##############################################################################################

library(shiny)
library(shinydashboard)
library(data.table)
library(sqldf)
library(plotly)
library(xlsx)

# --- 1. Cross-cutting infrastructure ---------------------------------------------------------
source("constants.R")
source("config.R")
source("Logger.R")
source("ErrorHandling.R")
source("ConnectionManager.R")

log_info("Infrastructure components loaded")

# --- 2. Apply global R options ---------------------------------------------------------------
options(scipen = config$scipen)

# --- 3. Package management -------------------------------------------------------------------
source("PkgLoader.R")

# --- 4. Domain modules -----------------------------------------------------------------------
source("TrainRelatedDetails.R")
source("TestRelatedDetails.R")
source("ReportingExcel.R")
source("GetDatasetList.R")
source("GetColumnsType.R")
source("DataSummary.R")
source("Preprocess.R")
source("StatisticsTest.R")
source("Clustering.R")
source("Classification.R")
source("Visualize.R")

log_info("All domain modules loaded — application ready")
