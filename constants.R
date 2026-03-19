##############################################################################################
# constants.R
# Central registry of all magic strings and identifiers used across modules.
# Reference: Architecture cross-cutting "Constants" component.
##############################################################################################

# --- Customer Segment Labels -----------------------------------------------------------------
SEGMENT_OVERALL <- "OverAll"
SEGMENT_HIGH    <- "High"
SEGMENT_MEDIUM  <- "Medium"
SEGMENT_LOW     <- "Low"

# --- Column Names (primary dataset) ----------------------------------------------------------
COL_TRAIN_STATUS    <- "TRAIN_ASPU_STATUS"
COL_TEST_STATUS     <- "TEST_ASPU_STATUS"
COL_TRAIN_PREDICTED <- "TRAINPREDICTED"
COL_TEST_PREDICTED  <- "TESTPREDICTED"
COL_TEST_COC        <- "TESTCOC"
COL_ACTUAL_STATUS   <- "ACTUAL_STATUS"
COL_TARIFF_PLAN     <- "M1M2M3_TARIFF_PLAN"
COL_REGION          <- "M1M2M3_REGION"
COL_VALUE_SEG       <- "M1M2M3_VALUE_SEG_STATUS"
COL_AON_MONTHS      <- "AON_MONTHS"
COL_CHURN_STATUS    <- "Churn_Status"

# --- Segment Values --------------------------------------------------------------------------
ASPU_HIGH   <- "H"
ASPU_MEDIUM <- "M"
ASPU_LOW    <- "L"

CHURN_YES <- "Y"
CHURN_NO  <- "N"

# --- Report Output ---------------------------------------------------------------------------
REPORT_DATE_FORMAT <- "%d%m%Y"
REPORT_FILE_PREFIX <- "Churn_Report_"
REPORT_FILE_EXT    <- ".xlsx"

# --- Sheet Names (Excel report) --------------------------------------------------------------
SHEET_TRAIN        <- "Training Set Report"
SHEET_TEST         <- "Test Set Report"
SHEET_CHURN_REASON <- "Churn Reason Report"
