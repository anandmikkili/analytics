##############################################################################################
# ErrorHandling.R
# Centralised error and warning handling utilities.
# Depends on: Logger (log_error, log_warn)
#
# Public API:
#   safe_call(expr, fallback, context)  - Execute expr; on error log & return fallback
#   safe_render(expr, context)          - Shiny-safe wrapper for render* blocks
#   validate_data(df, name)             - Assert a data.frame/data.table is non-empty
#
# Reference: Architecture cross-cutting "Error Handling" component.
##############################################################################################

# safe_call ------------------------------------------------------------------------------------
# Wraps any R expression in tryCatch. On error, logs the message and returns `fallback`.
# On warning, logs and continues (muffles the warning so Shiny doesn't surface it).
#
# Args:
#   expr     - R expression to evaluate (use {} for multi-line)
#   fallback - Value to return when an error occurs (default NULL)
#   context  - Human-readable label for log messages (default "operation")
#
# Returns: result of expr on success, fallback on error.
safe_call <- function(expr, fallback = NULL, context = "operation") {
  withCallingHandlers(
    tryCatch(
      expr,
      error = function(e) {
        log_error("[%s] %s", context, conditionMessage(e))
        fallback
      }
    ),
    warning = function(w) {
      log_warn("[%s] %s", context, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
}

# safe_render ----------------------------------------------------------------------------------
# Convenience alias for Shiny render* blocks. Returns NULL on failure so the output
# is blank rather than crashing the session.
safe_render <- function(expr, context = "render") {
  safe_call(expr, fallback = NULL, context = context)
}

# validate_data --------------------------------------------------------------------------------
# Stops with a descriptive error if `df` is NULL, not a data.frame/data.table, or has 0 rows.
# Intended to be called inside safe_call so the error is caught and logged gracefully.
#
# Args:
#   df   - Object to validate
#   name - Label used in the error message
validate_data <- function(df, name = "dataset") {
  if (is.null(df)) {
    stop(sprintf("'%s' is NULL", name))
  }
  if (!is.data.frame(df) && !data.table::is.data.table(df)) {
    stop(sprintf("'%s' is not a data.frame or data.table (got %s)", name, class(df)[1]))
  }
  if (nrow(df) == 0L) {
    stop(sprintf("'%s' is empty (0 rows)", name))
  }
  invisible(df)
}
