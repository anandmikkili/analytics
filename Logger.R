##############################################################################################
# Logger.R
# Structured logging for the analytics application.
# Depends on: config (config$log_level, config$log_file)
#
# Public API:
#   log_info(msg, ...)   - Informational messages
#   log_warn(msg, ...)   - Warnings (non-fatal)
#   log_error(msg, ...)  - Errors (should be caught and handled)
#   log_debug(msg, ...)  - Debug detail (only emitted when LOG_LEVEL=DEBUG)
#
# Reference: Architecture "Logging & Monitoring" cross-cutting component.
##############################################################################################

.LOG_LEVELS <- c(DEBUG = 0L, INFO = 1L, WARN = 2L, ERROR = 3L)

.current_log_level <- function() {
  lvl <- toupper(config$log_level)
  if (lvl %in% names(.LOG_LEVELS)) .LOG_LEVELS[[lvl]] else .LOG_LEVELS[["INFO"]]
}

.log_write <- function(level, msg, ...) {
  if (.LOG_LEVELS[[level]] < .current_log_level()) return(invisible(NULL))

  ts   <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  text <- tryCatch(sprintf(msg, ...), error = function(e) msg)
  line <- sprintf("[%s] [%-5s] %s", ts, level, text)

  message(line)

  log_file <- config$log_file
  if (nchar(log_file) > 0) {
    tryCatch(
      cat(line, "\n", file = log_file, append = TRUE),
      error = function(e) message(sprintf("[LOGGER] Cannot write to log file '%s': %s", log_file, e$message))
    )
  }

  invisible(NULL)
}

log_debug <- function(msg, ...) .log_write("DEBUG", msg, ...)
log_info  <- function(msg, ...) .log_write("INFO",  msg, ...)
log_warn  <- function(msg, ...) .log_write("WARN",  msg, ...)
log_error <- function(msg, ...) .log_write("ERROR", msg, ...)
