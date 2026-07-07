###############################################################################
# MONTHLY UPDATE — fetch new alerts, append (deploy is manual — see below)
###############################################################################
# This is the single entry point for the scheduled monthly run.
# It does three things:
#   0. Backs up the current data/*.qs2 files (in case this run fails badly).
#   1. Runs the preprocessing pipeline in INCREMENTAL mode (fetches only new/
#      updated alerts since the last run, appends them to the existing .qs2
#      files — does NOT touch the 2012-2020 historical merge).
#   2. Writes a timestamped log so you can check it ran successfully without
#      having to be at the machine.
#
# DEPLOY IS INTENTIONALLY NOT AUTOMATED HERE. rsconnect::deployApp(appId=...)
# hits an internal bug for Posit Connect Cloud accounts (client$getApplication
# isn't implemented — "attempt to apply non-function"), confirmed present in
# rsconnect 1.10.0 (the current CRAN release as of this writing, so no update
# fixes it), and there's no verified-safe appName to fall back to since Posit
# Publisher's own deployment record doesn't track one (guessing one already
# created a duplicate app once). Posit Publisher itself has no headless CLI
# yet either. So: once this script finishes, open this project in VS Code and
# click Deploy in the Posit Publisher extension — the same tool that already
# deploys correctly to this app. That's a ~2 minute monthly task, not the
# fully hands-off pipeline originally hoped for, but it's the reliable path
# given the current state of Connect Cloud's tooling. Revisit automating the
# deploy step if rsconnect patches this in a future release.
#
# This script assumes it lives in the same folder as app.R and
# Processing_All_MTA_Delays_2012-Present.R (i.e. your project root).

project_dir <- "your_filepath_here"
setwd(project_dir)

log_dir  <- file.path(project_dir, "logs")
if (!dir.exists(log_dir)) dir.create(log_dir)
log_file <- file.path(log_dir, sprintf("update_%s.log", format(Sys.time(), "%Y-%m-%d_%H%M%S")))

log_con <- file(log_file, open = "wt")
sink(log_con, type = "output")
sink(log_con, type = "message")

run_ok     <- TRUE
error_calls <- NULL

# withCallingHandlers captures the call stack (via sys.calls()) at the exact
# moment an error is signaled, before R unwinds the stack. A plain tryCatch
# error handler runs *after* unwinding, so sys.calls() there only shows calls
# up to tryCatch itself — not helpful for finding where inside the pipeline
# or deploy step things actually broke. This inner handler doesn't stop the
# error (withCallingHandlers can't, by design) — it just grabs the stack and
# lets the error keep propagating up to the outer tryCatch below, which does
# the actual stopping and logging.
tryCatch({
  withCallingHandlers({
    
    message(sprintf("=== Monthly update started: %s ===", Sys.time()))
    
    # ---- 0. back up current data files before touching anything ----
    # Protects against a corrupted/failed incremental run overwriting the
    # alerts_lines.qs2 / alerts_stations.qs2 files that contain the full
    # 2012-present merged history (that history is expensive to rebuild —
    # it requires re-running the historical CSV merge in Section 12).
    backup_root <- file.path(project_dir, "data_backups")
    if (!dir.exists(backup_root)) dir.create(backup_root)
    backup_dir <- file.path(backup_root, format(Sys.time(), "%Y-%m-%d_%H%M%S"))
    dir.create(backup_dir)
    data_files <- list.files(file.path(project_dir, "data"), pattern = "\\.qs2$", full.names = TRUE)
    copy_ok <- file.copy(data_files, backup_dir)
    if (!all(copy_ok)) stop("Backup failed for one or more data files — aborting before touching live data.")
    message(sprintf("Backed up %d data files to %s", length(data_files), backup_dir))
    
    # keep only the most recent 6 backups (roughly half a year at monthly cadence)
    all_backups <- list.dirs(backup_root, recursive = FALSE)
    if (length(all_backups) > 6) {
      old_backups <- head(sort(all_backups), length(all_backups) - 6)
      unlink(old_backups, recursive = TRUE)
      message(sprintf("Pruned %d old backup(s)", length(old_backups)))
    }
    
    # ---- 1. fetch + append new data ----
    # Sourced into its own throwaway environment (not local=TRUE / the global
    # env) so variables inside the pipeline — e.g. its own `con` for the
    # DuckDB connection in Section 12 — can't collide with or overwrite
    # variables in this wrapper script.
    INCREMENTAL <- TRUE
    pipeline_env <- new.env()
    assign("INCREMENTAL", INCREMENTAL, envir = pipeline_env)
    source("Processing_All_MTA_Delays_2012-Present.R", local = pipeline_env)
    
    message(sprintf("=== Preprocessing complete: %s ===", Sys.time()))
    message("=== ACTION NEEDED: open this project in VS Code and click Deploy ===")
    message("=== in the Posit Publisher extension to push the refreshed data. ===")
    
  }, error = function(e) {
    error_calls <<- sys.calls()
  })
}, error = function(e) {
  run_ok <<- FALSE
  message(sprintf("!!! MONTHLY UPDATE FAILED: %s", conditionMessage(e)))
  if (!is.null(error_calls)) {
    message("Call stack at time of error (innermost last):")
    n <- length(error_calls)
    for (i in seq_len(n)) {
      message(sprintf("  %2d: %s", i, paste(deparse(error_calls[[i]]), collapse = " ")))
    }
  }
})

sink(type = "message")
sink(type = "output")
close(log_con)

# also print a one-line summary to stdout so Task Scheduler's own history
# shows pass/fail at a glance, even if you don't open the log file
if (run_ok) {
  cat(sprintf("[OK] Data refresh succeeded — deploy manually via Posit Publisher. See %s\n", log_file))
} else {
  cat(sprintf("[FAILED] Monthly update failed — see %s\n", log_file))
  quit(status = 1)  # non-zero exit code so Task Scheduler flags it as failed
}