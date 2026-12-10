# The weekly update, in order. The model itself is not retrained; it only scores new shots.
WEEKLY_STEPS <- c("scripts/01_download.R", "scripts/02_build_tables.R", "scripts/03_train_xg.R --score-only",
                  "scripts/04_analyses.R", "scripts/05_build_site.R")

run_script <- function(step) {
  system2(file.path(R.home("bin"), "Rscript"), strsplit(step, " ", fixed = TRUE)[[1]])
}

run_steps <- function(steps, run = run_script) {
  for (step in steps) {
    cat("\n==>", step, "\n")
    if (run(step) != 0) stop("Update stopped: ", step, " failed. Nothing after it ran.", call. = FALSE)
  }
  invisible(TRUE)
}
