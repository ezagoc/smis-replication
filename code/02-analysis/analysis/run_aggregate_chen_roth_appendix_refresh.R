rm(list = ls())

resolve_script_dir <- function() {
  rstudio_path <- tryCatch(
    {
      if (requireNamespace("rstudioapi", quietly = TRUE)) {
        rstudioapi::getActiveDocumentContext()$path
      } else {
        ""
      }
    },
    error = function(...) ""
  )

  if (nzchar(rstudio_path)) {
    return(dirname(normalizePath(rstudio_path, winslash = "/", mustWork = TRUE)))
  }

  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)

  if (length(file_arg) > 0) {
    script_path <- sub("^--file=", "", file_arg[[1]])
    if (file.exists(script_path)) {
      return(dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE)))
    }
  }

  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

setwd(resolve_script_dir())

repo_lib <- normalizePath(file.path(getwd(), "../../../.r-lib"), winslash = "/", mustWork = FALSE)
if (dir.exists(repo_lib)) {
  .libPaths(c(repo_lib, .libPaths()))
}

progress_log <- function(...) {
  cat(sprintf("[%s] %s\n", format(Sys.time(), "%H:%M:%S"), paste0(..., collapse = "")))
  flush.console()
}

run_step <- function(script_path, label) {
  progress_log(label)
  step_env <- new.env(parent = globalenv())
  sys.source(script_path, envir = step_env, chdir = TRUE)
}

run_step(
  "extensive_aggregate_batches_chen_roth.R",
  "Running extensive aggregated Chen-Roth results"
)

run_step(
  "extensive_aggregate_batches_strong_chen_roth.R",
  "Running extensive aggregated Chen-Roth results for strong followers only"
)

run_step(
  "intensive_aggregate_batches_chen_roth.R",
  "Running intensive aggregated Chen-Roth results"
)

run_step(
  "ads_intensive_aggregate_batches_chen_roth.R",
  "Running ads aggregated Chen-Roth results"
)

run_step(
  "export_aggregate_control_stats.R",
  "Refreshing aggregate control statistics"
)

run_step(
  "../graphs/plot_aggregate_results_mock_style.R",
  "Refreshing mock-style aggregate plots"
)
