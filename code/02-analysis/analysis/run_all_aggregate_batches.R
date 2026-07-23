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

message("Running extensive aggregated results")
source("extensive_aggregate_batches_500.R")

message("Running extensive aggregated results with the Chen-Roth transform")
source("extensive_aggregate_batches_chen_roth.R")

message("Running extensive aggregated results for strong followers only")
source("extensive_aggregate_batches_500_strong.R")

message("Running extensive aggregated results for strong followers only with the Chen-Roth transform")
source("extensive_aggregate_batches_strong_chen_roth.R")

message("Running intensive aggregated results")
source("intensive_aggregate_batches_1000.R")

message("Running intensive aggregated results with the Chen-Roth transform")
source("intensive_aggregate_batches_chen_roth.R")

message("Running intensive aggregated results for strong followers only")
source("intensive_aggregate_batches_1000_strong.R")

message("Running ads aggregated results with the Chen-Roth transform")
source("ads_intensive_aggregate_batches_chen_roth.R")
