rm(list = ls())

resolve_script_dir <- function() {
  frame_files <- vapply(
    sys.frames(),
    function(env) {
      ofile <- env$ofile
      if (is.null(ofile)) "" else ofile
    },
    character(1)
  )

  frame_files <- frame_files[nzchar(frame_files)]

  if (length(frame_files) > 0) {
    return(dirname(normalizePath(tail(frame_files, 1), winslash = "/", mustWork = TRUE)))
  }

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

analysis_dir <- resolve_script_dir()
attrition_dir <- normalizePath(file.path(analysis_dir, "../attrition"), winslash = "/", mustWork = TRUE)

run_attrition_tables <- TRUE
run_first_stage_estimates <- TRUE
run_first_stage_tables <- TRUE
run_first_stage_panel_tables <- TRUE

timestamp <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

run_isolated_source <- function(path, label = basename(path)) {
  full_path <- normalizePath(path, winslash = "/", mustWork = TRUE)

  message("")
  message("[", timestamp(), "] ========================================")
  message("[", timestamp(), "] Running: ", label)
  message("[", timestamp(), "] Source:  ", full_path)
  message("[", timestamp(), "] ========================================")

  source(
    full_path,
    local = new.env(parent = globalenv()),
    echo = FALSE,
    chdir = TRUE
  )
}

first_stage_specs <- list(
  list(
    sample_kind = "extensive",
    strong_only = FALSE,
    results_subdir = "first_stage_extensive_all_transforms",
    file_stub = "first_stage_extensive_all_transforms",
    table_stub = "first_stage_extensive_all_transforms",
    table_title = "Average effect of one initially-followed SMI being assigned to treatment on number of ad retweets and SMI retweets"
  ),
  list(
    sample_kind = "extensive",
    strong_only = TRUE,
    results_subdir = "first_stage_extensive_all_transforms_strong",
    file_stub = "first_stage_extensive_all_transforms_strong",
    table_stub = "first_stage_extensive_all_transforms_strong",
    table_title = "Average effect of one strongly-followed SMI being assigned to treatment on number of ad retweets and SMI retweets"
  ),
  list(
    sample_kind = "intensive",
    strong_only = FALSE,
    results_subdir = "first_stage_intensive_all_transforms",
    file_stub = "first_stage_intensive_all_transforms",
    table_stub = "first_stage_intensive_all_transforms",
    table_title = "Sample-weighted average marginal effect of an additional initially-followed SMI being assigned to treatment on number of ad retweets and SMI retweets"
  ),
  list(
    sample_kind = "intensive",
    strong_only = TRUE,
    results_subdir = "first_stage_intensive_all_transforms_strong",
    file_stub = "first_stage_intensive_all_transforms_strong",
    table_stub = "first_stage_intensive_all_transforms_strong",
    table_title = "Sample-weighted average marginal effect of an additional strongly-followed SMI being assigned to treatment on number of ad retweets and SMI retweets"
  )
)

run_first_stage_spec <- function(spec, runner, label_suffix) {
  run_env <- new.env(parent = globalenv())

  for (name in names(spec)) {
    assign(name, spec[[name]], envir = run_env)
  }

  message("")
  message("[", timestamp(), "] ========================================")
  message(
    "[", timestamp(), "] Running first-stage ",
    spec$sample_kind,
    if (isTRUE(spec$strong_only)) " strong" else "",
    " ",
    label_suffix
  )
  message("[", timestamp(), "] Results: ", spec$results_subdir)
  message("[", timestamp(), "] ========================================")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(analysis_dir)

  source(
    file.path(analysis_dir, runner),
    local = run_env,
    echo = FALSE,
    chdir = TRUE
  )
}

if (run_attrition_tables) {
  run_isolated_source(
    file.path(attrition_dir, "run_all_attrition_tables.R"),
    label = "attrition and sample-restriction balance tables"
  )
}

if (run_first_stage_estimates) {
  invisible(lapply(
    first_stage_specs,
    run_first_stage_spec,
    runner = "first_stage_all_transforms_runner.R",
    label_suffix = "estimates"
  ))
}

if (run_first_stage_tables) {
  invisible(lapply(
    first_stage_specs,
    run_first_stage_spec,
    runner = "first_stage_all_transforms_tables_runner.R",
    label_suffix = "tables"
  ))
}

if (run_first_stage_panel_tables) {
  run_isolated_source(
    file.path(analysis_dir, "first_stage_batch1_panel_tables.R"),
    label = "Batch 1 first-stage full/strong panel tables"
  )
}

message("")
message("[", timestamp(), "] Done: attrition, sample-restriction balance, and first-stage tables helper")
