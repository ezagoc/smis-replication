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

script_dir <- resolve_script_dir()
setwd(script_dir)

source("supplemental_outcome_helpers.R")

initial_path <- repo_initial_path()
src_path <- paste0(initial_path, "src/utils/")
source_files <- c(
  "funcs_analysis.R",
  "constants_final.R",
  "import_data.R"
)

invisible(lapply(paste0(src_path, source_files), source))
ipak(c(packages, "fastDummies"))

stage <- "stage1_2"
batch_filter <- "b1"
influencer_thr <- 9
n_posts_thr <- 0

results_root <- results_path("first_stage_batch1_panel_tables")
estimates_dir <- file.path(results_root, "estimates")
tables_dir <- file.path(results_root, "tables")

dir.create(results_root, recursive = TRUE, showWarnings = FALSE)
dir.create(estimates_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)

transform_order <- c("IHS (arcsinh)", "log(y+1)", "Dummy (y>0)", "Chen-Roth")
outcome_order <- c("Ads Retweets", "SMI Retweets")

outcome_vars <- c(
  "ihs_ads", "ihs_smi",
  "log1p_ads", "log1p_smi",
  "dummy_ads", "dummy_smi",
  "cr_ads", "cr_smi"
)

transform_map <- c(
  ihs_ads = "IHS (arcsinh)",
  ihs_smi = "IHS (arcsinh)",
  log1p_ads = "log(y+1)",
  log1p_smi = "log(y+1)",
  dummy_ads = "Dummy (y>0)",
  dummy_smi = "Dummy (y>0)",
  cr_ads = "Chen-Roth",
  cr_smi = "Chen-Roth"
)

outcome_map <- c(
  ihs_ads = "Ads Retweets",
  ihs_smi = "SMI Retweets",
  log1p_ads = "Ads Retweets",
  log1p_smi = "SMI Retweets",
  dummy_ads = "Ads Retweets",
  dummy_smi = "SMI Retweets",
  cr_ads = "Ads Retweets",
  cr_smi = "SMI Retweets"
)

panel_specs <- list(
  list(panel = "Panel A: Full sample", strong_only = FALSE),
  list(panel = "Panel B: Strong follower sample", strong_only = TRUE)
)

read_excel_short_path <- function(path) {
  short_copy <- tempfile(pattern = "xlsx_", tmpdir = tempdir(), fileext = ".xlsx")
  on.exit(unlink(short_copy), add = TRUE)
  file.copy(path, short_copy, overwrite = TRUE)
  readxl::read_excel(short_copy)
}

safe_min_pos <- function(x) {
  min_pos <- suppressWarnings(min(x[x > 0], na.rm = TRUE))

  if (!is.finite(min_pos)) {
    return(1)
  }

  min_pos
}

add_weights <- function(data) {
  data |>
    mutate(weights = ifelse(total_influencers > 0, 1 / total_influencers, NA_real_)) |>
    filter(!is.na(weights))
}

load_first_stage_data <- function(sample_kind, strong_only) {
  if (!sample_kind %in% c("extensive", "intensive", "ads")) {
    stop("sample_kind must be extensive, intensive, or ads.", call. = FALSE)
  }

  belp90 <- read_parquet("../../../data/04-analysis/joint/below_p90_p95_divider.parquet") |>
    select(follower_id:percentile) |>
    select(-n_posts_base) |>
    distinct(follower_id, batch_id, pais, .keep_all = TRUE)

  df_s <- read_parquet("../../../data/others/RTs_counts_smi.parquet") |>
    select(follower_id = id, RTs_smi_treatment) |>
    distinct(follower_id, .keep_all = TRUE)

  df_a <- read_parquet("../../../data/others/RTs_counts_ads.parquet") |>
    select(follower_id = id, RTs_ads_treatment) |>
    distinct(follower_id, .keep_all = TRUE)

  base_df <- get_analysis_ver_final_winsor(
    stage = stage,
    batches = "b1b2",
    initial_path = initial_path
  ) |>
    filter(batch_id == batch_filter) |>
    filter(n_posts_base > n_posts_thr) |>
    left_join(df_s, by = "follower_id", relationship = "many-to-one") |>
    left_join(df_a, by = "follower_id", relationship = "many-to-one") |>
    mutate(
      ads = ifelse(is.na(RTs_ads_treatment), 0, RTs_ads_treatment),
      smi = ifelse(is.na(RTs_smi_treatment), 0, RTs_smi_treatment),
      dummy_ads = ifelse(ads > 0, 1, 0),
      dummy_smi = ifelse(smi > 0, 1, 0),
      total_treated = t_strong + t_weak + t_neither,
      total_influencers = c_t_strong_total + c_t_weak_total + c_t_neither_total,
      strat_block1 = paste0(strat_block1, batch_id, pais)
    ) |>
    left_join(
      belp90,
      by = c("follower_id", "batch_id", "pais"),
      relationship = "many-to-one"
    ) |>
    filter(below_p90 == 1)

  if (sample_kind == "extensive") {
    base_df <- base_df |>
      filter(total_influencers == 1)
  } else {
    base_df <- base_df |>
      filter(total_influencers < influencer_thr)
  }

  if (strong_only) {
    base_df <- base_df |>
      filter(c_t_strong_total > 0)
  }

  min_pos_ads <- safe_min_pos(base_df$ads)
  min_pos_smi <- safe_min_pos(base_df$smi)

  base_df |>
    mutate(
      ihs_ads = asinh(ads),
      ihs_smi = asinh(smi),
      log1p_ads = log(ads + 1),
      log1p_smi = log(smi + 1),
      cr_ads = ifelse(ads == 0, -min_pos_ads, log(ads)),
      cr_smi = ifelse(smi == 0, -min_pos_smi, log(smi))
    )
}

build_interactions <- function(data) {
  interactions <- generate_interactions(
    data |>
      select(follower_id, pais, batch_id, total_treated, total_influencers)
  )

  int_cols <- grep("^tao_", names(interactions), value = TRUE)

  list(
    data = data |>
      left_join(interactions, by = c("follower_id", "pais", "batch_id")),
    int_cols = int_cols
  )
}

fit_r2 <- function(fit) {
  value <- tryCatch(
    as.numeric(unlist(fitstat(fit, "r2"))[[1]]),
    error = function(...) NA_real_
  )

  if (!is.na(value)) {
    return(value)
  }

  if (!is.null(fit$sq.cor) && length(fit$sq.cor) > 0) {
    return(unname(as.numeric(fit$sq.cor[[1]])))
  }

  NA_real_
}

format_estimate_rows <- function(rows) {
  rows |>
    mutate(
      transform = unname(transform_map[var]),
      outcome = unname(outcome_map[var])
    ) |>
    select(transform, outcome, var, coef, sd, control_mean, r2, n)
}

load_smi_estimates <- function(sample_kind, strong_only) {
  results_subdir <- paste0(
    "first_stage_",
    sample_kind,
    "_all_transforms",
    if (strong_only) "_strong" else ""
  )

  file_stub <- paste0(
    "first_stage_",
    sample_kind,
    "_all_transforms",
    if (strong_only) "_strong" else ""
  )

  estimate_path <- file.path(
    "../../../results",
    results_subdir,
    "estimates",
    paste0(file_stub, "_b1_500perm_estimates.xlsx")
  )

  if (!file.exists(estimate_path)) {
    stop("Missing existing first-stage estimate file: ", estimate_path, call. = FALSE)
  }

  read_excel_short_path(estimate_path) |>
    select(var, coef, sd)
}

compute_smi_stats <- function(sample_kind, strong_only) {
  base_df <- load_first_stage_data(sample_kind, strong_only) |>
    add_weights()

  interaction_fit <- build_interactions(base_df)
  analysis_df <- interaction_fit$data
  int_cols <- interaction_fit$int_cols
  rhs <- paste(c("total_treated", int_cols), collapse = " + ")
  fe_rhs <- if (sample_kind == "intensive") {
    "total_influencers + pais + batch_id"
  } else {
    "pais + batch_id"
  }

  stats_df <- map_dfr(outcome_vars, function(outcome_var) {
    fmla <- as.formula(paste0(outcome_var, " ~ ", rhs, " | ", fe_rhs))
    fit <- feols(fmla, data = analysis_df, weights = ~weights)

    tibble(
      var = outcome_var,
      r2 = fit_r2(fit),
      n = nobs(fit)
    )
  })

  control_means <- base_df |>
    filter(ads_treatment == 0, total_treated == 0) |>
    summarise(across(all_of(outcome_vars), \(x) mean(x, na.rm = TRUE))) |>
    pivot_longer(cols = everything(), names_to = "var", values_to = "control_mean")

  load_smi_estimates(sample_kind, strong_only) |>
    left_join(control_means, by = "var") |>
    left_join(stats_df, by = "var") |>
    format_estimate_rows()
}

compute_ads_stats <- function(strong_only) {
  base_df <- load_first_stage_data("ads", strong_only)

  map_dfr(outcome_vars, function(outcome_var) {
    fmla <- as.formula(paste0(outcome_var, " ~ ads_treatment | strat_block1"))
    fit <- feols(fmla, data = base_df, vcov = "HC1")
    fit_coef <- coef(fit)[["ads_treatment"]]
    fit_se <- se(fit)[["ads_treatment"]]

    control_mean <- base_df |>
      filter(ads_treatment == 0) |>
      summarise(control_mean = mean(.data[[outcome_var]], na.rm = TRUE)) |>
      pull(control_mean)

    tibble(
      transform = unname(transform_map[outcome_var]),
      outcome = unname(outcome_map[outcome_var]),
      var = outcome_var,
      coef = unname(fit_coef),
      sd = unname(fit_se),
      control_mean = control_mean,
      r2 = fit_r2(fit),
      n = nobs(fit)
    )
  })
}

fmt_num <- function(x, digits = 3) {
  if (length(x) == 0 || is.na(x) || is.nan(x)) {
    return("")
  }

  formatC(x, digits = digits, format = "f")
}

fmt_int <- function(x) {
  if (length(x) == 0 || is.na(x) || is.nan(x)) {
    return("")
  }

  as.character(as.integer(x))
}

fmt_se <- function(x) {
  if (length(x) == 0 || is.na(x) || is.nan(x)) {
    return("")
  }

  paste0("(", fmt_num(x, 3), ")")
}

fmt_coef <- function(coef, sd, digits = 3) {
  if (length(coef) == 0 || is.na(coef) || is.nan(coef)) {
    return("")
  }

  if (length(sd) == 0 || is.na(sd) || is.nan(sd) || sd <= 0) {
    return(fmt_num(coef, digits))
  }

  p_value <- 2 * (1 - pnorm(abs(coef / sd)))
  stars <- if (p_value < 0.01) {
    "***"
  } else if (p_value < 0.05) {
    "**"
  } else if (p_value < 0.1) {
    "*"
  } else {
    ""
  }

  paste0(fmt_num(coef, digits), stars)
}

order_panel_rows <- function(df) {
  expand.grid(
    transform = transform_order,
    outcome = outcome_order,
    stringsAsFactors = FALSE
  ) |>
    as_tibble() |>
    left_join(df, by = c("transform", "outcome")) |>
    mutate(
      transform = factor(transform, levels = transform_order),
      outcome = factor(outcome, levels = outcome_order)
    ) |>
    arrange(transform, outcome)
}

panel_cells <- function(panel_df, value_col, formatter) {
  ordered <- order_panel_rows(panel_df)

  apply(
    matrix(
      vapply(ordered[[value_col]], formatter, character(1)),
      nrow = 2,
      byrow = FALSE
    ),
    2,
    paste,
    collapse = " & "
  )
}

panel_coef_cells <- function(panel_df) {
  ordered <- order_panel_rows(panel_df)

  apply(
    matrix(
      mapply(fmt_coef, ordered$coef, ordered$sd, SIMPLIFY = TRUE),
      nrow = 2,
      byrow = FALSE
    ),
    2,
    paste,
    collapse = " & "
  )
}

build_panel_block <- function(panel_label, panel_df, treatment_label) {
  coef_cells <- panel_coef_cells(panel_df)
  se_cells <- panel_cells(panel_df, "sd", fmt_se)
  mean_cells <- panel_cells(panel_df, "control_mean", \(x) fmt_num(x, 4))
  r2_cells <- panel_cells(panel_df, "r2", \(x) fmt_num(x, 3))
  n_cells <- panel_cells(panel_df, "n", fmt_int)

  c(
    paste0("\\multicolumn{9}{l}{\\textit{", panel_label, "}} \\\\"),
    paste0(treatment_label, " & ", paste(coef_cells, collapse = " & "), " \\\\"),
    paste0(" & ", paste(se_cells, collapse = " & "), " \\\\"),
    paste0("Control-group mean & ", paste(mean_cells, collapse = " & "), " \\\\"),
    paste0("R2 & ", paste(r2_cells, collapse = " & "), " \\\\"),
    paste0("Observations & ", paste(n_cells, collapse = " & "), " \\\\")
  )
}

build_panel_table <- function(df, table_title, table_label, treatment_label, notes) {
  panel_blocks <- map(
    panel_specs,
    function(spec) {
      panel_df <- df |> filter(panel == spec$panel)
      build_panel_block(spec$panel, panel_df, treatment_label)
    }
  )

  panel_lines <- unlist(
    map2(panel_blocks, seq_along(panel_blocks), function(block, idx) {
      if (idx < length(panel_blocks)) {
        c(block, "\\midrule")
      } else {
        block
      }
    }),
    use.names = FALSE
  )

  lines <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    paste0("\\caption{", table_title, "}"),
    paste0("\\label{", table_label, "}"),
    "\\scriptsize",
    "\\begin{adjustbox}{width=\\textwidth}",
    "\\begin{tabular}{lcccccccc}",
    "\\toprule",
    " & \\multicolumn{2}{c}{IHS (arcsinh)} & \\multicolumn{2}{c}{log(y+1)} & \\multicolumn{2}{c}{Dummy (y>0)} & \\multicolumn{2}{c}{Chen-Roth} \\\\",
    " & Ads & SMI & Ads & SMI & Ads & SMI & Ads & SMI \\\\",
    "\\midrule",
    panel_lines,
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{adjustbox}",
    paste0("\\floatfoot{\\textit{Notes:} ", notes, "}"),
    "\\end{table}"
  )

  paste(lines, collapse = "\n")
}

write_panel_outputs <- function(df, file_stub, table_title, table_label, treatment_label, notes) {
  write_xlsx(
    df,
    file.path(estimates_dir, paste0(file_stub, ".xlsx"))
  )

  table_tex <- build_panel_table(
    df = df,
    table_title = table_title,
    table_label = table_label,
    treatment_label = treatment_label,
    notes = notes
  )

  writeLines(table_tex, file.path(tables_dir, paste0(file_stub, ".tex")))
}

build_combined_spec_block <- function(spec_label, panel_df, treatment_label) {
  panel_blocks <- map(
    panel_specs,
    function(spec) {
      subpanel_label <- sub("^Panel [AB]: ", "", spec$panel)
      spec_panel_df <- panel_df |> filter(panel == spec$panel)
      build_panel_block(subpanel_label, spec_panel_df, treatment_label)
    }
  )

  block_lines <- unlist(
    map2(panel_blocks, seq_along(panel_blocks), function(block, idx) {
      if (idx < length(panel_blocks)) {
        c(block, "\\cmidrule(lr){1-9}")
      } else {
        block
      }
    }),
    use.names = FALSE
  )

  c(
    paste0("\\multicolumn{9}{l}{\\textbf{", spec_label, "}} \\\\"),
    block_lines
  )
}

build_combined_table <- function(extensive_df, intensive_df, ads_df) {
  spec_blocks <- list(
    build_combined_spec_block(
      spec_label = "Panel A: Extensive-margin SMI treatment",
      panel_df = extensive_df,
      treatment_label = "Treated SMI"
    ),
    build_combined_spec_block(
      spec_label = "Panel B: Intensive-margin SMI treatment",
      panel_df = intensive_df,
      treatment_label = "Additional treated SMI"
    ),
    build_combined_spec_block(
      spec_label = "Panel C: Ads treatment",
      panel_df = ads_df,
      treatment_label = "Ads treatment"
    )
  )

  spec_lines <- unlist(
    map2(spec_blocks, seq_along(spec_blocks), function(block, idx) {
      if (idx < length(spec_blocks)) {
        c(block, "\\midrule")
      } else {
        block
      }
    }),
    use.names = FALSE
  )

  notes <- paste(
    "Columns report retweets of paid-for ads and retweets of SMI accounts during the Batch 1 treatment period under four transformations:",
    "the inverse hyperbolic sine, log(y+1), an indicator for any retweet, and the Chen-Roth transformation, which uses log(y) for positive outcomes and assigns zero outcomes the negative of the minimum positive value in the estimation sample.",
    "Panel A uses the extensive-margin SMI specification: Batch 1 users in the current percentile-screen sample with more than zero baseline posts and exactly one initially-followed SMI; the coefficient is the effect of that initially-followed SMI being assigned to treatment.",
    "Panel B uses the intensive-margin SMI specification: Batch 1 users in the current percentile-screen sample with more than zero baseline posts and fewer than nine initially-followed SMIs; observations are weighted by the inverse number of initially-followed SMIs and the coefficient is the marginal effect of one additional treated initially-followed SMI.",
    "Panel C uses the ads specification on the same intensive-margin follower-count sample, with the coefficient on assignment to receive the paid-for ads.",
    "Within each panel, Full sample reports the corresponding full analysis sample and Strong follower sample restricts to users who followed at least one strong SMI at baseline.",
    "The SMI specifications include the interaction controls generated by total initially-followed SMIs and use country and batch fixed effects, with total-influencer fixed effects in the intensive specification; their standard errors are permutation-based standard deviations read from the Batch 1 first-stage estimate files.",
    "The ads specification includes stratification-block fixed effects and heteroskedasticity-robust standard errors.",
    "Control-group means are computed among users with no ads assignment and no treated initially-followed SMI for Panels A and B, and among users not assigned to ads for Panel C.",
    "R2 and observations are computed from the corresponding original fixed-effects regressions.",
    "Significance stars: * p<0.10, ** p<0.05, *** p<0.01."
  )

  lines <- c(
    "\\begin{table}[!p]",
    "\\centering",
    "\\caption{First-stage effects on ad retweets and SMI retweets, Batch 1}",
    "\\label{tab:first_stage_b1_full_strong_combined}",
    "\\begingroup",
    "\\tiny",
    "\\renewcommand{\\arraystretch}{0.86}",
    "\\begin{adjustbox}{width=\\textwidth}",
    "\\begin{tabular}{lcccccccc}",
    "\\toprule",
    " & \\multicolumn{2}{c}{IHS (arcsinh)} & \\multicolumn{2}{c}{log(y+1)} & \\multicolumn{2}{c}{Dummy (y>0)} & \\multicolumn{2}{c}{Chen-Roth} \\\\",
    " & Ads & SMI & Ads & SMI & Ads & SMI & Ads & SMI \\\\",
    "\\midrule",
    spec_lines,
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{adjustbox}",
    paste0("\\floatfoot{\\textit{Notes:} ", notes, "}"),
    "\\endgroup",
    "\\end{table}"
  )

  paste(lines, collapse = "\n")
}

write_combined_outputs <- function(extensive_df, intensive_df, ads_df) {
  combined_df <- bind_rows(
    extensive_df |> mutate(specification = "Extensive-margin SMI treatment", .after = panel),
    intensive_df |> mutate(specification = "Intensive-margin SMI treatment", .after = panel),
    ads_df |> mutate(specification = "Ads treatment", .after = panel)
  )

  write_xlsx(
    combined_df,
    file.path(estimates_dir, "first_stage_b1_full_strong_combined.xlsx")
  )

  writeLines(
    build_combined_table(extensive_df, intensive_df, ads_df),
    file.path(tables_dir, "first_stage_b1_full_strong_combined.tex")
  )
}

build_smi_panel_df <- function(sample_kind) {
  map_dfr(panel_specs, function(spec) {
    compute_smi_stats(sample_kind, spec$strong_only) |>
      mutate(panel = spec$panel, .before = 1)
  })
}

build_ads_panel_df <- function() {
  map_dfr(panel_specs, function(spec) {
    compute_ads_stats(spec$strong_only) |>
      mutate(panel = spec$panel, .before = 1)
  })
}

message("Building Batch 1 extensive first-stage panel table")
extensive_df <- build_smi_panel_df("extensive")
write_panel_outputs(
  df = extensive_df,
  file_stub = "first_stage_extensive_b1_full_strong_panels",
  table_title = "Average effect of one initially-followed SMI being assigned to treatment on number of ad retweets and SMI retweets, Batch 1",
  table_label = "tab:first_stage_extensive_b1_full_strong_panels",
  treatment_label = "Treated SMI",
  notes = paste(
    "Panel A reports the full extensive-margin sample and Panel B restricts to the strong-follower sample.",
    "Standard errors are permutation-based and are read from the existing Batch 1 first-stage estimate files.",
    "R2 and observations are computed from the corresponding original fixed-effects regressions."
  )
)

message("Building Batch 1 intensive first-stage panel table")
intensive_df <- build_smi_panel_df("intensive")
write_panel_outputs(
  df = intensive_df,
  file_stub = "first_stage_intensive_b1_full_strong_panels",
  table_title = "Sample-weighted average marginal effect of an additional initially-followed SMI being assigned to treatment on number of ad retweets and SMI retweets, Batch 1",
  table_label = "tab:first_stage_intensive_b1_full_strong_panels",
  treatment_label = "Additional treated SMI",
  notes = paste(
    "Panel A reports the full intensive-margin sample and Panel B restricts to the strong-follower sample.",
    "Standard errors are permutation-based and are read from the existing Batch 1 first-stage estimate files.",
    "R2 and observations are computed from the corresponding original weighted fixed-effects regressions."
  )
)

message("Building Batch 1 ads-specification first-stage panel table")
ads_df <- build_ads_panel_df()
write_panel_outputs(
  df = ads_df,
  file_stub = "first_stage_ads_b1_full_strong_panels",
  table_title = "Average effect of ads treatment on number of ad retweets and SMI retweets, Batch 1",
  table_label = "tab:first_stage_ads_b1_full_strong_panels",
  treatment_label = "Ads treatment",
  notes = paste(
    "Panel A reports the full ads/intensive-margin sample and Panel B restricts to users with at least one strong followed SMI.",
    "The ads specification estimates ads treatment with stratification-block fixed effects.",
    "Standard errors are heteroskedasticity-robust."
  )
)

message("Building combined Batch 1 first-stage table")
write_combined_outputs(extensive_df, intensive_df, ads_df)

message("Done: Batch 1 first-stage panel tables")
