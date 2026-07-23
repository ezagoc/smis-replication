# Agent Handoff: Results Section

## Scope

This handoff covers only the `FinalTests` results scripts copied into `code/02-analysis` of the replication repo and organized into `analysis`, `graphs`, and `pre-process` subfolders.

## What was changed

- Repointed shared utility imports from `../../../../src/utils/` to `../../src/utils/`.
- Repointed analysis data reads into the repo-local `../../data/04-analysis/` tree.
- Repointed first-stage extra inputs from `../../../../data/06-other/` to `../../data/others/`.
- Repointed modern output roots from `results` to `../../results`.
- Repointed permutation draws from `small_ties_b1b2p` to `small_ties_b1b2`.
- Repointed first-stage retweet counts to `../../data/others/RTs_counts_smi.parquet` and `../../data/others/RTs_counts_ads.parquet`.
- Added folder documentation in `code/02-analysis/README.md`.
- Added repo-root `.gitignore` to ignore all data.
- Added aggregate-only Chen-Roth appendix robustness results. These use `-min(y[y > 0])` when `y == 0` and `log(y)` when `y > 0`, replacing the usual `log(y + 1)` transformation only for the aggregate appendix specifications.
- Removed the attrition dependency from `pre-process/aggregate_batches.R`; the aggregate builders now carry only the treatment/sample variables needed for aggregate outcomes.
- Added timestamped progress logging to `analysis/run_aggregate_chen_roth_appendix_refresh.R` so long runs show which major step is active.
- Added the Chen-Roth Batch 1 aggregate appendix figures to `overleaf/v1_paper/appendix_figures.tex`.

## Files updated

Main path updates were applied across the `.R` files in `code/02-analysis/analysis`, with plotting scripts now in `code/02-analysis/graphs` and aggregation builders in `code/02-analysis/pre-process`, especially:

- `extensive_fes_batches_500.R`
- `extensive_fes_batches_500_strong.R`
- `extensive_linear_90p_p5.R`
- `extensive_linear_90p_p5_strong.R`
- `first_stage_all_transforms_runner.R`
- `first_stage_all_transforms_tables_runner.R`
- `intensive_baseline_weighted_batches_500.R`
- `intensive_baseline_weighted_batches_500_strong.R`
- `intensive_linear_95p_weighted_batches_500.R`
- `intensive_linear_95p_weighted_batches_500_strong.R`
- `graphs/plot_saved_results_only.R`

Chen-Roth aggregate appendix additions:

- `analysis/supplemental_outcome_helpers.R`
- `analysis/extensive_aggregate_batches_chen_roth.R`
- `analysis/extensive_aggregate_batches_strong_chen_roth.R`
- `analysis/intensive_aggregate_batches_chen_roth.R`
- `analysis/ads_intensive_aggregate_batches_chen_roth.R`
- `analysis/run_aggregate_chen_roth_appendix_refresh.R`
- `analysis/run_all_aggregate_batches.R`
- `analysis/export_aggregate_control_stats.R`
- `graphs/plot_aggregate_results_mock_style.R`
- `pre-process/aggregate_batches.R`
- `overleaf/v1_paper/appendix_figures.tex`

Legacy scripts were also repointed at the root level:

- `extensive_noblockfes_b1b2.R`
- `extensive_noblockfes_b1b2 (Copia en conflicto de Eduardo Zago 2026-05-04).R`
- `intensive_baseline.R`
- `intensive_linear_95p.R`

## Current status

The checked path dependencies that had been missing earlier are present for the aggregate and first-stage paths, including:

- `data/04-analysis/KE/baseline/baseline_divided_b1b2.parquet`
- `data/04-analysis/KE/baseline/baseline_english_divided_b1b2.parquet`
- `data/04-analysis/joint/BlocksIntensive/original/intensive_fe.parquet`
- `data/others/RTs_counts_smi.parquet`
- `data/others/RTs_counts_ads.parquet`

Attrition is intentionally not part of the aggregate Chen-Roth workflow. In this repo snapshot `data/04-analysis/attrition.parquet` is absent and `data/others/attrition.parquet` exists. The aggregate scripts do not need it, but older baseline scripts that still read `data/04-analysis/attrition.parquet` need a file copy or a targeted path patch before rerunning.

Chen-Roth aggregate outputs currently present:

- `results/extensive_aggregate_batches_chen_roth`: complete b1, b2, and both estimates/original/permutation files.
- `results/extensive_aggregate_batches_strong_chen_roth`: complete b1, b2, and both estimates/original/permutation files.
- `results/intensive_aggregate_batches_chen_roth`: complete b1, b2, and both estimates/original/permutation files.
- `results/ads_intensive_aggregate_chen_roth`: complete b1, b2, and both estimates/plot files.
- `results/replots/mock_style_aggregates/*_chen_roth`: complete b1, b2, and both PDFs for all four Chen-Roth aggregate families.
- `results/aggregate_reference_stats/aggregate_control_stats.xlsx`: refreshed with Chen-Roth aggregate sample variants.

## Suggested next step

For appendix-only refreshes, run `analysis/run_aggregate_chen_roth_appendix_refresh.R` from `code/02-analysis/analysis`. It runs the four Chen-Roth aggregate families, refreshes aggregate control statistics, and rebuilds the mock-style aggregate plots. Use the legacy scripts only if they are still needed for the replication package.


