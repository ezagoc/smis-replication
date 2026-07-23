# FinalTests Results Replication

This folder contains the copied `FinalTests` results scripts for the replication repo.

## Path convention

These scripts now assume the replication-repo layout:

- code: `code/02-analysis` with `analysis`, `graphs`, and `pre-process` subfolders
- shared R utilities: `src/utils`
- analysis data: `data/04-analysis`
- additional first-stage inputs: `data/others`
- outputs: `results`

All paths were updated by changing literals only. The code structure and run logic were left unchanged.

## Recommended run order

Main extensive and intensive results:

1. `analysis/extensive_fes_batches_500.R`
2. `analysis/extensive_fes_batches_500_strong.R`
3. `analysis/extensive_linear_90p_p5.R`
4. `analysis/extensive_linear_90p_p5_strong.R`
5. `analysis/intensive_baseline_weighted_batches_500.R`
6. `analysis/intensive_baseline_weighted_batches_500_strong.R`
7. `analysis/intensive_linear_95p_weighted_batches_500.R`
8. `analysis/intensive_linear_95p_weighted_batches_500_strong.R`

First-stage wrappers:

1. `analysis/first_stage_extensive_all_transforms.R`
2. `analysis/first_stage_extensive_all_transforms_strong.R`
3. `analysis/first_stage_intensive_all_transforms.R`
4. `analysis/first_stage_intensive_all_transforms_strong.R`
5. `analysis/first_stage_extensive_all_transforms_tables.R`
6. `analysis/first_stage_extensive_all_transforms_strong_tables.R`
7. `analysis/first_stage_intensive_all_transforms_tables.R`
8. `analysis/first_stage_intensive_all_transforms_strong_tables.R`
9. `analysis/first_stage_batch1_panel_tables.R`

`first_stage_batch1_panel_tables.R` builds the combined Batch 1 first-stage tables with Panel A for the full sample and Panel B for the strong-follower sample. It writes extensive, intensive, and ads-specification panel tables to `results/first_stage_batch1_panel_tables/tables/`, and includes control-group means, R2, and observations.

Combined attrition / restriction-balance / first-stage helper:

1. `analysis/run_attrition_balance_first_stage_tables.R`

This helper reruns the attrition and sample-restriction balance tables, including the strong-follower versions, then rebuilds all four first-stage estimate/table families and the combined Batch 1 full/strong panel tables. It is Rscript-friendly and sources the shared first-stage runners directly so it does not depend on the smaller RStudio wrapper scripts.

Sample-restriction balance only:

1. `attrition/run_sample_restriction_balance_tables.R`

This helper reruns only `attrition/04-sample_restriction_balance.R`, which rebuilds the current sample-restriction balance tables and their strong-follower versions.

Saved-results rebuild:

1. `graphs/plot_saved_results_only.R`

Aggregate appendix results:

1. `pre-process/aggregate_batches.R`
2. `pre-process/aggregate_batches_intensive.R`
3. `analysis/run_all_aggregate_batches.R`
4. `analysis/export_aggregate_control_stats.R`
5. `graphs/plot_aggregate_results_mock_style.R`

Chen-Roth aggregate appendix refresh:

1. `analysis/run_aggregate_chen_roth_appendix_refresh.R`

The Chen-Roth helper reruns only the aggregate appendix robustness results. It covers the extensive, extensive strong-follower, intensive, and ads intensive aggregate specifications. It does not rerun stage-by-stage, baseline, balance, or attrition analyses.

Pre-processing helpers:

- `pre-process/aggregate_batches.R`
- `pre-process/aggregate_batches_intensive.R`
- `pre-process/inspect_stage1_2_varnames.R`

Legacy scripts retained in this folder:

- `extensive_noblockfes_b1b2.R`
- `extensive_noblockfes_b1b2 (Copia en conflicto de Eduardo Zago 2026-05-04).R`
- `intensive_baseline.R`
- `intensive_linear_95p.R`

## Current readiness check

The checked path dependencies for the main results families are now present in the replication repo, including:

- `data/04-analysis/KE/baseline/baseline_divided_b1b2.parquet`
- `data/04-analysis/KE/baseline/baseline_english_divided_b1b2.parquet`
- `data/04-analysis/joint/BlocksIntensive/original/intensive_fe.parquet`
- `data/others/RTs_counts_smi.parquet`
- `data/others/RTs_counts_ads.parquet`

So the folder now looks aligned from a path and file-presence perspective for both the modern script families and the retained legacy scripts.

Attrition note: the aggregate builders and the Chen-Roth appendix refresh do not require attrition. Some older baseline scripts still read `data/04-analysis/attrition.parquet`; in the current repo snapshot only `data/others/attrition.parquet` is present, so those older scripts need either that file copied to `data/04-analysis/` or a separate path patch before they are rerun.

## Chen-Roth aggregate appendix

The Chen-Roth aggregate robustness uses `-min(y[y > 0])` for zero outcomes and `log(y)` for positive outcomes. The transformation is implemented in `analysis/supplemental_outcome_helpers.R` and is applied after the relevant aggregate sample/batch is loaded, so the minimum positive value is computed within the active outcome vector.

Generated estimate folders:

- `results/extensive_aggregate_batches_chen_roth`
- `results/extensive_aggregate_batches_strong_chen_roth`
- `results/intensive_aggregate_batches_chen_roth`
- `results/ads_intensive_aggregate_chen_roth`

Generated mock-style appendix figure folders:

- `results/replots/mock_style_aggregates/extensive_aggregate_batches_chen_roth`
- `results/replots/mock_style_aggregates/extensive_aggregate_batches_strong_chen_roth`
- `results/replots/mock_style_aggregates/intensive_aggregate_batches_chen_roth`
- `results/replots/mock_style_aggregates/ads_intensive_aggregate_chen_roth`

The appendix includes the Batch 1 Chen-Roth aggregate figures in `overleaf/v1_paper/appendix_figures.tex`. The scripts also generate Batch 2 and pooled both-batch PDFs for completeness.

## Notes

- The permutation scripts point to `data/04-analysis/joint/small_ties_b1b2/`.
- The first-stage scripts read `RTs_counts_smi.parquet` and `RTs_counts_ads.parquet` from `data/others/`.
- Existing outputs are expected under `results/` with the same subfolder structure already copied into the repo.
- The Chen-Roth helper prints timestamped progress messages before each major script so it is clear which step is running.
