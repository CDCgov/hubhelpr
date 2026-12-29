# hubhelpr 0.5.0

## Reports

- The webtext now has 80% prediction intervals rather than 95%. The ED visits paragraph is split into two sentences, following the new template; the hospital admissions paragraph gains the same `(median; 80% PI: L-U)` label. "What does the figure show?" becomes "What does the timeseries show?".
- `*_map_data.csv` gains four columns: `quantile_0.10`, `quantile_0.90` and their `_rounded` versions.
- `compute_change_direction()` (internal) now returns "increase to", "decrease to" and "remain at" instead of "an increase", "a decrease" and "a similar level".

## Hubs & Infrastructure

- `scripts/get_hub_contributor_emails.R` now restricts the contributor list to a submission retrieval window, so submitters with no recent submissions are filtered out of the generated hub email list.

# hubhelpr 0.4.0

## Breaking Changes

- `get_hubverse_format_nssp_data()` no longer accepts `base_hub_path`, so please remove it from the calls.
- `get_hubverse_format_nhsn_data()` and `get_hubverse_format_nssp_data()` now require `as_of` to be a single, non-missing `Date` object. Defaults to today's date (convert character dates with `as.Date()` before calling these).
- `generate_hub_baseline()` now errors when a baseline file for `reference_date` is present in the hub (instead of silently overwriting it). A new `overwrite_existing` argument (akin to the one in `generate_hub_ensemble()`), defaulting to `FALSE`, maintains status-quo behavior when `TRUE`.

## New Features

- `update_hub_target_data()` got `end_date_nhsn` and `end_date_nssp` arguments (`start_date_nhsn` and `start_date_nssp` already present). All of these are passed to `get_hubverse_format_*_data()` and are inputs in the `update-target-data` composite action, which provides the action with a way to handle date-range trimming (e.g.: NA-valued NSSP weeks that predate the addition of RSV).
- A missing date bound now means "no bound". `get_hubverse_format_nhsn_data()` and `get_hubverse_format_nssp_data()` normalise an `NA` `start_date` or `end_date` to `NULL` before querying, so the composite action can actually pass `as.Date("")` for an unset input. A non-`Date` or multi-element bound still errors.

## Hubs & Infrastructure

- The `update-target-data` composite action now documents its duplicate-run behaviour the same way `generate-baseline` and `generate-ensemble` do. All three already guard on `overwrite_existing`, which defaults to `FALSE` and fails the run rather than opening a duplicate pull request.

## Behaviour Changes

- `generate_hub_baseline()` now trains the baseline model on the 52 most recent weeks of data per location rather than the full available history, via an `n_training` argument passed through to `make_baseline_forecast()` and on to `epipredict::cdc_baseline_args_list()` (default here is `Inf`). This applies to both diseases (`"covid"` and `"rsv"`) and to every target. Set `n_training = Inf` to restore the previous behaviour.

## Performance

- `get_hub_supported_targets()` now reads target names from `tasks.json` instead of expanding the full model output grid for every round, making it roughly 500-1000x faster depending on the hub (on `covid19-forecast-hub`, 8.3s to 0.008s). It returns the same targets as before. This matters because it is called by `generate_hub_baseline()`, `generate_hub_ensemble()`, `write_webtext()`, the model designation functions, and the location exclusion functions.
- `get_hub_tasks()` now reads the hub config with `hubUtils::read_config()` rather than via `hubData::connect_hub()`..

# hubhelpr 0.3.0

## Behaviour Changes

- `write_viz_target_data()` now drops rows where observations are missing (rather than add them as NA), via a `drop_missing_observations` argument defaulting to `TRUE`. Previously, nothing in the visualization path filtered missing values, so upstream nulls were written into the `weekly-summaries` observed data files. Only observed data files are affected; the forecast, map, and webtext outputs are unchanged. One can set the argument to `FALSE` to restore the previous behaviour.
- N.B.: `drop_leading_missing_observations()`, which is used when building hub target data, is unrelated; this trims only the missing weeks before a location's first real observation, so trailing and interior gaps reached the observed data files untouched.

# hubhelpr 0.2.0

## Breaking Changes

- Removed the `nssp_update_local` argument from `update_hub_target_data()` and `get_hubverse_format_nssp_data()` and the matching input from the `update-target-data` composite action. NSSP emergency department visit data is now always pulled from the `data.cdc.gov` endpoint. The hub-hosted `auxiliary-data/nssp-raw-data/latest.parquet` that this argument read was removed from both hubs on 2026-10-12. Callers passing `nssp_update_local` now error on an unused argument. Those passing `FALSE`, including both hubs' `update-target-data.yaml`, get unchanged behaviour.
- `write_viz_target_data(use_hub_data = FALSE)` previously read NSSP data from that same local file. It now pulls from `data.cdc.gov`.

# hubhelpr 0.1.0

This is the first release of `hubhelpr`.

Until now, any callers of `hubhelpr` had it installed from the default branch (`main`), so any merge in that branch changed what they produced and there was no record of which version produced a given output. `setup-hubhelpr` gained a `version` input (via PR #276), and this release is the first reference a caller can pin to.
