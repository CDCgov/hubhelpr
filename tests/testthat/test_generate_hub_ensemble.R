test_that("generate_hub_ensemble() errors when the ensemble already exists", {
  hub_path <- fs::path(withr::local_tempdir(), "covidhub")
  fs::dir_copy(example_cfa_hub, hub_path)

  existing_path <- fs::path(
    hub_path,
    "model-output",
    "CovidHub-ensemble",
    "2026-04-18-CovidHub-ensemble.parquet"
  )
  expect_true(fs::file_exists(existing_path))
  mtime_before <- fs::file_info(existing_path)$modification_time

  expect_error(
    generate_hub_ensemble(
      hub_path,
      "2026-04-18",
      "covid",
      output_format = "parquet"
    ),
    "already exists"
  )
  expect_identical(fs::file_info(existing_path)$modification_time, mtime_before)
})

test_that("generate_hub_ensemble() overwrites an existing ensemble on request", {
  hub_path <- fs::path(withr::local_tempdir(), "covidhub")
  fs::dir_copy(example_cfa_hub, hub_path)

  output_path <- fs::path(
    hub_path,
    "model-output",
    "CovidHub-ensemble",
    "2026-04-18-CovidHub-ensemble.parquet"
  )

  fs::file_delete(output_path)
  generate_hub_ensemble(
    hub_path,
    "2026-04-18",
    "covid",
    output_format = "parquet"
  )
  expected_ensemble <- forecasttools::read_tabular(output_path)

  # drop rows, so file left in place is distinguishable
  # from a file actually is rewritten
  forecasttools::write_tabular(
    head(expected_ensemble, 5),
    output_path
  )
  expect_identical(nrow(forecasttools::read_tabular(output_path)), 5L)

  generate_hub_ensemble(
    hub_path,
    "2026-04-18",
    "covid",
    output_format = "parquet",
    overwrite_existing = TRUE
  )

  expect_identical(
    forecasttools::read_tabular(output_path),
    expected_ensemble
  )
})

ensemble_reference_date <- as.Date("2026-04-18")

make_ensemble_forecasts <- function(
  source_hub = example_cfa_hub,
  reference_date = ensemble_reference_date,
  env = parent.frame()
) {
  hub_path <- fs::path(withr::local_tempdir(.local_envir = env), "covidhub")
  fs::dir_copy(source_hub, hub_path)

  output_path <- fs::path(
    hub_path,
    "model-output",
    "CovidHub-ensemble",
    glue::glue("{reference_date}-CovidHub-ensemble.parquet")
  )
  if (fs::file_exists(output_path)) {
    fs::file_delete(output_path)
  }

  generate_hub_ensemble(
    hub_path,
    reference_date,
    "covid",
    output_format = "parquet"
  )

  expect_true(fs::file_exists(output_path))
  forecasttools::read_tabular(output_path)
}

test_that("ensemble forecasts are finite", {
  forecasts <- make_ensemble_forecasts()

  expect_gt(nrow(forecasts), 0L)
  expect_all_true(is.finite(forecasts$value))
})

test_that("ensemble forecasts are correctly dated", {
  forecasts <- make_ensemble_forecasts()

  expect_all_equal(
    as.Date(forecasts$reference_date),
    ensemble_reference_date
  )
  expect_equal(
    as.Date(forecasts$target_end_date),
    ensemble_reference_date + 7L * forecasts$horizon
  )
})

test_that("ensemble quantiles are nondecreasing", {
  forecasts <- make_ensemble_forecasts()

  quantiles <- forecasts |>
    dplyr::mutate(
      quantile_level = as.numeric(as.character(output_type_id))
    )
  expect_false(anyNA(quantiles$quantile_level))

  checks <- quantiles |>
    dplyr::group_by(location, target, horizon, target_end_date) |>
    dplyr::arrange(quantile_level, .by_group = TRUE) |>
    dplyr::summarise(
      multiple_quantiles = dplyr::n_distinct(quantile_level) > 1L,
      nondecreasing = all(diff(value) >= 0),
      .groups = "drop"
    )

  expect_all_true(checks$multiple_quantiles)
  expect_all_true(checks$nondecreasing)
})

test_that("ensemble covers the expected locations and targets", {
  forecasts <- make_ensemble_forecasts()

  expected_n_locations <- c(
    "wk inc covid hosp" = 52L,
    "wk inc covid prop ed visits" = 46L
  )

  counts <- forecasts |>
    dplyr::group_by(target) |>
    dplyr::summarise(
      n_locations = dplyr::n_distinct(location),
      .groups = "drop"
    )

  expect_setequal(counts$target, names(expected_n_locations))
  expect_equal(
    counts$n_locations,
    unname(expected_n_locations[counts$target])
  )

  quantile_counts <- forecasts |>
    dplyr::count(location, target, horizon, name = "n_quantiles")

  expect_all_equal(quantile_counts$n_quantiles, 23L)
})

empty_frame <- function(cols) {
  stats::setNames(
    lapply(cols, \(x) character()),
    cols
  ) |>
    tibble::as_tibble()
}

std_forecast_cols <- names(forecasttools::cdc_hub_std_colnames)
std_model_cols <- c("model_id", "designated", "target")

test_that("ensemble_by_target() requires the model metadata columns", {
  for (missing_col in std_model_cols) {
    expect_error(
      ensemble_by_target(
        weekly_models = empty_frame(setdiff(std_model_cols, missing_col)),
        weekly_forecasts = empty_frame(std_forecast_cols),
        target_name = "wk inc covid hosp",
        ensemble_model_id = "CovidHub-ensemble"
      ),
      "weekly_models columns"
    )
  }
})

test_that("ensemble_by_target() requires exactly the hub forecast columns", {
  for (missing_col in std_forecast_cols) {
    expect_error(
      ensemble_by_target(
        weekly_models = empty_frame(std_model_cols),
        weekly_forecasts = empty_frame(setdiff(std_forecast_cols, missing_col)),
        target_name = "wk inc covid hosp",
        ensemble_model_id = "CovidHub-ensemble"
      ),
      "weekly_forecasts columns"
    )
  }

  expect_error(
    ensemble_by_target(
      weekly_models = empty_frame(std_model_cols),
      weekly_forecasts = empty_frame(c(std_forecast_cols, "unexpected")),
      target_name = "wk inc covid hosp",
      ensemble_model_id = "CovidHub-ensemble"
    ),
    "weekly_forecasts columns"
  )
})

test_that("ensemble_by_target() rejects non-quantile output types", {
  expect_error(
    ensemble_by_target(
      weekly_models = empty_frame(std_model_cols),
      weekly_forecasts = empty_frame(std_forecast_cols),
      target_name = "wk inc covid hosp",
      ensemble_model_id = "CovidHub-ensemble",
      ensemble_output_type = "mean"
    ),
    "quantile"
  )
})
