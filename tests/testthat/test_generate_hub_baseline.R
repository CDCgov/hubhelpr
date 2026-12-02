baseline_reference_date <- as.Date("2026-04-18")
baseline_n_quantiles <- 23L

local_covid_hub <- function(
  source_hub = example_cfa_hub,
  env = parent.frame()
) {
  hub_path <- fs::path(withr::local_tempdir(.local_envir = env), "covidhub")
  fs::dir_copy(source_hub, hub_path)
  return(hub_path)
}

baseline_output_path <- function(
  hub_path,
  reference_date = baseline_reference_date,
  output_format = "csv"
) {
  fs::path(
    hub_path,
    "model-output",
    "CovidHub-baseline",
    glue::glue("{reference_date}-CovidHub-baseline"),
    ext = output_format
  )
}

make_baseline_forecasts <- function(
  source_hub = example_cfa_hub,
  reference_date = baseline_reference_date,
  ...
) {
  hub_path <- fs::path(withr::local_tempdir(), "covidhub")
  fs::dir_copy(source_hub, hub_path)

  generate_hub_baseline(
    hub_path,
    reference_date,
    "covid",
    output_format = "csv",
    ...
  )
  forecasttools::read_tabular(baseline_output_path(hub_path, reference_date))
}

baseline_forecasts <- make_baseline_forecasts()

test_that("baseline forecasts have the correct reference and target dates", {
  expect_all_equal(
    as.Date(baseline_forecasts$reference_date),
    baseline_reference_date
  )
  expect_setequal(baseline_forecasts$horizon, -1:3)
  expect_equal(
    as.Date(baseline_forecasts$target_end_date),
    baseline_reference_date + 7L * baseline_forecasts$horizon
  )
})

test_that("all baseline forecasts are finite", {
  expect_all_true(is.finite(baseline_forecasts$value))
})

test_that("baseline hindcasts repeat one value across every quantile", {
  checks <- baseline_forecasts |>
    dplyr::filter(horizon == -1L) |>
    dplyr::group_by(location, target) |>
    dplyr::summarise(
      quantile_count = dplyr::n_distinct(output_type_id),
      value_count = dplyr::n_distinct(value),
      .groups = "drop"
    )

  expect_all_equal(checks$quantile_count, baseline_n_quantiles)
  expect_all_equal(checks$value_count, 1L)
})

test_that("baseline quantiles are nondecreasing", {
  ordered <- baseline_forecasts |>
    dplyr::mutate(quantile_level = as.numeric(output_type_id))
  expect_false(anyNA(ordered$quantile_level))

  checks <- ordered |>
    dplyr::group_by(
      reference_date,
      location,
      target,
      horizon,
      target_end_date
    ) |>
    dplyr::arrange(quantile_level, .by_group = TRUE) |>
    dplyr::summarise(
      multiple_quantiles = dplyr::n_distinct(quantile_level) > 1L,
      nondecreasing = all(diff(value) >= 0),
      .groups = "drop"
    )

  expect_all_true(checks$multiple_quantiles)
  expect_all_true(checks$nondecreasing)
})

test_that("baseline covers the expected locations and rows", {
  expected_n_locations <- c(
    "wk inc covid hosp" = 53L,
    "wk inc covid prop ed visits" = 51L
  )

  counts <- baseline_forecasts |>
    dplyr::group_by(target) |>
    dplyr::summarise(
      n_locations = dplyr::n_distinct(location),
      n_rows = dplyr::n(),
      .groups = "drop"
    )

  expect_setequal(counts$target, names(expected_n_locations))
  expected <- unname(expected_n_locations[counts$target])

  tasks <- get_hub_tasks(example_cfa_hub)
  n_horizons <- dplyr::n_distinct(tasks$horizon)

  expect_equal(counts$n_locations, expected)
  expect_equal(counts$n_rows, expected * n_horizons * baseline_n_quantiles)
  expect_equal(
    nrow(baseline_forecasts),
    sum(expected_n_locations) * n_horizons * baseline_n_quantiles
  )
})

test_that("generate_hub_baseline() abides by the targets argument", {
  one_target <- "wk inc covid hosp"
  forecasts <- make_baseline_forecasts(targets = one_target)

  expect_setequal(forecasts$target, one_target)
})

test_that("generate_hub_baseline() errors on an unsupported target", {
  hub_path <- local_covid_hub()

  expect_error(
    generate_hub_baseline(
      hub_path,
      baseline_reference_date,
      "covid",
      targets = "wk inc covid nonsense",
      output_format = "csv"
    ),
    "Requested targets not found"
  )
  expect_false(fs::file_exists(baseline_output_path(hub_path)))
})

local_hub_with_baseline <- function(env = parent.frame()) {
  hub_path <- local_covid_hub(env = env)
  output_path <- baseline_output_path(hub_path)

  fs::dir_create(fs::path_dir(output_path))
  forecasttools::write_tabular(head(baseline_forecasts, 5), output_path)

  return(hub_path)
}

test_that("generate_hub_baseline() errors when the baseline already exists", {
  hub_path <- local_hub_with_baseline()
  output_path <- baseline_output_path(hub_path)
  mtime_before <- fs::file_info(output_path)$modification_time

  expect_error(
    generate_hub_baseline(
      hub_path,
      baseline_reference_date,
      "covid",
      output_format = "csv"
    ),
    "already exists"
  )
  expect_identical(
    fs::file_info(output_path)$modification_time,
    mtime_before
  )
})

test_that("generate_hub_baseline() overwrites an existing baseline on request", {
  hub_path <- local_hub_with_baseline()
  output_path <- baseline_output_path(hub_path)
  expect_identical(nrow(forecasttools::read_tabular(output_path)), 5L)

  generate_hub_baseline(
    hub_path,
    baseline_reference_date,
    "covid",
    output_format = "csv",
    overwrite_existing = TRUE
  )

  # seed derived from the ref. date; regenerating for same date reproduces
  # shared forecasts
  expect_equal(
    forecasttools::read_tabular(output_path),
    baseline_forecasts
  )
})
