hubverse_ts_req_cols <- c(
  "target_end_date",
  "observation",
  "location",
  "as_of",
  "target"
)

#' Merge new target time-series data with existing data.
#'
#' Combines new data with existing data, handling conflicts.
#' Key columns are target_end_date, location, as_of, and target.
#'
#' @param existing_data Data frame of existing time-series
#' data, or NULL if no existing data.
#' @param new_data Data frame of new time-series data to
#' merge.
#' @param overwrite_existing Logical. If TRUE, overwrite
#' existing rows that share key columns with new data.
#' If FALSE (default), error if any conflicts are found.
#'
#' @return Data frame with merged data.
#' @noRd
merge_target_data <- function(
  existing_data,
  new_data,
  overwrite_existing = FALSE
) {
  td_key_cols <- c("target_end_date", "location", "as_of", "target")

  if (!is.null(existing_data)) {
    deconflicted_existing_data <- dplyr::anti_join(
      existing_data,
      new_data,
      by = td_key_cols
    )

    n_rows_to_overwrite <- nrow(existing_data) -
      nrow(deconflicted_existing_data)

    if (n_rows_to_overwrite != 0 && !overwrite_existing) {
      cli::cli_abort(
        c(
          "New data would overwrite {n_rows_to_overwrite} row{?s} of existing data.",
          "i" = "Use {.arg overwrite_existing = TRUE} to overwrite."
        )
      )
    }

    data <- dplyr::bind_rows(deconflicted_existing_data, new_data)
  } else {
    data <- new_data
  }

  if (anyDuplicated(data)) {
    cli::cli_abort(
      "Duplicate rows found. This should not occur. Check the integrity of the source data."
    )
  }

  return(data)
}

#' Format raw NHSN HRD data in the hubverse time-series
#' format.
#'
#' For data.cdc.gov pulls and archived NHSN HRD
#' snapshots so both produce identical target data
#' rows.
#'
#' @param raw_nhsn_data Data frame of NHSN HRD data
#' with columns `weekendingdate`, `jurisdiction`, and the
#' disease's admissions column (see
#' [get_nhsn_col_name()]).
#' @param disease Disease name ("covid", "rsv", or
#' "flu").
#' @param as_of As-of date to record for the rows.
#' @return Data frame with columns `target_end_date`,
#' `observation`, `location`, `as_of`, and `target`.
#' @noRd
format_nhsn_data_as_hubverse <- function(raw_nhsn_data, disease, as_of) {
  checkmate::assert_choice(disease, choices = c("covid", "rsv", "flu"))
  nhsn_col_name <- get_nhsn_col_name(disease)

  return(
    raw_nhsn_data |>
      dplyr::mutate(
        target_end_date = lubridate::as_date(.data$weekendingdate),
        observation = as.numeric(.data[[nhsn_col_name]]),
        location = forecasttools::us_location_recode(
          .data$jurisdiction,
          "hrd",
          "code"
        ),
        as_of = !!as_of,
        target = glue::glue("wk inc {disease} hosp")
      ) |>
      dplyr::select(tidyselect::all_of(hubverse_ts_req_cols))
  )
}

#' Drop missing observations before each series' first
#' reported value.
#'
#' @param data Data frame of time series.
#' @param date_col Character, name of the date column.
#' Default "target_end_date".
#' @param value_col Character, name of the value column.
#' Default "observation".
#' @param .by Character vector, names of the columns
#' identifying a series. Default
#' `c("as_of", "location", "target")`.
#' @return `data` without leading missing values.
#' @noRd
drop_leading_missing_observations <- function(
  data,
  date_col = "target_end_date",
  value_col = "observation",
  .by = c("as_of", "location", "target")
) {
  return(
    data |>
      dplyr::arrange(.data[[date_col]]) |>
      dplyr::filter_out(
        dplyr::cumall(is.na(.data[[value_col]])),
        .by = tidyselect::all_of(.by)
      )
  )
}

#' Normalise an optional date bound and treat a missing
#' value as no bound.
#'
#' Callers that build a bound from user input can have 
#' an `NA` rather than `NULL` for "unset", since
#' `as.Date("")` is `NA`. The helper downstream drops a 
#' bound only when it is `NULL`, so an `NA` would be
#' added into the query as a literal string. `NA` must 
#' mean no bound", the same as `NULL`.
#'
#' @param x A single `Date`, `NA`, or `NULL`.
#' @param .var.name Name of `x` to report in the error.
#' @return `NULL` if `x` is `NULL` or `NA`, otherwise `x`.
#' Errors if `x` is anything other than a single `Date`.
#' @noRd
as_optional_date_bound <- function(x, .var.name = checkmate::vname(x)) {
  if (is.null(x) || (length(x) == 1L && is.na(x))) {
    return(NULL)
  }
  checkmate::assert_date(x, len = 1, .var.name = .var.name)

  return(x)
}

#' Get and format NHSN data for a given disease.
#'
#' This function pulls the NHSN hospital admissions
#' data, formats and returns it in the hubverse format.
#' Missing observations before each location's first
#' reported week within the requested date range are
#' dropped.
#'
#' @param disease Disease name ("covid" or "rsv").
#' @param as_of As-of date of the data pull. Default is
#' the system date as determined by [lubridate::today()].
#' @param start_date First week-ending
#' date to include for the NHSN dataset. Default value
#' is NULL (no filtering).
#' @param end_date Last week-ending
#' date to include for the NHSN dataset. Default value
#' is NULL (no filtering).
#' @param date_col_name Character. Name for the date column
#' in the output. Default is "target_end_date".
#'
#' @return Data frame with formatted NHSN data.
#' @export
get_hubverse_format_nhsn_data <- function(
  disease,
  as_of = lubridate::today(),
  start_date = NULL,
  end_date = NULL,
  date_col_name = "target_end_date"
) {
  checkmate::assert_choice(disease, choices = c("covid", "rsv", "flu"))
  checkmate::assert_date(as_of, len = 1, any.missing = FALSE)
  start_date <- as_optional_date_bound(start_date)
  end_date <- as_optional_date_bound(end_date)
  hubverse_format_nhsn_data <- forecasttools::pull_data_cdc_gov_dataset(
    dataset = "nhsn_hrd_prelim",
    columns = get_nhsn_col_name(disease),
    start_date = start_date,
    end_date = end_date
  ) |>
    format_nhsn_data_as_hubverse(disease, as_of) |>
    drop_leading_missing_observations() |>
    dplyr::rename(!!date_col_name := "target_end_date")

  return(hubverse_format_nhsn_data)
}

#' Get and format NSSP data for a given disease.
#'
#' This function pulls, formats and returns NSSP emergency
#' department visit data in hubverse format.
#'
#' @param disease Disease name ("covid" or "rsv").
#' @param as_of As-of date of the data pull. Default is
#' the system date as determined by [lubridate::today()].
#' @param start_date First week-ending
#' date to include for the NSSP dataset. Default value
#' is NULL (no filtering).
#' @param end_date Last week-ending
#' date to include for the NSSP dataset. Default value
#' is NULL (no filtering).
#' @param date_col_name Character. Name for the date column
#' in the output. Default is "target_end_date".
#'
#' @return Data frame with formatted NSSP data.
#' @export
get_hubverse_format_nssp_data <- function(
  disease,
  as_of = lubridate::today(),
  start_date = NULL,
  end_date = NULL,
  date_col_name = "target_end_date"
) {
  checkmate::assert_choice(disease, choices = c("covid", "rsv", "flu"))
  checkmate::assert_date(as_of, len = 1, any.missing = FALSE)
  start_date <- as_optional_date_bound(start_date)
  end_date <- as_optional_date_bound(end_date)

  nssp_col_name <- get_nssp_col_name(disease)

  raw_nssp_data <- forecasttools::pull_data_cdc_gov_dataset(
    dataset = "nssp_prop_ed_visits",
    columns = c(nssp_col_name, "geography"),
    locations = "All",
    start_date = start_date,
    end_date = end_date
  )

  hubverse_format_nssp_data <- raw_nssp_data |>
    dplyr::mutate(
      target_end_date = lubridate::as_date(.data$week_end),
      observation = as.numeric(.data[[nssp_col_name]]) / 100,
      location = forecasttools::us_location_recode(
        .data$geography,
        "name",
        "code"
      ),
      as_of = !!as_of,
      target = glue::glue("wk inc {disease} prop ed visits")
    ) |>
    dplyr::select(tidyselect::all_of(hubverse_ts_req_cols)) |>
    dplyr::rename(!!date_col_name := "target_end_date") |>
    dplyr::arrange(.data[[date_col_name]], .data$location)

  return(hubverse_format_nssp_data)
}


#' Update hub target data.
#'
#' This function pulls, formats and saves NHSN and NSSP
#' data for use in the Hub. It combines both data sources
#' with any existing data and writes to the target-data directory.
#'
#' @param base_hub_path Path to the base hub directory.
#' @param disease Disease name ("covid" or "rsv").
#' @param as_of As-of date of the data pull. Default is
#' the system date as determined by [lubridate::today()].
#' @param start_date_nhsn Earliest week-ending
#' date to include in the NHSN (admissions) target dataset.
#' Default `NULL` (include all available data).
#' @param start_date_nssp Earliest week-ending date to
#' include in the NSSP (ED visit) target dataset.
#' Default `NULL` (include all available data).
#' @param end_date_nhsn Latest week-ending date to
#' include in the NHSN (admissions) target dataset.
#' Default `NULL` (include all available data).
#' @param end_date_nssp Latest week-ending date to
#' include in the NSSP (ED visit) target dataset.
#' Default `NULL` (include all available data).
#' @param excluded_locations NULL, character vector, or
#' named list of US state/territory abbreviations to
#' exclude. If a character vector, locations are excluded
#' across all targets. If a named list, names should be
#' target names (or "all" for global exclusions) mapping
#' to character vectors of abbreviations. Default: NULL
#' (no exclusions).
#' @param legacy_file Logical. Whether to write legacy
#' CSV output (default: FALSE).
#' @param overwrite_existing Logical. If TRUE, overwrite
#' existing rows that share key columns (target_end_date, location,
#' as_of, target) with the new data. If FALSE (default),
#' error if any conflicts are found.
#'
#' @return Writes `time-series.parquet` and optionally
#' legacy CSV target data files to the target-data
#' directory in the hub.
#' @export
update_hub_target_data <- function(
  base_hub_path,
  disease,
  as_of = lubridate::today(),
  start_date_nhsn = NULL,
  start_date_nssp = NULL,
  end_date_nhsn = NULL,
  end_date_nssp = NULL,
  excluded_locations = NULL,
  legacy_file = FALSE,
  overwrite_existing = FALSE
) {
  checkmate::assert_choice(disease, choices = c("covid", "rsv"))

  nhsn_data <- get_hubverse_format_nhsn_data(
    disease,
    as_of = as_of,
    start_date = start_date_nhsn,
    end_date = end_date_nhsn
  )

  assert_data_up_to_date(
    nhsn_data,
    location_col_name = "location",
    date_col_name = "target_end_date",
    expected_max_time_value = forecasttools::floor_mmwr_epiweek(as_of) -
      lubridate::days(1)
  )

  nssp_data <- get_hubverse_format_nssp_data(
    disease,
    as_of = as_of,
    start_date = start_date_nssp,
    end_date = end_date_nssp
  )

  assert_data_up_to_date(
    nssp_data,
    location_col_name = "location",
    date_col_name = "target_end_date",
    expected_max_time_value = forecasttools::floor_mmwr_epiweek(as_of) -
      lubridate::days(1)
  )

  output_dirpath <- fs::path(base_hub_path, "target-data")
  fs::dir_create(output_dirpath)

  output_file <- fs::path(output_dirpath, "time-series", ext = "parquet")

  combined_target_data <- dplyr::bind_rows(nhsn_data, nssp_data)

  filtered_target_data <- filter_to_expected_locations(
    combined_target_data,
    excluded_locations,
    base_hub_path
  )

  if (legacy_file) {
    legacy_file_name <- glue::glue(
      "{disease}-hospital-admissions.csv"
    )
    filtered_hosp_data <- filtered_target_data |>
      dplyr::filter(is_hosp_target(.data$target))
    filtered_hosp_data |>
      dplyr::mutate(
        state = forecasttools::us_location_recode(
          .data$location,
          "code",
          "abbr"
        )
      ) |>
      dplyr::rename(
        value = "observation"
      ) |>
      dplyr::arrange(.data$state) |>
      dplyr::select("state", "target_end_date", "value", "location") |>
      forecasttools::write_tabular(
        fs::path(output_dirpath, legacy_file_name)
      )
  }

  if (fs::file_exists(output_file)) {
    existing_target_data <- forecasttools::read_tabular(output_file) |>
      dplyr::as_tibble()
    gc()
  } else {
    existing_target_data <- NULL
  }

  merged_target_data <- merge_target_data(
    existing_target_data,
    filtered_target_data,
    overwrite_existing = overwrite_existing
  )

  forecasttools::write_tabular(merged_target_data, output_file)

  return(invisible())
}
