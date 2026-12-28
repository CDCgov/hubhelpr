# Writes newline-separated contact lists of model-contributor email addresses
# for the RSV and COVID-19 forecast hubs using sparse hub clones.
#
# Writes rsv_contacts.txt and covid_contacts.txt into the current directory.
# The first argument can be used to write them elsewhere, e.g.
#
# Rscript make_hub_contact_lists.R ../
#
# Only teams whose models submitted within SUBMISSION_WINDOW_WEEKS are
# included.
#
# N.B.: addresses are lowercased, de-duplicated, and sorted.

library(cli)
library(hubData)
library(purrr)

HUB_URLS <- c(
  rsv = "https://github.com/CDCgov/rsv-forecast-hub",
  covid = "https://github.com/CDCgov/covid19-forecast-hub"
)

HUB_SPARSE_PATHS <- c("model-metadata", "hub-config")

SUBMISSION_WINDOW_WEEKS <- 52

#' Clone hub repository metadata.
#'
#' @param hub_url character, URL of a hub repository.
#' @param hub_path character, directory to clone into.
#' @return character, `hub_path`, invisibly.
clone_hub_metadata <- function(hub_url, hub_path) {
  git <- function(...) {
    args <- c(...)
    if (system2("git", args, stdout = FALSE, stderr = FALSE) != 0L) {
      cli::cli_abort("{.code git {paste(args, collapse = ' ')}} failed.")
    }
  }
  git(
    "clone",
    "--depth",
    "1",
    "--filter=blob:none",
    "--sparse",
    hub_url,
    hub_path
  )
  git("-C", hub_path, "sparse-checkout", "set", HUB_SPARSE_PATHS)
  invisible(hub_path)
}

#' Find the models that submitted on or after a cutoff date.
#'
#' Reads `model-output/` file names from git tree, so blobs are never fetched
#' and checkout is small.
#'
#' @param hub_path character, path to a cloned hub.
#' @param cutoff Date, earliest reference date that counts as active.
#' @return character vector of model IDs.
models_submitting_since <- function(hub_path, cutoff) {
  paths <- system2(
    "git",
    c(
      "-C",
      shQuote(hub_path),
      "ls-tree",
      "-r",
      "--name-only",
      "HEAD",
      "model-output/"
    ),
    stdout = TRUE
  )
  return(
    tibble::tibble(path = paths) |>
      dplyr::mutate(
        date = .data$path |>
          fs::path_file() |>
          stringr::str_sub(1, 10) |>
          lubridate::ymd(quiet = TRUE)
      ) |>
      dplyr::filter(!is.na(.data$date), .data$date >= !!cutoff) |>
      dplyr::mutate(model = .data$path |> fs::path_dir() |> fs::path_file()) |>
      dplyr::distinct(.data$model) |>
      dplyr::pull("model")
  )
}


#' Pull contributor email addresses out of a hub's model metadata.
#'
#' @param hub_path character, path to a hub root containing `model-metadata/`.
#' @return character vector of addresses, lowercased, de-duplicated, and
#' sorted, for models that submitted within `SUBMISSION_WINDOW_WEEKS`.
hub_contact_emails <- function(hub_path) {
  metadata <- suppressWarnings(hubData::load_model_metadata(hub_path))

  cutoff <- Sys.Date() - lubridate::weeks(SUBMISSION_WINDOW_WEEKS)
  active <- models_submitting_since(hub_path, cutoff)
  dropped <- setdiff(metadata$model_id, active)
  metadata <- dplyr::filter(metadata, .data$model_id %in% !!active)
  cli::cli_alert_info(
    "{length(active)} active model{?s}; dropped {length(dropped)} with no submission since {format(cutoff)}."
  )

  metadata$model_contributors |>
    unlist(recursive = FALSE) |>
    purrr::map_chr("email", .default = NA_character_) |>
    trimws() |>
    tolower() |>
    purrr::discard(is.na) |>
    purrr::keep(nzchar) |>
    unique() |>
    sort()
}

#' Write a contact list for every hub in `HUB_URLS`.
#'
#' @param output_dir character, directory to write the lists into.
#' @return named list of address vectors, invisibly.
make_hub_contact_lists <- function(output_dir = ".") {
  lists <- purrr::imap(HUB_URLS, function(hub_url, hub) {
    hub_path <- withr::local_tempdir()
    clone_hub_metadata(hub_url, hub_path)
    emails <- hub_contact_emails(hub_path)
    output_path <- fs::path(
      output_dir,
      glue::glue("{hub}_contacts"),
      ext = "txt"
    )
    writeLines(emails, output_path)
    cli::cli_alert_success(
      "{hub}: {length(emails)} address{?es} in {.file {fs::path_abs(output_path)}}"
    )
    emails
  })
  invisible(lists)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  make_hub_contact_lists(output_dir = if (length(args) >= 1) args[[1]] else ".")
}
