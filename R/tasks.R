# Utilities for working with Hub modeling tasks

#' Get a vector of unique round ids for a modeling hub
#'
#' Wrapper of [hubUtils::get_round_ids()] that returns a
#' flat vector of unique round_id values regardless of whether
#' `round_id_from_variable` is `TRUE` or `FALSE`.
#'
#' [hubUtils::get_round_ids()] with `flatten = "all"` returns a vector,
#' but may duplicate round_ids when `round_id_from_variable: true`.
#' [hubUtils::get_round_ids()] with `flatten = "model_task"` handles
#' both `round_id_from_variable: true` and `round_id_from_variable: false`,
#' but returns a list. This function provides a workaround by calling
#' [purrr::list_c()] on the output of [hubUtils::get_round_ids()] with
#' `flatten = "model_task"`.
#'
#' @param config_tasks List of Hub tasks, as the
#' output of [hubUtils::read_config()] or the `config_tasks`
#' attribute of a [`<hub_connection>`][hubData::connect_hub()].
#' @return Unique round ids, as a vector.
#'
#' @examples
#' hub_con <- hubData::connect_hub(
#'  system.file("testhubs/simple", package = "hubUtils")
#' )
#' config_tasks <- attr(hub_con, "config_tasks")
#'
#' get_round_ids_vec(config_tasks)
#'
#' @export
get_round_ids_vec <- function(config_tasks) {
  return(purrr::list_c(hubUtils::get_round_ids(config_tasks, "model_task")))
}


#' Get the target names a hub accepts from its tasks configuration.
#'
#' Reads the `target` task id of every modeling task. N.B.: [get_hub_tasks()]
#' also yields these but also expands the full model output grid for every
#' round (which is extraneous for getting target names).
#'
#' @param config_tasks List of Hub tasks, as the output of
#' [hubUtils::read_config()] or the `config_tasks` attribute of a
#' [`<hub_connection>`][hubData::connect_hub()].
#' @return Unique target names, as a character vector.
#' @noRd
targets_from_config <- function(config_tasks) {
  config_tasks$rounds |>
    purrr::map(\(round) round$model_tasks) |>
    purrr::list_flatten() |>
    purrr::map(\(model_task) {
      c(
        model_task$task_ids$target$required,
        model_task$task_ids$target$optional
      )
    }) |>
    purrr::list_c() |>
    unique()
}


#' Get a `tibble` of all modeling tasks specified on the Hub.
#'
#' @param hub_path Path to the hub root.
#' @param ... additional arguments passed to
#' [hubValidations::expand_model_out_grid()].
#' @return A [`tibble`][tibble::tibble()] of modeling tasks,
#'
#' @examples
#'
#' get_hub_tasks(system.file("testhubs/v6/target_dir", package = "hubUtils"))
#'
#' @export
get_hub_tasks <- function(hub_path, ...) {
  # direct read over connect_hub() is faster
  config_tasks <- hubUtils::read_config(hub_path, "tasks")

  round_ids <- get_round_ids_vec(config_tasks)

  tasks <- purrr::map_df(round_ids, \(id) {
    hubValidations::expand_model_out_grid(
      config_tasks,
      id,
      required_vals_only = FALSE,
      force_output_types = FALSE,
      ...
    ) |>
      dplyr::select(-"output_type_id") |>
      dplyr::distinct()
  })

  return(tasks)
}
