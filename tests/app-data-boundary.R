# Line 5 stations have only daily data while transported ends in Jul 2018.
source("tests/helper-line5.R", encoding = "UTF-8")
load_app_with_line5("ended")

calls <- character()
fake_reader <- function(dataset, source, quiet) {
  calls <<- c(calls, paste(dataset, source, sep = ":"))
  if (identical(source, "remote") && identical(dataset, DEMAND_DATASETS[[3]])) {
    cli::cli_abort("simulated remote failure")
  }
  return(data.frame(dataset = dataset, source = source))
}

stable_manifest <- function() list(datasets = list(revision = "stable"))
fallback <- suppressWarnings(load_demand_data(fake_reader, stable_manifest))
expected_bundled <- paste(DEMAND_DATASETS, "bundled", sep = ":")

if (!identical(attr(fallback, "source"), "bundled")) {
  cli::cli_abort("A failed remote read must select the bundled source.")
}
if (!all(expected_bundled %in% calls)) {
  cli::cli_abort("A failed remote read must reload all four bundled tables.")
}
if (
  !all(vapply(fallback, function(x) x$source[[1]], character(1)) == "bundled")
) {
  cli::cli_abort("The fallback demand set mixes remote and bundled tables.")
}

line5_daily_only <- anti_join(
  sta_daily |> distinct(line_number, station_id),
  sta_avg |> distinct(line_number, station_id),
  by = c("line_number", "station_id")
) |>
  filter(line_number == "5")

if (nrow(line5_daily_only) == 0) {
  cli::cli_abort("Expected at least one daily-only Line 5 station.")
}
if (!all(line5_daily_only$station_id %in% stations_by_line$station_id)) {
  cli::cli_abort("Daily-only stations must remain selectable.")
}

complex_rows <- sf_stations_map |>
  sf::st_drop_geometry() |>
  filter(station_id == "consolacao-paulista")
if (nrow(sf_stations_map) != dplyr::n_distinct(sf_stations$station_id)) {
  cli::cli_abort("The map must contain one marker per station complex ID.")
}
if (nrow(complex_rows) != 1L || complex_rows$n_lines != 2L) {
  cli::cli_abort("Consolação and Paulista must render as one two-line marker.")
}
if (
  !grepl("Consolação", complex_rows$popup_html, fixed = TRUE) ||
    !grepl("Paulista", complex_rows$popup_html, fixed = TRUE)
) {
  cli::cli_abort("The shared complex popup must retain both station names.")
}


manifest_calls <- 0L
changing_manifest <- function() {
  manifest_calls <<- manifest_calls + 1L
  return(list(datasets = list(revision = manifest_calls)))
}
successful_reader <- function(dataset, source, quiet) {
  return(data.frame(dataset = dataset, source = source))
}
changed_release <- suppressWarnings(
  load_demand_data(successful_reader, changing_manifest)
)
if (!identical(attr(changed_release, "source"), "bundled")) {
  cli::cli_abort(
    "A release change during loading must select all bundled tables."
  )
}
if (
  !all(
    vapply(changed_release, function(x) x$source[[1]], character(1)) ==
      "bundled"
  )
) {
  cli::cli_abort("A changing release must not retain any remote table.")
}
stable_release <- load_demand_data(successful_reader, stable_manifest)
if (!identical(attr(stable_release, "source"), "rolling")) {
  cli::cli_abort("An unchanged release must retain all remote tables.")
}

cli::cli_alert_success("App data-boundary contract passed.")
