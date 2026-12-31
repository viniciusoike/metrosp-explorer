source("global.R", encoding = "UTF-8")

year_updates <- list()
updateSelectInput <- function(session, inputId, choices, selected, ...) {
  if (identical(inputId, "sta_year")) {
    year_updates[[length(year_updates) + 1L]] <<- list(
      choices = as.character(choices),
      selected = as.character(selected)
    )
  }
}
server <- source("server.R", encoding = "UTF-8")$value

expect_years <- function(line, station_id) {
  expected <- sta_daily_years |>
    filter(line_number == .env$line, station_id == .env$station_id) |>
    pull(year) |>
    as.character()
  actual <- year_updates[[length(year_updates)]]$choices
  if (!identical(actual, expected)) {
    cli::cli_abort("Daily-year choices for line {line} are stale.")
  }
}

shiny::testServer(server, {
  session$setInputs(sta_line = "2")
  session$setInputs(sta_station = "consolacao-paulista")
  expect_years("2", "consolacao-paulista")

  previous_updates <- length(year_updates)
  session$setInputs(sta_line = "4")
  if (length(year_updates) <= previous_updates) {
    cli::cli_abort("Changing to Paulista must refresh the daily-year choices.")
  }
  expect_years("4", "consolacao-paulista")

  previous_updates <- length(year_updates)
  session$setInputs(sta_line = "2")
  if (length(year_updates) <= previous_updates) {
    cli::cli_abort(
      "Changing back to Consolação must refresh the daily-year choices."
    )
  }
  expect_years("2", "consolacao-paulista")

  previous_updates <- length(year_updates)
  session$setInputs(sta_line = "1")
  if (length(year_updates) != previous_updates) {
    cli::cli_abort(
      "Changing to an unrelated line must wait for a valid station."
    )
  }
  line1_station <- stations_by_line$station_id[
    stations_by_line$line_number == "1"
  ][[1]]
  session$setInputs(sta_station = line1_station)
  expect_years("1", line1_station)

  session$setInputs(sta_line = "4", sta_station = "republica")
  expect_years("4", "republica")
  session$setInputs(sta_year = NULL)
  daily <- sta_daily_data()
  if (nrow(daily) != 0L || !identical(names(daily), names(sta_daily))) {
    cli::cli_abort("Monthly-only República must return an empty daily table.")
  }
  if (!identical(output$sta_daily_title, "República — Entradas diárias")) {
    cli::cli_abort("The daily title must omit empty year parentheses.")
  }
  chart_error <- tryCatch(output$sta_daily_chart, error = identity)
  if (
    !inherits(chart_error, "error") ||
      !grepl(
        "Sem dados diários para esta estação",
        conditionMessage(chart_error),
        fixed = TRUE
      )
  ) {
    cli::cli_abort("The daily chart must explain unavailable daily data.")
  }
})

# Daily KPI cards ----
if (!all(sta_daily$date %in% metrosp::calendar_spo$date)) {
  cli::cli_abort("The São Paulo calendar must cover every daily date.")
}

kpi_value <- function(html, label) {
  pattern <- paste0(label, "</div>\\s*<div class=\"kpi-value\">([^<]*)<")
  return(regmatches(html, regexec(pattern, html))[[1]][2])
}

expect_kpi <- function(html, label, expected) {
  actual <- kpi_value(html, label)
  if (!identical(actual, expected)) {
    cli::cli_abort("{label} shows {.val {actual}}, not {.val {expected}}.")
  }
}

# 2026-01-01 is a Thursday holiday, followed by a business Friday and a
# weekend. The calendar ends on 2030-12-31, so the last selection mixes a
# covered business day with a date that has no calendar entry.
sta_daily <- tibble(
  date = as.Date(c(
    "2026-01-01",
    "2026-01-02",
    "2026-01-03",
    "2026-01-04",
    "2030-12-30",
    "2031-01-02"
  )),
  line_number = "1",
  station_id = "ana-rosa",
  station_name = "Ana Rosa",
  value = c(1000, 20000, 8000, 6000, 20000, 20000),
  year = c(2026L, 2026L, 2026L, 2026L, 2031L, 2031L)
)

shiny::testServer(server, {
  session$setInputs(sta_line = "1", sta_station = "ana-rosa")
  session$setInputs(sta_year = "2026")
  expect_kpi(output$sta_kpis$html, "Média dias úteis", "20,0 mil")
  expect_kpi(output$sta_kpis$html, "Média fins de semana", "7,0 mil")

  # The uncovered date must not be dropped from the average silently.
  session$setInputs(sta_year = "2031")
  expect_kpi(output$sta_kpis$html, "Média dias úteis", "—")
})

cli::cli_alert_success("Station reactivity contract passed.")
