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
map_draws <- list()
addCircleMarkers <- function(map, ..., label) {
  map_draws[[length(map_draws) + 1L]] <<- as.character(unlist(label))
  leaflet::addCircleMarkers(map, ..., label = label)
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

expect_map_draws <- function(n, action) {
  if (length(map_draws) != n) {
    cli::cli_abort(
      "{action} must leave {n} marker draw{?s}, not {length(map_draws)}."
    )
  }
}

expect_map_year <- function(year) {
  labels <- map_draws[[length(map_draws)]]
  if (!all(grepl(paste0(" em ", year), labels, fixed = TRUE))) {
    cli::cli_abort("The Demanda markers must show {year}.")
  }
}

shiny::testServer(server, {
  session$setInputs(map_metric = "demanda", map_year = 2018)
  expect_map_year(2018)

  map_draws <<- list()
  session$setInputs(map_year = 2019)
  expect_map_draws(1L, "A year change in Demanda")
  expect_map_year(2019)

  for (metric in c("yoy", "vs2019", "rede")) {
    map_draws <<- list()
    session$setInputs(map_metric = metric)
    expect_map_draws(1L, paste("Switching to", metric))

    # The hidden year animation keeps advancing outside Demanda
    session$setInputs(map_year = 2020)
    session$setInputs(map_year = 2021)
    expect_map_draws(1L, paste("A year change in", metric))

    session$setInputs(map_metric = "demanda")
    expect_map_draws(2L, "Returning to Demanda")
    expect_map_year(2021)
    session$setInputs(map_year = 2019)
    expect_map_draws(3L, "A year change after returning to Demanda")
    expect_map_year(2019)
  }
})

# Map legend below the map ----
# Phones hide the legend inside the map and show this one instead. The layout
# itself needs a browser, so only its content is covered here.
expect_map_legend <- function(html, expected) {
  text <- trimws(strsplit(gsub("<[^>]+>", "\n", html), "\n")[[1]])
  actual <- text[nzchar(text)]
  if (!identical(actual, expected)) {
    cli::cli_abort(
      "The map legend shows {.val {actual}}, not {.val {expected}}."
    )
  }
}

shiny::testServer(server, {
  session$setInputs(map_metric = "demanda", map_year = 2018)
  expect_map_legend(
    output$map_legend$html,
    c("Transportados/dia útil (2018)", map_seq_labels, "sem dados")
  )
  session$setInputs(map_year = 2019)
  expect_map_legend(
    output$map_legend$html,
    c("Transportados/dia útil (2019)", map_seq_labels, "sem dados")
  )
  session$setInputs(map_metric = "yoy")
  expect_map_legend(
    output$map_legend$html,
    c("Últimos 12m vs. anteriores", map_div_labels$yoy, "sem dados")
  )
  session$setInputs(map_metric = "vs2019")
  expect_map_legend(
    output$map_legend$html,
    c("Últimos 12m vs. 2019", map_div_labels$vs2019, "sem dados")
  )
  session$setInputs(map_metric = "rede")
  expect_map_legend(output$map_legend$html, c("Linhas", unname(line_labels)))
})

# Popups after the map changes size ----
# Leaflet does not move an open popup when the map shrinks, so the map has to
# carry its own resize handler. Shiny also shrinks the map to 0 x 0 when its tab
# is hidden, and repositioning the popup then would pan the map away. Node runs
# the handler here with a stand-in for the map. CI must have node; elsewhere the
# check is skipped with a warning.
popup_updates <- function(hook, width, height) {
  script <- withr::local_tempfile(fileext = ".js")
  writeLines(
    sprintf(
      "var L = {Popup: function() {}}, popup = new L.Popup(), updates = 0;
      popup.update = function() { updates++; };
      var on = {}, map = {
        on: function(type, fn) { on[type] = fn; },
        stop: function() {},
        eachLayer: function(fn) { fn(popup); fn({}); }
      };
      (%s).call({getMap: function() { return map; }}, null, null);
      on.resize({newSize: {x: %d, y: %d}});
      console.log(updates);",
      hook,
      width,
      height
    ),
    script
  )
  as.integer(system2("node", shQuote(script), stdout = TRUE))
}

shiny::testServer(server, {
  session$setInputs(map_metric = "demanda", map_year = 2018)
  hooks <- jsonlite::fromJSON(output$map, simplifyVector = FALSE)$jsHooks
  hook <- Filter(
    \(x) grepl("resize", x, fixed = TRUE),
    lapply(hooks$render, \(x) x$code)
  )
  if (length(hook) != 1L) {
    cli::cli_abort("The map must reposition an open popup after a resize.")
  }
  if (nzchar(Sys.which("node"))) {
    if (!identical(popup_updates(hook[[1]], 658L, 300L), 1L)) {
      cli::cli_abort("An open popup must be updated once after a resize.")
    }
    if (!identical(popup_updates(hook[[1]], 0L, 0L), 0L)) {
      cli::cli_abort("Hiding the map tab must not move the map.")
    }
  } else if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) {
    cli::cli_abort("The popup check needs node.")
  } else {
    cli::cli_alert_warning("node not found: the popup was not checked.")
  }
})

# Map legend visibility ----
# Short screens need this legend too, and a Bootstrap display class would hide it
# there: www/styles.css decides where it shows
ui <- source("ui.R", encoding = "UTF-8")$value
legend_tag <- regmatches(
  as.character(ui(NULL)),
  regexpr('<div[^>]*id="map_legend"[^>]*>', as.character(ui(NULL)))
)
if (length(legend_tag) != 1L || grepl("\\bd-", legend_tag, perl = TRUE)) {
  cli::cli_abort("The map legend must not be hidden by a Bootstrap class.")
}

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
