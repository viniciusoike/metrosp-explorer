# These checks need a station without a monthly series, which Line 5 has while its
# transported data ends in Jul 2018.
source("tests/helper-line5.R", encoding = "UTF-8")
load_app_with_line5("ended")

tabular <- list(
  line_entries_monthly = line_entries_monthly,
  line_transported_monthly = line_transported_monthly,
  station_transported_monthly = station_transported_monthly,
  station_entries_daily = station_entries_daily
)

for (dataset in names(tabular)) {
  csv_path <- tempfile(fileext = ".csv")
  xlsx_path <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(csv_path, xlsx_path)), add = TRUE)

  readr::write_excel_csv2(tabular[[dataset]], csv_path)
  writexl::write_xlsx(tabular[[dataset]], xlsx_path)

  csv <- readr::read_csv2(csv_path, show_col_types = FALSE)
  if (!identical(names(csv), names(tabular[[dataset]]))) {
    cli::cli_abort("CSV columns do not match {.val {dataset}}.")
  }
  if (file.info(xlsx_path)$size <= 0) {
    cli::cli_abort("Excel download for {.val {dataset}} is empty.")
  }
}

spatial <- list(
  rail_lines = metrosp::rail_lines,
  rail_stations = metrosp::rail_stations
)

for (dataset in names(spatial)) {
  for (driver in c("GPKG", "GeoJSON")) {
    ext <- if (identical(driver, "GPKG")) ".gpkg" else ".geojson"
    path <- tempfile(fileext = ext)
    on.exit(unlink(path), add = TRUE)

    sf::st_write(
      spatial[[dataset]],
      path,
      driver = driver,
      quiet = TRUE,
      delete_dsn = TRUE
    )
    downloaded <- sf::st_read(path, quiet = TRUE)
    source_columns <- setdiff(
      names(spatial[[dataset]]),
      attr(spatial[[dataset]], "sf_column")
    )
    downloaded_columns <- setdiff(
      names(downloaded),
      attr(downloaded, "sf_column")
    )
    if (!identical(downloaded_columns, source_columns)) {
      cli::cli_abort(
        "{.val {driver}} columns do not match {.val {dataset}}."
      )
    }
  }
}

# Chart downloads ----

check <- function(ok, message) {
  if (!isTRUE(ok)) {
    cli::cli_abort(message, .envir = parent.frame())
  }
}

# Keeps the handlers that the app registers for its download links
handlers <- list()
session <- shiny::MockShinySession$new()
unlockBinding("registerDownload", session)
session$registerDownload <- function(name, filename, contentType, content) {
  handlers[[name]] <<- list(filename = filename, content = content)
}

# Answers a request the way Shiny does: 500 when a handler stops, 404 when it
# writes no file
request_download <- function(name) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  handler <- handlers[[name]]
  response <- tryCatch(
    shiny::isolate({
      filename <- handler$filename()
      handler$content(path)
      list(status = if (file.exists(path)) 200L else 404L, filename = filename)
    }),
    error = function(e) list(status = 500L)
  )
  if (response$status == 200L) {
    response$bytes <- readBin(path, "raw", file.size(path))
  }
  return(response)
}

csv_bytes <- function(dat) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  readr::write_excel_csv2(dat, path)
  return(readBin(path, "raw", file.size(path)))
}

expect_csv <- function(name, filename, dat) {
  response <- request_download(name)
  check(response$status == 200L, "{.val {name}} must download a file.")
  check(
    identical(response$filename, filename),
    "{.val {name}} must keep the file name {.file {filename}}."
  )
  check(
    identical(response$bytes, csv_bytes(dat)),
    "{.val {name}} must hold the rows of the selection."
  )
}

expect_message <- function(output, name, message) {
  shown <- tryCatch(
    {
      output[[name]]
      ""
    },
    error = conditionMessage
  )
  check(identical(shown, message), "{.val {name}} must say {.val {message}}.")
}

expect_no_download <- function(name) {
  status <- request_download(name)$status
  check(
    status == 404L,
    "{.val {name}} without a selection must answer 404, not {status}."
  )
}

# Breaks a reactive that the handler reads. Neither an error nor a failed
# validate() may pass for an empty selection.
expect_failure <- function(name, server_env, reactive_name) {
  original <- get(reactive_name, server_env)
  on.exit(assign(reactive_name, original, server_env))
  failures <- list(
    error = function() cli::cli_abort("Injected failure."),
    validation = function() validate(need(FALSE, "Injected failure."))
  )
  for (kind in names(failures)) {
    assign(reactive_name, failures[[kind]], server_env)
    status <- request_download(name)$status
    check(
      status == 500L,
      "{.val {name}} must answer 500 to a {kind} in {.fn {reactive_name}}, not {status}."
    )
  }
}

server <- source("server.R", encoding = "UTF-8")$value

shiny::testServer(server, session = session, {
  ## Lines ----
  session$setInputs(
    lines_metric = "entrance",
    lines_period = "inicio",
    lines_trend = FALSE,
    lines_forecast = FALSE
  )
  expect_message(output, "lines_chart", "Selecione ao menos uma linha.")
  expect_no_download("dl_lines_csv")

  session$setInputs(lines_line = c("1", "4"))
  expect_csv(
    "dl_lines_csv",
    "metrosp-linhas-1-4-entrance.csv",
    ent |> filter(line_number %in% c("1", "4"), date >= DATA_MIN)
  )

  session$setInputs(lines_line = "1", lines_forecast = TRUE)
  line_1 <- ent |> filter(line_number == "1", date >= DATA_MIN)
  expect_csv(
    "dl_lines_csv",
    "metrosp-linhas-1-entrance.csv",
    bind_rows(line_1, forecast_line(line_1) |> mutate(line_number = "1"))
  )

  expect_failure("dl_lines_csv", session$env, "lines_data")

  session$setInputs(lines_line = NULL)
  expect_message(output, "lines_chart", "Selecione ao menos uma linha.")
  expect_no_download("dl_lines_csv")

  ## Stations ----
  session$setInputs(sta_line = "2", sta_period = "inicio", sta_trend = FALSE)
  session$setInputs(sta_station = "consolacao-paulista")
  session$setInputs(sta_year = "2024")
  expect_csv(
    "dl_sta_csv",
    "metrosp-estacao-consolação-transportados-mensal.csv",
    sta_avg |>
      filter(
        line_number == "2",
        station_id == "consolacao-paulista",
        date >= DATA_MIN
      )
  )
  expect_csv(
    "dl_sta_daily_csv",
    "metrosp-estacao-consolação-entradas-diarias-2024.csv",
    sta_daily |>
      filter(
        line_number == "2",
        station_id == "consolacao-paulista",
        year == 2024
      ) |>
      arrange(date)
  )

  for (name in c("dl_sta_csv", "dl_sta_daily_csv")) {
    expect_failure(name, session$env, "selected_station_name")
  }

  # Until the browser answers a line change, the station is from the old line
  session$setInputs(sta_line = "1")
  for (name in c("dl_sta_csv", "dl_sta_daily_csv")) {
    expect_no_download(name)
  }

  session$setInputs(sta_station = "")
  for (name in c("sta_chart", "sta_daily_chart")) {
    expect_message(output, name, "Selecione uma estação.")
  }
  for (name in c("dl_sta_csv", "dl_sta_daily_csv")) {
    expect_no_download(name)
  }

  # A station without a series still downloads a file, with only the header
  session$setInputs(sta_line = "5")
  session$setInputs(sta_station = "aacd-servidor")
  expect_message(output, "sta_chart", "Sem dados mensais para esta estação.")
  expect_csv(
    "dl_sta_csv",
    "metrosp-estacao-aacd-servidor-transportados-mensal.csv",
    sta_avg[0, ]
  )

  session$setInputs(sta_line = "4")
  session$setInputs(sta_station = "republica")
  session$setInputs(sta_year = NULL)
  expect_csv(
    "dl_sta_daily_csv",
    "metrosp-estacao-república-entradas-diarias-.csv",
    sta_daily[0, ]
  )
})

cli::cli_alert_success("Download contract passed.")
