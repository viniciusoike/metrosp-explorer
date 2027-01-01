# These checks need a station without a monthly series, which Line 5 has while its
# transported data ends in Jul 2018.
source("tests/helper-line5.R", encoding = "UTF-8")
load_app_with_line5("ended")
server <- source("server.R", encoding = "UTF-8")$value

if (!HAS_TRENDSERIES) {
  cli::cli_abort("trendseries is required for the trend-window regression.")
}

check_window <- function(actual, full, period) {
  expected <- full |> filter(date >= period_start(period))
  if (!"trend_stl" %in% names(actual) || !any(is.finite(actual$trend_stl))) {
    cli::cli_abort("The {period} window must retain an estimated STL trend.")
  }
  if (!isTRUE(all.equal(actual, expected))) {
    cli::cli_abort("Changing the display period must not change fitted trends.")
  }
}

# Missing months and values split the fit without changing observed data.
dates <- seq(as.Date("2010-01-01"), by = "month", length.out = 120)
fixture <- tibble::tibble(
  date = dates,
  value = 100 + seq_along(dates) + 10 * sin(seq_along(dates) * pi / 6)
)
fixture$value[100] <- NA_real_
fixture <- fixture[-40, ]
segmented <- augment_monthly_stl(fixture)
stopifnot(
  identical(segmented$date, fixture$date),
  identical(segmented$value, fixture$value),
  all(is.finite(segmented$trend_stl[segmented$date < dates[40]])),
  all(is.finite(segmented$trend_stl[
    segmented$date > dates[40] & segmented$date < dates[100]
  ])),
  all(is.na(segmented$trend_stl[segmented$date >= dates[100]]))
)

# A closed line reports zero passengers, which splits the fit like a gap.
closed <- fixture
closed$value[is.na(closed$value)] <- 0
if (!identical(augment_monthly_stl(closed)$trend_stl, segmented$trend_stl)) {
  cli::cli_abort("The trend must stop where a line was closed.")
}

shiny::testServer(server, {
  session$setInputs(
    lines_line = "1",
    lines_metric = "transported",
    lines_period = "inicio",
    lines_trend = TRUE,
    sta_line = "1",
    sta_station = "ana-rosa",
    sta_period = "inicio",
    sta_trend = TRUE
  )
  full_lines <- lines_data()
  full_station <- sta_monthly_data()

  for (period in c("12m", "24m")) {
    session$setInputs(lines_period = period, sta_period = period)
    check_window(lines_data(), full_lines, period)
    check_window(sta_monthly_data(), full_station, period)
  }

  session$setInputs(lines_metric = "entrance", lines_period = "inicio")
  full_entries <- lines_data()
  session$setInputs(lines_period = "12m")
  check_window(lines_data(), full_entries, "12m")

  session$setInputs(
    lines_period = "24m",
    lines_trend = FALSE,
    sta_trend = FALSE
  )
  stopifnot(
    !"trend_stl" %in% names(lines_data()),
    !"trend_stl" %in% names(sta_monthly_data()),
    all(lines_data()$date >= period_start("24m")),
    all(sta_monthly_data()$date >= period_start("24m"))
  )

  session$setInputs(sta_line = "5", sta_station = "aacd-servidor")
  stopifnot(nrow(sta_monthly_data()) == 0L)
})

# Date labels must not print over each other on narrow screens.
chart <- fixture |>
  e_charts(date) |>
  e_line(value) |>
  e_metro_defaults()
if (!isTRUE(chart$x$opts$xAxis[[1]]$axisLabel$hideOverlap)) {
  cli::cli_abort("The shared date axis must hide overlapping labels.")
}

# Month names come from ECharts, so render the widget with its bundled library
# and read the labels it draws. Node ships with the CI runner.
render_chart_text <- function(chart) {
  if (!nzchar(Sys.which("node"))) {
    cli::cli_abort("Node.js is required to render the chart labels.")
  }
  html <- htmltools::renderTags(chart)$html
  payload <- tempfile(fileext = ".json")
  writeLines(
    sub(
      "(?s).*<script type=\"application/json\"[^>]*>(.*?)</script>.*",
      "\\1",
      html,
      perl = TRUE
    ),
    payload,
    useBytes = TRUE
  )
  script <- tempfile(fileext = ".js")
  writeLines(
    c(
      "const [library, payload] = process.argv.slice(2);",
      "const echarts = require(library);",
      "const { x, evals } = JSON.parse(require('fs').readFileSync(payload));",
      # JS() options travel as strings that htmlwidgets evaluates by path
      "for (const path of evals) {",
      "  const keys = path.split('.');",
      "  const last = keys.pop();",
      "  const parent = keys.reduce((node, key) => node[key], x);",
      "  parent[last] = eval(`(${parent[last]})`);",
      "}",
      "const size = { renderer: 'svg', ssr: true, width: 1200, height: 400 };",
      "const chart = echarts.init(null, null, { ...x.mainOpts, ...size });",
      "chart.setOption({ ...x.opts, animation: false });",
      "const labels = chart.renderToSVGString().matchAll(/<text[^>]*>([^<]*)</g);",
      "for (const label of labels) console.log(label[1]);",
      # its animation timer would keep Node running
      "chart.dispose();"
    ),
    script
  )
  library_js <- list.files(
    system.file("htmlwidgets", package = "echarts4r"),
    pattern = "^echarts[.]min[.]js$",
    recursive = TRUE,
    full.names = TRUE
  )
  return(system2(
    "node",
    shQuote(c(script, library_js, payload)),
    stdout = TRUE,
    timeout = 60
  ))
}

one_year <- seq(as.Date("2024-12-25"), as.Date("2025-12-15"), by = "day")
year_text <- tibble::tibble(date = one_year, value = seq_along(one_year)) |>
  e_charts(date) |>
  e_line(value) |>
  e_metro_defaults(legend = FALSE) |>
  render_chart_text()
# The year label takes the place of January.
month_starts <- seq(as.Date("2025-02-01"), by = "month", length.out = 11)
drawn_months <- year_text[grepl("^[[:alpha:]]+$", year_text)]
expected_months <- sub("/.*", "", fmt_month_pt(month_starts))
if (!identical(drawn_months, expected_months) || !"2025" %in% year_text) {
  cli::cli_abort(c(
    "The date axis must label months in Portuguese and keep the year.",
    "i" = "Expected {.val {expected_months}} and {.val 2025}.",
    "x" = "Drawn {.val {year_text}}."
  ))
}

cli::cli_alert_success("STL display-window contract passed.")
