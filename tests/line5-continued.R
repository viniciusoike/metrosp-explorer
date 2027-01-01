# Once metrosp publishes Line 5 transported after Jul 2018, no screen may say
# that the series ended, and the totals must include the line.
source("tests/helper-line5.R", encoding = "UTF-8")
load_app_with_line5("continued")
server <- source("server.R", encoding = "UTF-8")$value
ui <- source("ui.R", encoding = "UTF-8")$value

check <- function(ok, message) {
  if (!isTRUE(ok)) {
    cli::cli_abort(message, .envir = parent.frame())
  }
}
text_of <- function(x) {
  gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x)))
}
mixed_source <- "METRO SP até 3/ago/2018, Insper Dataverse depois"

# Text ----

page <- text_of(htmltools::renderTags(ui(NULL))$html)
check(
  !grepl("Depois de jul/2018, a Linha 5 usa entradas.", page, fixed = TRUE),
  "The network total must not claim that Line 5 uses entries."
)
check(
  !grepl("termina em jul/2018", page, fixed = TRUE),
  "The known limits must not say that Line 5 ends in Jul 2018."
)

lines_box <- text_of(lines_info_box("5", "transported", DATA_MIN, FALSE))
check(
  !grepl("termina em jul/2018", lines_box, fixed = TRUE) &&
    grepl(mixed_source, lines_box, fixed = TRUE),
  "The Lines box must name both sources and no end date."
)
old_station <- text_of(station_info_box("5", "santo-amaro", DATA_MIN, FALSE))
check(
  !grepl("termina em jul/2018", old_station, fixed = TRUE) &&
    grepl(paste("Origem mensal:", mixed_source), old_station, fixed = TRUE),
  "A station from METRO's time must name both monthly sources."
)
new_station <- text_of(station_info_box("5", "campo-belo", DATA_MIN, FALSE))
check(
  grepl("Origem: Insper Dataverse", new_station, fixed = TRUE) &&
    !grepl("METRO SP", new_station, fixed = TRUE),
  "A station opened after the handover comes only from the Dataverse."
)

# A feed that stops for years leaves Line 5 out of the totals, but its series
# still did not end at the handover.
all_trans <- trans
all_sta_avg <- sta_avg
trans <- trans[trans$line_number != "5" | trans$date < as.Date("2021-01-01"), ]
sta_avg <- sta_avg[
  sta_avg$line_number != "5" | sta_avg$date < as.Date("2021-01-01"),
]
stale <- text_of(list(
  htmltools::renderTags(ui(NULL))$html,
  lines_info_box("5", "transported", DATA_MIN, FALSE),
  station_info_box("5", "santo-amaro", DATA_MIN, FALSE)
))
check(
  "5" %in%
    ended_lines(trans)$line_number &&
    !any(grepl("termina em jul/2018|Depois de jul/2018", stale)),
  "A late Line 5 feed must not bring back the Jul 2018 notices."
)
trans <- all_trans
sta_avg <- all_sta_avg

# Totals ----

total_on <- function(date) {
  sum(network$value[network$date == as.Date(date)])
}
check(
  identical(total_on("2018-08-01"), {
    sum(trans$value[trans$date == as.Date("2018-08-01")])
  }) &&
    total_on("2018-08-01") > 0,
  "Aug 2018 must have a network total once Line 5 covers the whole month."
)
check(
  !as.Date("2019-05-01") %in% network$date,
  "May 2019 must stay out of the network total."
)
check(
  !anyDuplicated(network[c("date", "line_number")]),
  "Line 5 must not count twice."
)

shiny::testServer(server, {
  session$setInputs(
    lines_metric = "transported",
    lines_period = "inicio",
    lines_trend = FALSE,
    lines_forecast = FALSE,
    lines_line = LINES
  )
  expected <- trans |>
    dplyr::filter(!is.na(value)) |>
    dplyr::summarise(value = sum(value), n = dplyr::n(), .by = date) |>
    dplyr::filter(n == length(LINES)) |>
    dplyr::slice_max(date)
  cards <- text_of(output$lines_kpis$html)
  check(
    grepl(fmt_n(expected$value), cards, fixed = TRUE) &&
      !grepl("Totais sem", cards, fixed = TRUE),
    "With every line, the cards must include Line 5."
  )

  session$setInputs(map_metric = "yoy")
  calls <- jsonlite::fromJSON(output$map, simplifyVector = FALSE)$x$calls
  is_markers <- vapply(
    calls,
    function(x) x$method == "addCircleMarkers",
    logical(1)
  )
  args <- calls[is_markers][[1]]$args
  fill <- setNames(unlist(args[[6]]$fillColor), unlist(args[[4]]))
  check(
    all(
      fill[c("adolfo-pinheiro", "capao-redondo", "santa-cruz")] != map_na_color
    ),
    "Line 5 stations must be colored in the annual change."
  )
})

cli::cli_alert_success("Line 5 continuation contract passed.")
