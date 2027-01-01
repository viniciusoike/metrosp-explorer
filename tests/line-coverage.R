# Lines 4 and 5 come from a separate source and can end months before the
# METRO lines. The date stamp, the period presets and the map have to follow
# each line's own last month. Line 5 is loaded with transported data that ends
# in Jul 2018, the case these checks cover; line5-continued.R covers the other.
source("tests/helper-line5.R", encoding = "UTF-8")
load_app_with_line5("ended")
server <- source("server.R", encoding = "UTF-8")$value

check <- function(ok, message) {
  if (!isTRUE(ok)) {
    cli::cli_abort(message)
  }
}

# Date stamp ----

toy_lines <- function(...) {
  ends <- c(...)
  tibble::tibble(line_number = names(ends), date = as.Date(ends), value = 1)
}

check(
  is.null(lagging_lines(toy_lines("1" = "2026-11-01", "4" = "2026-11-01"))),
  "Lines that end together need no extra date."
)
check(
  identical(
    lagging_lines(toy_lines(
      "1" = "2026-11-01",
      "15" = "2026-11-01",
      "5" = "2026-03-01",
      "4" = "2026-03-01"
    )),
    "Linhas 4 e 5: mar/2026"
  ),
  "The stamp must name the lines that end earlier."
)
check(
  identical(
    lagging_lines(toy_lines(
      "1" = "2026-11-01",
      "4" = "2026-03-01",
      "5" = "2026-04-01"
    )),
    "Linha 4: mar/2026, Linha 5: abr/2026"
  ),
  "Lines with different last months need their own dates."
)

# Home page ----

ui <- source("ui.R", encoding = "UTF-8")$value
page <- gsub("<[^>]+>", " ", htmltools::renderTags(ui(NULL))$html)
check(
  grepl(
    paste0("De ", fmt_month_pt(DATA_MIN), " a ", fmt_month_pt(DATA_MAX), "."),
    page,
    fixed = TRUE
  ),
  "The home page must show the first and last month of the data."
)

# Period presets ----

check(
  period_start("12m", as.Date("2026-03-31")) == as.Date("2025-04-01"),
  "The preset must count back from the given last date."
)
check(
  period_start("inicio", as.Date("2026-03-31")) == DATA_MIN,
  "The full period must keep the whole series."
)

n_months <- function(df) dplyr::n_distinct(df$date[!is.na(df$value)])
last_month <- function(df) max(df$date[!is.na(df$value)])

shiny::testServer(server, {
  session$setInputs(lines_metric = "entrance", lines_trend = FALSE)
  for (line in LINES) {
    session$setInputs(lines_line = line, lines_period = "12m")
    check(
      n_months(lines_data()) == 12L,
      "Line {line} must show 12 months of entries."
    )
  }

  # Together, lines share one window: the latest 12 months of the selection.
  session$setInputs(lines_line = c("1", "4"))
  last <- last_month(ent[ent$line_number %in% c("1", "4"), ])
  check(
    min(lines_data()$date) == period_start("12m", last),
    "A mixed selection must anchor on its latest month."
  )

  # A series that ended still has a last year to show.
  session$setInputs(lines_line = "5", lines_metric = "transported")
  check(
    n_months(lines_data()) == 12L,
    "Line 5 must show the last 12 transported months."
  )

  session$setInputs(
    sta_line = "4",
    sta_station = "luz",
    sta_period = "12m",
    sta_trend = FALSE
  )
  check(
    n_months(sta_monthly_data()) == 12L,
    "A Line 4 station must show 12 months."
  )
})

# Yearly map values ----

toy <- tibble::tribble(
  ~station_id , ~line_number , ~year , ~month       , ~value                    ,
  "one-line"  , "1"          ,  2026 , 1:11         ,                        10 ,
  "hub"       , "1"          ,  2026 , 1:11         , c(rep(10, 3), rep(50, 8)) ,
  "hub"       , "4"          ,  2026 , 1:3          ,                        20 ,
  "full"      , "1"          ,  2025 , 1:12         ,                        10 ,
  "one-month" , "1"          ,  2024 , 12L          ,                        10 ,
  "gap"       , "15"         ,  2020 , c(1:2, 6:12) ,                        10 ,
  "late"      , "1"          ,  2026 , 1:12         ,                        10 ,
  "late"      , "4"          ,  2026 , 1:3          ,                        20 ,
  "late"      , "1"          ,  2027 , 1:2          ,                        10 ,
  "joined"    , "1"          ,  2023 , 1:12         ,                        10 ,
  "joined"    , "1"          ,  2024 , 1:12         ,                        10 ,
  "joined"    , "4"          ,  2024 , 7:12         ,                        20
) |>
  dplyr::rowwise() |>
  dplyr::reframe(
    station_id,
    line_number,
    year,
    value,
    date = as.Date(sprintf("%d-%02d-01", year, month))
  )
yearly <- station_yearly(toy)
row <- function(id) yearly[yearly$station_id == id, ]

check(row("one-line")$avg == 10, "A single line keeps its yearly average.")
check(row("one-line")$months == "jan a nov", "A partial year names its months.")
check(
  row("hub")$avg == 30,
  "An interchange must average the months all its lines report."
)
check(row("hub")$months == "jan a mar", "The hub's months are the shared ones.")
check(is.na(row("full")$months), "A full year needs no month note.")
check(row("one-month")$months == "dez", "One month is named alone.")
check(row("gap")$months == "9 meses", "A year with a gap counts its months.")
check(
  identical(row("late")$year, 2026),
  "A year that a line has not reached must not show the other lines alone."
)
check(
  identical(row("joined")$avg[row("joined")$year == 2023], 10),
  "A line must not be required before its first year."
)
check(
  identical(row("joined")$months[row("joined")$year == 2024], "jul a dez"),
  "A line that joins midway limits that year to the shared months."
)

# Ended series ----

latest <- as.Date("2026-11-01")
check(
  series_ended(as.Date("2018-07-01"), latest),
  "A series that stopped years ago has ended."
)
check(
  !series_ended(as.Date("2026-03-01"), latest),
  "A series that lags a few months has not ended."
)
check(
  identical(
    series_ended(as.Date(c("2025-11-01", "2025-10-01")), latest),
    c(FALSE, TRUE)
  ),
  "A series ends when it is more than 12 months behind."
)

# KPI cards ----

# A line that stopped years ago must not drag the other lines' cards back to
# its last month; the screen names it and that month instead.
kpi_total <- function(lines) {
  trans |>
    dplyr::filter(line_number %in% lines, !is.na(value)) |>
    dplyr::summarise(value = sum(value), n = dplyr::n(), .by = date) |>
    dplyr::filter(n == length(lines)) |>
    dplyr::slice_max(date)
}
kpi_text <- function(output) {
  gsub("<[^>]+>", " ", output$lines_kpis$html)
}

shiny::testServer(server, {
  session$setInputs(
    lines_metric = "transported",
    lines_period = "inicio",
    lines_trend = FALSE,
    lines_forecast = FALSE
  )

  session$setInputs(lines_line = c("1", "5"))
  cards <- kpi_text(output)
  expected <- kpi_total("1")
  check(
    grepl(fmt_n(expected$value), cards, fixed = TRUE) &&
      grepl(fmt_month_pt(expected$date), cards, fixed = TRUE),
    "The cards must describe the line that still has data."
  )
  check(
    grepl("Totais sem: Linha 5 — Lilás (até jul/2018)", cards, fixed = TRUE),
    "The cards must name the line they leave out and its last month."
  )

  # The period only changes the chart, so it must not change the cards.
  session$setInputs(lines_period = "12m")
  check(
    identical(kpi_text(output), cards),
    "The cards must not depend on the period."
  )

  session$setInputs(lines_line = LINES)
  cards <- kpi_text(output)
  expected <- kpi_total(setdiff(LINES, "5"))
  check(
    grepl(fmt_n(expected$value), cards, fixed = TRUE) &&
      grepl(fmt_month_pt(expected$date), cards, fixed = TRUE),
    "With every line, the cards must add up all lines except Line 5."
  )
  check(
    grepl("Totais sem: Linha 5 — Lilás (até jul/2018)", cards, fixed = TRUE) &&
      lengths(regmatches(cards, gregexpr("Linha ", cards))) == 1L,
    "With every line, the note must name Line 5 and no other line."
  )

  session$setInputs(lines_line = "5")
  cards <- kpi_text(output)
  expected <- kpi_total("5")
  check(
    grepl(fmt_n(expected$value), cards, fixed = TRUE) &&
      grepl("jul/2018", cards, fixed = TRUE) &&
      !grepl("Totais sem", cards, fixed = TRUE),
    "Line 5 alone must keep the cards of its own series."
  )

  session$setInputs(lines_line = c("1", "4"))
  cards <- kpi_text(output)
  expected <- kpi_total(c("1", "4"))
  check(
    grepl(fmt_n(expected$value), cards, fixed = TRUE) &&
      grepl(fmt_month_pt(expected$date), cards, fixed = TRUE) &&
      !grepl("Totais sem", cards, fixed = TRUE),
    "Line 4 lags a few months, so it must stay in the cards."
  )
})

# Map colors ----

shiny::testServer(server, {
  session$setInputs(map_metric = "yoy")
  calls <- jsonlite::fromJSON(output$map, simplifyVector = FALSE)$x$calls
  is_markers <- vapply(
    calls,
    function(x) x$method == "addCircleMarkers",
    logical(1)
  )
  args <- calls[is_markers][[1]]$args
  ids <- unlist(args[[4]])
  fill <- setNames(unlist(args[[6]]$fillColor), ids)
  popups <- setNames(unlist(args[[9]]), ids)

  check(
    all(fill[c("adolfo-pinheiro", "capao-redondo")] == map_na_color),
    "A station whose series ended must be gray in the annual change."
  )
  check(
    grepl("dados até jul/2018", popups[["adolfo-pinheiro"]], fixed = TRUE),
    "The popup must keep the last month of an ended series."
  )
  # Line 5 has no transported data at these interchanges, so they follow the
  # METRO line that serves them.
  check(
    all(fill[c("santa-cruz", "chacara-klabin", "se")] != map_na_color),
    "Stations with current data must keep their color."
  )
  check(
    fill[["faria-lima"]] != map_na_color,
    "A station served only by Line 4 must keep its color."
  )
})

# Notes ----

check(
  grepl(
    "termina em jul/2018",
    as.character(lines_info_box("5", "transported", DATA_MIN, FALSE))
  ),
  "The note on Line 5 must name the last month with data."
)
check(
  grepl(
    "decomposição STL",
    as.character(lines_info_box("1", "entrance", DATA_MIN, TRUE)),
    fixed = TRUE
  ),
  "The box must explain the trend when it is on."
)
page <- htmltools::renderTags(
  source("ui.R", encoding = "UTF-8")$value(NULL)
)$html
check(
  grepl("Depois de jul/2018, a Linha 5 usa entradas.", page, fixed = TRUE) &&
    grepl("a série mensal transportada por estação termina", page),
  "The screen must say where the Line 5 series ends."
)

cli::cli_alert_success("Line coverage contract passed.")
