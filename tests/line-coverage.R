# Lines 4 and 5 come from a separate source and can end months before the
# METRO lines. The date stamp, the period presets and the map have to follow
# each line's own last month.
source("global.R", encoding = "UTF-8")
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

# Notes ----

check(
  grepl(
    "termina em jul/2018",
    as.character(lines_info_box("5", "transported", DATA_MIN, FALSE))
  ),
  "The note on Line 5 must name the last month with data."
)

cli::cli_alert_success("Line coverage contract passed.")
