# The network total adds up the passengers transported on the six lines. While
# Line 5 has no transported series after Jul 2018, its entries stand in for it.
source("global.R", encoding = "UTF-8")

check <- function(ok, message) {
  if (!isTRUE(ok)) {
    # the messages name variables of the caller
    cli::cli_abort(message, .envir = parent.frame())
  }
}

months_between <- function(first, last) {
  seq(as.Date(first), as.Date(last), by = "month")
}

# One value for every line and month
toy_table <- function(dates, value) {
  tidyr::expand_grid(date = dates, line_number = LINES) |>
    dplyr::mutate(value = value)
}

line_value <- function(df, line, date) {
  df$value[df$line_number == line & df$date == as.Date(date)]
}

# Published shapes: transported is 10 per line, entries are 7, and Line 5
# transported stops in Aug 2018 with a partial month.
toy_dates <- months_between("2018-01-01", "2019-12-01")
toy_ent <- toy_table(toy_dates, 7)
toy_trans <- toy_table(toy_dates, 10) |>
  dplyr::filter(line_number != "5" | date <= as.Date("2018-08-01")) |>
  dplyr::mutate(
    value = ifelse(line_number == "5" & date == as.Date("2018-08-01"), 1, value)
  )
toy_trans <- drop_partial_handover(toy_trans, toy_ent)
toy_net <- network_monthly(toy_ent, toy_trans)

# Value used for each line ----

check(
  all(toy_net$value[toy_net$line_number != "5"] == 10),
  "Every line but Line 5 must use its transported passengers."
)
check(
  line_value(toy_net, "5", "2018-07-01") == 10,
  "Line 5 must use transported values through Jul 2018."
)
check(
  line_value(toy_net, "5", "2018-09-01") == 7,
  "Line 5 must use entries from Sep 2018 on."
)

# The package can publish more of Line 5 later, and those values win.
later <- tibble::tibble(
  date = as.Date("2019-10-01"),
  line_number = "5",
  value = 9
)
later_net <- network_monthly(toy_ent, dplyr::bind_rows(toy_trans, later))
check(
  line_value(later_net, "5", "2019-10-01") == 9 &&
    line_value(later_net, "5", "2019-11-01") == 7,
  "A transported value for Line 5 must replace its entries in that month only."
)

# Entries never fill a transported gap before Sep 2018.
early_gap <- toy_trans |>
  dplyr::filter(!(line_number == "5" & date == as.Date("2018-03-01")))
check(
  !as.Date("2018-03-01") %in% network_monthly(toy_ent, early_gap)$date,
  "Line 5 entries must not stand in for transported before Sep 2018."
)

# Complete months ----

check(
  identical(
    setdiff(format(toy_dates, "%Y-%m"), format(toy_net$date, "%Y-%m")),
    c("2018-08", "2019-05")
  ),
  "Only the months in which Line 5 is partial must be left out."
)

# A whole Aug 2018 matches the month's entries, unlike the partial one.
whole_aug <- toy_trans |>
  dplyr::bind_rows(tibble::tibble(
    date = as.Date("2018-08-01"),
    line_number = "5",
    value = 6.99
  )) |>
  drop_partial_handover(toy_ent)
check(
  line_value(network_monthly(toy_ent, whole_aug), "5", "2018-08-01") == 6.99,
  "Aug 2018 must enter the total once Line 5 covers the whole month."
)

missing_line <- toy_trans |>
  dplyr::filter(!(line_number == "15" & date == as.Date("2019-02-01")))
check(
  !as.Date("2019-02-01") %in% network_monthly(toy_ent, missing_line)$date,
  "A month without a row for one of the lines must be left out."
)

na_line <- toy_trans |>
  dplyr::mutate(
    value = ifelse(
      line_number == "15" & date == as.Date("2019-02-01"),
      NA,
      value
    )
  )
check(
  !as.Date("2019-02-01") %in% network_monthly(toy_ent, na_line)$date,
  "A missing value must leave the month out instead of counting as zero."
)

# KPIs ----

# 100 per line in 2019, then 120 and 150 in the two last 12-month windows
kpi_net <- dplyr::bind_rows(
  toy_table(months_between("2019-01-01", "2019-12-01"), 100),
  toy_table(months_between("2024-04-01", "2025-03-01"), 120),
  toy_table(months_between("2025-04-01", "2026-03-01"), 150)
)
near <- function(x, y) isTRUE(all.equal(x, y))
without <- function(date) kpi_net[kpi_net$date != as.Date(date), ]

kpis <- network_kpis(kpi_net)
check(
  kpis$date == as.Date("2026-03-01") && near(kpis$value, 6 * 150),
  "The latest month must be the last complete one, with the six lines added."
)
check(near(kpis$sum_12m, 12 * 6 * 150), "The last 12 months must add up.")
check(
  near(kpis$yoy, 25),
  "The annual change compares the last 12 months with the 12 before."
)
check(
  near(kpis$vs2019, 50) && length(kpis$skipped_2019) == 0,
  "The 2019 change compares the last 12 months with the whole of 2019."
)

# One month out of line in each period, so that a change in only the latest
# month or a month left out of one side alone gives another figure.
uneven <- kpi_net |>
  dplyr::mutate(
    value = dplyr::case_when(
      date == as.Date("2026-03-01") ~ 300,
      date == as.Date("2025-05-01") ~ 900,
      .default = value
    )
  )
may_gap <- network_kpis(uneven[uneven$date != as.Date("2019-05-01"), ])
check(
  near(may_gap$vs2019, ((10 * 150 + 300) / (11 * 100) - 1) * 100) &&
    identical(may_gap$skipped_2019, 5L),
  "A month missing in 2019 must leave both sides of the comparison."
)

gap <- network_kpis(without("2025-08-01"))
check(
  is.na(gap$sum_12m) && is.na(gap$yoy) && is.na(gap$vs2019),
  "A gap in the last 12 months must leave no 12-month figure."
)
prior_gap <- network_kpis(without("2024-08-01"))
check(
  near(prior_gap$sum_12m, 12 * 6 * 150) && is.na(prior_gap$yoy),
  "A gap in the 12 months before must leave no annual change."
)
no_base <- network_kpis(kpi_net[kpi_net$date >= as.Date("2024-01-01"), ])
check(
  is.na(no_base$vs2019) && near(no_base$yoy, 25),
  "Without 2019 there is no change to show."
)

# Published data ----

line_totals <- function(dataset) {
  metrosp::read_metro_demand(dataset, source = "bundled", quiet = TRUE) |>
    drop_partial_months() |>
    dplyr::filter(metric == "total") |>
    dplyr::mutate(line_number = as.character(line_number))
}

check_published <- function(entries, transported, source) {
  net <- network_monthly(entries, transported)
  total <- net |>
    dplyr::summarise(value = sum(value), n = dplyr::n(), .by = date)

  check(
    all(total$n == 6) && setequal(net$line_number, LINES),
    "{source}: every month must have the six lines once."
  )
  gaps <- setdiff(
    format(months_between("2016-01-01", max(net$date)), "%Y-%m"),
    format(net$date, "%Y-%m")
  )
  check(
    "2019-05" %in% gaps,
    "{source}: May 2019 must be left out."
  )
  # 8.1 million passengers in the whole month, 0.9 million in METRO's part
  line5_aug <- line_value(transported, "5", "2018-08-01")
  check(
    "2018-08" %in% gaps == !any(line5_aug > 8e6),
    "{source}: Aug 2018 must be left out only while Line 5 is partial."
  )
  # metrosp may fill Mar to May 2020 for Line 15, but no other gap is expected
  check(
    all(gaps %in% c("2018-08", "2019-05", "2020-03", "2020-04", "2020-05")),
    "{source}: unexpected missing months: {gaps}."
  )
  check(
    min(net$date) == as.Date("2016-01-01"),
    "{source}: the total must start in Jan 2016."
  )

  # The total must equal the sum of the published tables, computed apart from
  # network_monthly().
  year_sum <- function(df, lines, year) {
    sum(df$value[df$line_number %in% lines & format(df$date, "%Y") == year])
  }
  others <- setdiff(LINES, "5")
  check(
    near(
      year_sum(net, LINES, "2025"),
      year_sum(transported, others, "2025") + year_sum(entries, "5", "2025")
    ),
    "{source}: the 2025 total must equal the sum of the six lines."
  )

  # Transfers are not published: they are transported minus entries, so what
  # can fail is a negative value or a Line 5 figure that differs from entries.
  parts <- net |>
    dplyr::left_join(
      entries |> dplyr::select(date, line_number, entries = value),
      by = c("date", "line_number")
    ) |>
    dplyr::mutate(transfers = value - entries)
  no_entries <- unique(format(parts$date[is.na(parts$entries)], "%Y-%m"))
  check(
    all(no_entries %in% "2017-07"),
    "{source}: only Jul 2017 may lack entries, not {no_entries}."
  )
  with_entries <- parts[!is.na(parts$entries), ]
  check(
    all(with_entries$transfers >= 0),
    "{source}: entries must not exceed the passengers transported."
  )
  check(
    all(with_entries$transfers[with_entries$line_number == "5"] == 0),
    "{source}: Line 5 entries must match its transported passengers."
  )

  # METRO revises past years, so the 2025 references allow 1%.
  in_2025 <- parts[format(parts$date, "%Y") == "2025", ]
  within_1pct <- function(x, millions) abs(x / 1e6 / millions - 1) < 0.01
  metro <- c("1", "2", "3", "15")
  check(
    within_1pct(sum(in_2025$value), 1264.7),
    "{source}: the 2025 total must be close to 1,264.7 million."
  )
  check(
    within_1pct(sum(in_2025$entries), 926.3) &&
      within_1pct(
        sum(in_2025$transfers[in_2025$line_number %in% metro]),
        212.0
      ) &&
      within_1pct(sum(in_2025$transfers[in_2025$line_number == "4"]), 126.3),
    "{source}: the 2025 entries and transfers must match the reference."
  )
}

# Without the rolling release the app loads the bundled snapshot, and both calls
# below check the same data. That must be seen, but a network failure is no
# reason to fail the check.
if (!identical(DATA_SOURCE, "rolling")) {
  note <- "Rolling release unavailable: only the bundled snapshot was checked."
  cli::cli_alert_warning(note)
  if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) {
    writeLines(paste0("::warning file=tests/network-total.R::", note))
  }
}
check_published(ent, trans, DATA_SOURCE_LABEL)
bundled_entries <- line_totals("line_entries_monthly")
check_published(
  bundled_entries,
  line_totals("line_transported_monthly") |>
    drop_partial_handover(bundled_entries),
  "Bundled snapshot"
)
# METRO's count for Aug 1-3, 2018 alone must not pass for a month of Line 5.
check(
  !any(trans$line_number == "5" & trans$value < 2e6),
  "The Lines tab must not show a partial Aug 2018 for Line 5."
)

# The app's own table feeds the KPIs with real months.
app_kpis <- network_kpis(network)
check(
  identical(network, network_monthly(ent, trans)) &&
    app_kpis$date == max(network$date),
  "The app table must end at the latest complete month."
)
last_12 <- network[
  network$date > seq(app_kpis$date, by = "-12 months", length.out = 2)[2],
]
check(
  near(app_kpis$sum_12m, sum(last_12$value)),
  "The last 12 months must equal the sum of their lines."
)
in_2019 <- network[format(network$date, "%Y") == "2019", ]
same_months <- last_12[
  format(last_12$date, "%m") %in% format(in_2019$date, "%m"),
]
check(
  near(
    app_kpis$vs2019,
    (sum(same_months$value) / sum(in_2019$value) - 1) * 100
  ) &&
    identical(app_kpis$skipped_2019, 5L),
  "The 2019 change must compare the same months, without May."
)

# Screen ----

server <- source("server.R", encoding = "UTF-8")$value
ui <- source("ui.R", encoding = "UTF-8")$value

# The cards as the user reads them: label, value and caption of each one
kpi_cards <- function(output) {
  html <- as.character(output$network_kpis$html)
  field <- function(name) {
    pattern <- paste0('<div class="kpi-', name, '">([^<]*)</div>')
    found <- regmatches(html, gregexpr(pattern, html))[[1]]
    sub(pattern, "\\1", found)
  }
  paste(field("label"), field("value"), field("sub"), sep = " | ")
}

expect_cards <- function(cards, expected) {
  check(
    identical(cards, expected),
    "The cards show {.val {cards}}, not {.val {expected}}."
  )
}

chart_options <- function(output) {
  jsonlite::fromJSON(output$network_chart, simplifyVector = FALSE)$x$opts
}

# The tooltip adds up the lines in JavaScript, so node runs it here with the
# chart's own points for one month. CI must have node; elsewhere the check is
# skipped with a warning.
tooltip_text <- function(options, date) {
  if (!nzchar(Sys.which("node"))) {
    if (identical(Sys.getenv("GITHUB_ACTIONS"), "true")) {
      cli::cli_abort("The tooltip check needs node.")
    }
    cli::cli_alert_warning("node not found: the tooltip was not checked.")
    return(NULL)
  }
  params <- lapply(options$series, function(one) {
    dates <- vapply(one$data, function(x) x$value[[1]], character(1))
    point <- one$data[[which(dates == format(date))]]$value
    list(seriesName = one$name, value = point, axisValue = paste(date, "12:00"))
  })
  script <- withr::local_tempfile(fileext = ".js")
  params <- jsonlite::toJSON(params, auto_unbox = TRUE, null = "null")
  writeLines(
    sprintf("console.log((%s)(%s))", options$tooltip$formatter, params),
    script,
    useBytes = TRUE
  )
  html <- system2("node", shQuote(script), stdout = TRUE)
  Encoding(html) <- "UTF-8"
  trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(html, collapse = ""))))
}

shiny::testServer(server, {
  expected <- network_kpis(network)
  month <- fmt_month_pt(expected$date)
  first <- fmt_month_pt(seq(expected$date, by = "-11 months", length.out = 2)[
    2
  ])
  cards <- kpi_cards(output)
  expect_cards(
    cards,
    c(
      paste("Transportados no mês", fmt_n(expected$value), month, sep = " | "),
      paste(
        "Últimos 12 meses",
        fmt_n(expected$sum_12m),
        paste(first, "a", month),
        sep = " | "
      ),
      paste(
        "Variação anual",
        fmt_pct(expected$yoy),
        paste0("12m até ", month, " vs. anteriores"),
        sep = " | "
      ),
      paste(
        "vs. 2019",
        fmt_pct(expected$vs2019),
        "últimos 12m vs. 2019, sem mai",
        sep = " | "
      )
    )
  )

  # A missing month stays on the axis without a value, so echarts breaks the
  # area there. A dropped row would draw a line across the gap.
  options <- chart_options(output)
  series <- options$series
  check(
    identical(
      vapply(series, function(x) x$name, character(1)),
      unname(line_labels)
    ) &&
      length(unique(vapply(series, function(x) x$stack, character(1)))) == 1,
    "The chart must stack the six lines."
  )
  check(
    identical(unlist(options$color), unname(line_colors)),
    "Each line must have its official color."
  )
  axis_dates <- format(months_between(min(network$date), max(network$date)))
  shown <- as.Date(setdiff(axis_dates, format(network$date)))
  for (one in series) {
    dates <- vapply(one$data, function(x) x$value[[1]], character(1))
    empty <- vapply(one$data, function(x) is.null(x$value[[2]]), logical(1))
    check(
      identical(dates, axis_dates) && identical(as.Date(dates[empty]), shown),
      "{one$name}: the missing months must be empty points in the chart."
    )
    check(!isTRUE(one$connectNulls), "{one$name}: gaps must not be bridged.")
    check(!is.null(one$areaStyle), "{one$name}: the series must be an area.")
  }

  # The top of the stack is the total only while no line can be hidden.
  check(
    identical(options$legend$selectedMode, FALSE),
    "The legend must not hide lines."
  )
  latest_tooltip <- tooltip_text(options, max(network$date))
  if (!is.null(latest_tooltip)) {
    check(
      endsWith(latest_tooltip, paste("Total", fmt_n(expected$value))),
      "The tooltip must end with the network total, not {latest_tooltip}."
    )
    gap_tooltip <- tooltip_text(options, as.Date("2019-05-01"))
    check(
      endsWith(gap_tooltip, "Sem dados"),
      "The tooltip must say when a month has no data, not {gap_tooltip}."
    )
  }

  # echarts keeps the last overrides when no query matches. An item without a
  # query brings the wide layout back when the chart grows again.
  is_default <- vapply(options$media, function(x) is.null(x$query), logical(1))
  check(sum(is_default) == 1, "The chart needs one layout for wide screens.")
  wide <- options$media[is_default][[1]]$option
  check(
    identical(wide$grid$top, options$grid[[1]]$top) &&
      isTRUE(wide$toolbox$show),
    "The wide layout must restore the original grid and toolbox."
  )

  csv <- readr::read_csv2(output$dl_network_csv, show_col_types = FALSE)
  check(
    near(sum(csv$value), sum(network$value)) && nrow(csv) == nrow(network),
    "The CSV must hold the values in the chart."
  )
})

# Known figures: 90 million a month, then the same without a 2019 base
app_network <- network
network <- kpi_net |> dplyr::mutate(value = value * 1e5)
shiny::testServer(server, {
  expect_cards(
    kpi_cards(output),
    c(
      "Transportados no mês | 90,0 mi | mar/2026",
      "Últimos 12 meses | 1,08 bi | abr/2025 a mar/2026",
      "Variação anual | +25,0% | 12m até mar/2026 vs. anteriores",
      "vs. 2019 | +50,0% | últimos 12m vs. 2019"
    )
  )
})
# November comes before February in the 12-month window, not in the caption
network <- network[
  !network$date %in% as.Date(c("2019-02-01", "2019-11-01")),
]
shiny::testServer(server, {
  check(
    kpi_cards(output)[4] ==
      "vs. 2019 | +50,0% | últimos 12m vs. 2019, sem fev, nov",
    "The card must name every month left out, in calendar order."
  )
})
network <- network[network$date >= as.Date("2024-01-01"), ]
shiny::testServer(server, {
  check(
    kpi_cards(output)[4] == "vs. 2019 | — | últimos 12m vs. 2019",
    "Without 2019 the card must show a dash."
  )
})
network <- app_network

page_text <- function() {
  html <- htmltools::renderTags(ui(NULL))$html
  gsub("\\s+", " ", gsub("<[^>]+>", " ", html))
}
total_end <- paste0("Total até ", fmt_month_pt(max(network$date)), ",")
page <- page_text()
check(
  grepl("Quem usa duas linhas conta nas duas.", page, fixed = TRUE),
  "The screen must say what the total counts."
)
check(
  grepl(
    "Os vazios são meses sem dados completos de alguma linha.",
    page,
    fixed = TRUE
  ),
  "The screen must explain the gaps in the chart."
)
check(
  grepl("Entradas", page, fixed = TRUE) &&
    !grepl("Embarques (entrada)", page, fixed = TRUE),
  "The entries must be called Entradas."
)
tabs <- htmltools::renderTags(ui(NULL))$html
tabs <- regmatches(
  tabs,
  gregexpr('(?s)<a [^>]*data-bs-toggle="tab".*?</a>', tabs, perl = TRUE)
)[[1]]
tabs <- trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", tabs)))
check(
  identical(tabs[1:3], c("Início", "Visão geral", "Linhas")),
  "The tab Visão geral must come between Início and Linhas, not {tabs}."
)
check(
  grepl(total_end, page, fixed = TRUE) == (max(network$date) < max(trans$date)),
  "The screen must name the end of the total when other lines go further."
)
app_trans <- trans
trans <- trans[trans$date <= max(network$date), ]
check(
  !grepl("Total até", page_text(), fixed = TRUE),
  "The screen must not explain an end that all lines share."
)
trans <- app_trans

cli::cli_alert_success("Network total contract passed.")
