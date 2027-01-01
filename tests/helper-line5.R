# metrosp is moving Line 5 from "transported ends in Jul 2018" to "transported
# continues from the Dataverse" (viniciusoike/metrosp#75). The app reads the
# release at startup, so it must work with both. This helper loads the app on
# either shape, whichever one is published.

# Values metrosp publishes for Line 5 in Aug 2018: METRO's count for Aug 1-3
# plus the Dataverse count for Aug 4-31.
LINE5_AUG_2018 <- c(
  max = 321822,
  mdo = 85497,
  mdu = 306584,
  msa = 175561,
  total = 8095670
)

# In the bundled snapshot each table has only its own source's days of Aug 2018:
# METRO's three in transported, the Dataverse's 28 in entries.
LINE5_AUG_2018_METRO <- 876000
LINE5_AUG_2018_DATAVERSE <- 7219670

# A Line 5 total for Aug 2018, with the other columns copied from `month`.
handover_total <- function(table, month, value) {
  row <- table[
    table$line_number == 5L &
      table$metric == "total" &
      table$date == as.Date(month),
  ]
  row$date <- as.Date("2018-08-01")
  row$value <- value
  return(row)
}

line5_shape <- function(tables, shape = c("ended", "continued")) {
  shape <- match.arg(shape)
  handover <- as.Date("2018-08-01")
  transported <- tables$line_transported_monthly
  last <- max(transported$date[transported$line_number == 5L])
  # Once the release itself continues, check the published rows.
  if (shape == "continued" && last > handover) {
    return(tables)
  }
  before <- function(df) df[!(df$line_number == 5L & df$date >= handover), ]

  entries <- tables$line_entries_monthly
  daily <- tables$station_entries_daily
  tables$line_transported_monthly <- before(tables$line_transported_monthly)
  tables$station_transported_monthly <- before(
    tables$station_transported_monthly
  )
  is_aug <- entries$line_number == 5L & entries$date == handover
  is_may <- entries$line_number == 5L & entries$date == as.Date("2019-05-01")
  tables$line_entries_monthly <- entries[!is_aug & !is_may, ]
  if (shape == "ended") {
    tables$line_transported_monthly <- rbind(
      tables$line_transported_monthly,
      handover_total(transported, "2018-07-01", LINE5_AUG_2018_METRO)
    )
    tables$line_entries_monthly <- rbind(
      tables$line_entries_monthly,
      handover_total(entries, "2018-07-01", LINE5_AUG_2018_DATAVERSE)
    )
    return(tables)
  }

  aug <- entries[
    entries$line_number == 5L & entries$date == as.Date("2018-09-01"),
  ]
  aug$date <- handover
  aug$value <- unname(LINE5_AUG_2018[aug$metric])
  tables$line_entries_monthly <- rbind(tables$line_entries_monthly, aug)

  line5 <- tables$line_entries_monthly
  line5 <- line5[line5$line_number == 5L & line5$date >= handover, ]
  tables$line_transported_monthly <- rbind(
    tables$line_transported_monthly,
    line5
  )

  # Weekday means are close enough to the published business-day averages.
  stations <- daily |>
    dplyr::filter(line_number == 5L, as.integer(format(date, "%u")) <= 5L) |>
    dplyr::mutate(date = as.Date(format(date, "%Y-%m-01"))) |>
    dplyr::filter(date %in% line5$date) |>
    dplyr::summarise(
      value = mean(value),
      .by = c(
        date,
        year,
        line_number,
        station_id,
        station_name,
        line_name,
        line_name_pt
      )
    ) |>
    dplyr::mutate(
      metric = "mdu",
      metric_name = "Average on Business Days",
      metric_name_pt = "Média dos Dias Úteis"
    )
  tables$station_transported_monthly <- rbind(
    tables$station_transported_monthly,
    stations[names(tables$station_transported_monthly)]
  )
  return(tables)
}

# Sources global.R with every demand table in the given shape.
load_app_with_line5 <- function(shape) {
  datasets <- c(
    "line_entries_monthly",
    "line_transported_monthly",
    "station_transported_monthly",
    "station_entries_daily"
  )
  published <- metrosp::read_metro_demand
  shaped <- list()
  read_shaped <- function(dataset, source, quiet = TRUE, ...) {
    if (is.null(shaped[[source]])) {
      tables <- lapply(datasets, published, source = source, quiet = quiet)
      names(tables) <- datasets
      shaped[[source]] <<- line5_shape(tables, shape)
    }
    return(shaped[[source]][[dataset]])
  }
  utils::assignInNamespace("read_metro_demand", read_shaped, "metrosp")
  on.exit(utils::assignInNamespace("read_metro_demand", published, "metrosp"))
  source("global.R", encoding = "UTF-8")
}
