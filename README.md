# metrosp explorer

<!-- badges: start -->
[![Live app](https://img.shields.io/badge/Live%20app-Posit%20Connect-1A6EFF)](https://viniciusoike-metrosp-explorer.share.connect.posit.cloud)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![Built with R](https://img.shields.io/badge/Built%20with-R-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-bslib-447099?logo=rstudio&logoColor=white)](https://shiny.posit.co/)
[![Data: metrosp](https://img.shields.io/badge/Data-metrosp%20(r--universe)-success)](https://viniciusoike.r-universe.dev/metrosp)
<!-- badges: end -->

An interactive dashboard for exploring passenger demand on the **São Paulo metro**,
built with [Shiny](https://shiny.posit.co/) on top of the
[metrosp](https://github.com/viniciusoike/metrosp) R data package. The interface
is in Portuguese.

> **[Try the live app](https://viniciusoike-metrosp-explorer.share.connect.posit.cloud)** —
> deployed on Posit Connect Cloud.

The app is standalone: it lives in its own repository and deploys separately from
the data package.

## Features

- **Line-level demand** — monthly entrance/transported series per line, with KPIs
  and an optional STL trend overlay.
- **Per-station series** — monthly weekday transported averages and daily
  entries, kept as distinct measures.
- **Interactive map** — metric views for yearly demand with an animated year
  slider, year-over-year change, recovery vs. 2019, and the network by line.
  Station popups show KPIs and link to each station's series.
- **Dataset downloads** — the package datasets verbatim, in CSV / Excel / GPKG /
  GeoJSON.

STL uses the full available history within each uninterrupted monthly segment,
then applies the selected display period. Missing months and values remain
missing. A month with zero passengers, such as a line closure, also ends a
segment. Segments with at most 24 observations have no trend estimate.

## Run locally

Start the app from the repository root.

```r
shiny::runApp(".")
```

## Dependencies

[renv](https://rstudio.github.io/renv/) manages the dependencies. The lockfile
(`renv.lock`) pins every package to an exact version and source. CRAN packages
are pinned by version, and the two packages below are pinned to GitHub commits.

- `metrosp` 2.1.0 at [commit `874b0a6`](https://github.com/viniciusoike/metrosp/commit/874b0a607c843b41caa4373986eb323c86fdaf0b),
  which fixes archived station-name lookup when `sf` is loaded.
- `trendseries` 1.7.0 at [commit `6a30a2d`](https://github.com/viniciusoike/trendseries/commit/6a30a2d162e83d5cfb542da0d93d05d4aded99b3).

Do not pin either package to R-universe. It serves only the latest build, so the
deploy fails once a newer version is released.

After cloning, restore the project library.

```r
renv::restore()
```

## Deploy

The repository root **is** the app, in Shiny's multi-file layout — `global.R`
(libraries, data prep, helpers, theme, sourced once at startup), `ui.R`,
`server.R`, `www/`, and a committed [`manifest.json`](manifest.json). It
deploys as a unit.

### Posit Connect Cloud (git-backed)

[Connect Cloud](https://connect.posit.cloud/) publishes straight from this public
GitHub repo, so no `rsconnect` push is required. It installs the packages listed
in `manifest.json` and
[ignores `renv.lock`](https://docs.posit.co/connect-cloud/how-to/r/dependencies.html)
when both files are present. A dependency change therefore reaches the live app
only after `manifest.json` is updated too.

### Classic Posit Connect / shinyapps.io

```r
rsconnect::deployApp(appName = "metrosp-explorer")
```

### Updating dependencies

After adding or upgrading packages, update the lockfile, regenerate the manifest
from it, and commit both files.

```r
renv::snapshot()
rsconnect::writeManifest(appDir = ".")
```

Run `writeManifest()` in a clean checkout, because it lists every file it finds in
the app folder.

To move `metrosp` or `trendseries` to another version, install it by commit before
those two steps, so that both files record GitHub as the source.

```r
renv::install("viniciusoike/trendseries@<commit>")
```

Then update the expected commit in `tools/check-manifest.R`, which fails when the
records disagree.

## Data source

The app reads the four rolling demand tables through
`metrosp::read_metro_demand()`. If any rolling table fails, it uses the four
bundled snapshots together and identifies that source in the interface. Line
and station geometries come from `metrosp::rail_lines` and
`metrosp::rail_stations`.

The [metrosp](https://github.com/viniciusoike/metrosp) package documents the
datasets and original producers in its
[data dictionary](https://viniciusoike.github.io/metrosp/articles/data-dictionary.html).
The STL trend overlay uses
[trendseries](https://github.com/viniciusoike/trendseries).

## License

[MIT](LICENSE) © Vinicius Oike
