# Structural check that manifest.json is in sync with the app ----
# Connect (Cloud) deploys the files and packages listed in manifest.json. This
# guards the two ways the manifest silently drifts: a runtime file that isn't
# listed (so it won't deploy) or a package used in code but not pinned (so the
# restore fails). It deliberately does NOT diff package *versions* — those churn
# every time a CRAN dependency updates and would make the check flaky. Refresh
# versions with rsconnect::writeManifest(); this only checks coverage.
#
# Run from the app root: Rscript tools/check-manifest.R

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("jsonlite is required to read manifest.json")
}

manifest <- jsonlite::fromJSON("manifest.json", simplifyVector = FALSE)
manifest_files <- names(manifest$files)
manifest_pkgs <- names(manifest$packages)

problems <- character(0)

# Runtime files: top-level .R plus everything under www/ and data/ ----
runtime_files <- c(
  list.files(".", pattern = "\\.R$"),
  list.files(c("www", "data"), recursive = TRUE, full.names = TRUE) |>
    sub("^\\./", "", x = _)
)

missing_files <- setdiff(runtime_files, manifest_files)
if (length(missing_files) > 0) {
  problems <- c(
    problems,
    paste0(
      "Files used by the app but absent from manifest.json: ",
      paste(missing_files, collapse = ", "),
      "\n  -> regenerate with rsconnect::writeManifest(appDir = \".\")"
    )
  )
}

# Packages referenced in code but not pinned in the manifest ----
code <- unlist(lapply(
  c("global.R", "ui.R", "server.R"),
  readLines,
  warn = FALSE,
  encoding = "UTF-8"
))
txt <- paste(code, collapse = "\n")

grab <- function(pattern) {
  regmatches(txt, gregexpr(pattern, txt, perl = TRUE))[[1]]
}

lib_pkgs <- gsub("library\\(|\\)", "", grab("library\\([A-Za-z0-9.]+\\)"))
ns_pkgs <- gsub("::$", "", grab("[A-Za-z][A-Za-z0-9.]+::"))
rns_pkgs <- gsub(
  "requireNamespace\\(\"|\".*",
  "",
  grab("requireNamespace\\(\"[A-Za-z0-9.]+\"")
)

# Base/recommended packages ship with R and aren't pinned in the manifest.
# "pak" is excluded too: it appears only inside an install-advice string
# (pak::pak("...")) in a message(), not as a runtime dependency.
base_pkgs <- c(
  "base",
  "utils",
  "stats",
  "methods",
  "grDevices",
  "graphics",
  "datasets",
  "tools",
  "grid",
  "splines",
  "pak"
)

used_pkgs <- setdiff(unique(c(lib_pkgs, ns_pkgs, rns_pkgs)), base_pkgs)
missing_pkgs <- setdiff(used_pkgs, manifest_pkgs)
if (length(missing_pkgs) > 0) {
  problems <- c(
    problems,
    paste0(
      "Packages used in code but not pinned in manifest.json: ",
      paste(missing_pkgs, collapse = ", "),
      "\n  -> install them, then rsconnect::writeManifest(appDir = \".\")"
    )
  )
}

if (length(problems) > 0) {
  stop(
    "manifest.json is out of sync with the app:\n",
    paste(problems, collapse = "\n"),
    call. = FALSE
  )
}

# Deployment must fetch documented immutable GitHub revisions. ----
# R-universe serves only the latest build of a package, so a version pinned
# there stops installing as soon as the next release comes out.
github_pins <- c(
  metrosp = "874b0a607c843b41caa4373986eb323c86fdaf0b",
  trendseries = "6a30a2d162e83d5cfb542da0d93d05d4aded99b3"
)
lockfile <- jsonlite::fromJSON("renv.lock", simplifyVector = FALSE)

for (pkg in names(github_pins)) {
  sha <- github_pins[[pkg]]
  locked <- lockfile$Packages[[pkg]]
  manifested <- manifest$packages[[pkg]]
  remote <- list(
    RemoteType = "github",
    RemoteHost = "api.github.com",
    RemoteUsername = "viniciusoike",
    RemoteRepo = pkg,
    RemoteRef = sha,
    RemoteSha = sha
  )
  if (
    !identical(locked$Source, "GitHub") ||
      !identical(manifested$Source, "github") ||
      !identical(locked[names(remote)], remote) ||
      !identical(manifested$description[names(remote)], remote)
  ) {
    cli::cli_abort(
      "{pkg} must use the documented GitHub commit in both deployment records."
    )
  }

  installed <- utils::packageDescription(pkg)
  if (
    !identical(locked$Version, manifested$description$Version) ||
      !identical(locked$Version, installed$Version) ||
      !identical(locked$RemoteSha, installed$RemoteSha)
  ) {
    cli::cli_abort(
      "{pkg} version and source revision must agree in the installed package, lockfile, and manifest."
    )
  }
}

# Every other package must come from CRAN, which archives old versions. ----
cran_url <- "https://cloud.r-project.org"
lock_repos <- lockfile$R$Repositories
lock_urls <- vapply(lock_repos, \(x) x$URL, character(1))
names(lock_urls) <- vapply(lock_repos, \(x) x$Name, character(1))
if (!identical(lock_urls[["CRAN"]], cran_url)) {
  cli::cli_abort("The CRAN repository in renv.lock must be {.url {cran_url}}.")
}

from_cran <- c(
  vapply(
    lockfile$Packages,
    \(x) identical(x$Source, "Repository") && identical(x$Repository, "CRAN"),
    logical(1)
  ),
  vapply(
    manifest$packages,
    \(x) identical(x$Source, "CRAN") && identical(x$Repository, cran_url),
    logical(1)
  )
)
not_archived <- setdiff(names(from_cran)[!from_cran], names(github_pins))
if (length(not_archived) > 0) {
  cli::cli_abort(
    "Packages must come from CRAN or a pinned GitHub commit: {not_archived}."
  )
}

cli::cli_alert_success(
  "Manifest file/package coverage and package source pins passed."
)
