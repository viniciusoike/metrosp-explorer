# renv::snapshot() records only the repositories set here, and rsconnect reads
# them from renv.lock. metrosp and trendseries are pinned to GitHub commits in
# renv.lock, because r-universe drops old versions.
options(
  repos = c(
    universe = "https://viniciusoike.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)

source("renv/activate.R")
