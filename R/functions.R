# Shared settings and functions

# Settled phase of forecasting: every Monday submission in this window
first_week <- as.Date("2021-02-22")
last_week  <- as.Date("2022-03-07")

# Source repository, pinned so that a rebuild always uses the same files
source_repo <- "epiforecasts/covid-us-forecasts"
source_sha  <- "d7c621a8f07af57987c4bf9a8a4b7a263a9f649d"

candidates <- c("QRA", "median", "mean", "Rt", "Timeseries", "Case convolution")

# Path to a source file: a local clone if COVID_US_FORECASTS is set,
# otherwise downloaded once to data-raw/ (not committed)
source_file <- function(path) {
  local <- Sys.getenv("COVID_US_FORECASTS")
  if (nzchar(local)) {
    f <- file.path(local, path)
    if (!file.exists(f)) stop("Not in local clone: ", path)
    return(f)
  }
  f <- file.path("data-raw", path)
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    url <- paste("https://raw.githubusercontent.com", source_repo, source_sha,
                 utils::URLencode(path), sep = "/")
    utils::download.file(url, f, quiet = TRUE, mode = "wb")
  }
  f
}

# Apply the same rules as submissions/finalise.R in the source repository:
# non-decreasing quantiles, capped at one below the population.
# The default was also truncated to whole deaths; replacements were not.
finalise <- function(value, quantile, pop, truncate) {
  o <- order(quantile)
  v <- value[o]
  if (truncate) v <- trunc(v)
  v <- cummax(pmax(v, 0))
  v <- ifelse(v > pop, pop - 1, v)
  v[order(o)]
}
