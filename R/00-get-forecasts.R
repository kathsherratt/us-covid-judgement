# Collect every candidate and submitted forecast for the settled phase into one
# file. Only needed to rebuild data/forecasts.csv.gz from the source repository.

library(data.table)
source("R/functions.R")

weeks <- seq(first_week, last_week, by = 7)
weeks <- weeks[weeks != as.Date("2021-11-01")] # no submission: models did not run

keep <- c("location", "target", "type", "quantile", "value")

read_forecasts <- function(path) {
  x <- fread(source_file(path), colClasses = c(location = "character"),
             showProgress = FALSE)
  x[type == "quantile" & grepl("wk ahead inc death", target)]
}

read_week <- function(week) {
  week <- as.character(week)
  ens <- read_forecasts(sprintf("submissions/ensembles/%s.csv", week))
  # The QRA used as the default: 4-week training window, 4-week horizon.
  # Files without a "window" column hold no QRA.
  if ("window" %in% names(ens)) {
    ens <- ens[model %in% c("mean", "median") |
                 (model == "QRA" & window == 4 & horizons == "4")]
  } else {
    ens <- ens[model %in% c("mean", "median")]
  }
  mod <- read_forecasts(sprintf("submissions/all-models/%s.csv", week))
  sub <- read_forecasts(sprintf(
    "submissions/submitted/%s-epiforecasts-ensemble1.csv", week))
  sub[, model := "submitted"]
  cols <- c(keep, "model")
  out <- rbind(ens[, ..cols], mod[, ..cols], sub[, ..cols])
  out[, .(week = as.IDate(week), location, model,
          horizon = as.integer(substr(target, 1, 1)), quantile, value)]
}

forecasts <- rbindlist(parallel::mclapply(weeks, read_week, mc.cores = 4))
forecasts <- forecasts[horizon %in% 1:4]
stopifnot(!anyDuplicated(forecasts, by = c("week", "location", "model",
                                           "horizon", "quantile")))
setkey(forecasts, week, location, model, horizon, quantile)
fwrite(forecasts, "data/forecasts.csv.gz")

# Replacements logged at the time
codes <- as.data.table(readRDS(source_file("data/state_codes.rds")))
read_log <- function(week) {
  f <- tryCatch(
    source_file(sprintf("submissions/submission-notes/%s-swap-ensemble.rds", week)),
    error = function(e) NULL, warning = function(w) NULL)
  if (is.null(f)) return(NULL)
  x <- readRDS(f)
  x <- rbindlist(lapply(names(x), function(m) {
    if (length(x[[m]])) data.table(logged = m, state = trimws(x[[m]]))
  }))
  if (nrow(x)) x[, week := as.IDate(week)][] else NULL
}
logged <- rbindlist(lapply(as.character(weeks), read_log))
fwrite(logged[, .(week, state, logged)], "data/logged-replacements.csv")

pop <- fread(source_file("data/state_pop.csv"), colClasses = c(state_code = "character"))
locations <- merge(codes[, .(location, state)],
                   pop[, .(location = state_code, population = tot_pop)],
                   by = "location", all = TRUE)
locations[location == "US" & is.na(state), state := "US"]
fwrite(locations, "data/locations.csv")

cat("weeks:", length(weeks), " rows:", nrow(forecasts),
    " logged replacements:", nrow(logged), "\n")
