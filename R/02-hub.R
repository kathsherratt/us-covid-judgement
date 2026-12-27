# Death forecasts from the US Forecast Hub's baseline and ensemble, for the same
# weeks and horizons as ours. Writes data/hub.csv.gz.
#
# COVIDhub-baseline carries the last weekly count forward, with spread taken
# from past changes. COVIDhub-4_week_ensemble combines all eligible teams, ours
# included. Neither was available when we chose our forecasts.

library(data.table)
source("R/functions.R")

sha <- "3a6997b6abdcfabe321dd059ebe32334095d49b5"
url <- paste0("https://raw.githubusercontent.com/reichlab/covid19-forecast-hub/",
              "%s/data-processed/%s/%s-%s.csv")
hub_models <- c("Hub baseline" = "COVIDhub-baseline",
                "Hub ensemble" = "COVIDhub-4_week_ensemble")
weeks <- sort(unique(fread("data/decisions.csv")$week))
files <- CJ(name = names(hub_models), week = weeks)

read_hub <- function(name, week) {
  m <- hub_models[[name]]
  f <- file.path("data-raw", "hub", sprintf("%s-%s.csv", week, m))
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    # Files are about 20 MB each: keep only the lines needed
    link <- sprintf(url, sha, m, week, m)
    full <- paste0(f, ".part")
    for (try in 1:4) {
      ok <- tryCatch(utils::download.file(link, full, quiet = TRUE),
                     error = function(e) 1, warning = function(w) 1)
      if (ok == 0) break
      Sys.sleep(2^try)
    }
    if (ok != 0) stop("Could not download ", link)
    x <- readLines(full)
    writeLines(c(x[1], grep("[1-4] wk ahead inc death", x, value = TRUE)), f)
    file.remove(full)
  }
  x <- fread(f, colClasses = c(location = "character", value = "character",
                               quantile = "character"))
  x <- x[type == "quantile" & grepl("^[1-4] wk ahead inc death$", target)]
  x[, .(week = as.IDate(week), location, model = name,
        horizon = as.integer(substr(target, 1, 1)),
        quantile = round(as.numeric(quantile), 3), value = as.numeric(value),
        end = as.IDate(target_end_date))]
}
options(timeout = 600)
hub <- rbindlist(parallel::mcmapply(read_hub, files$name, files$week,
                                    SIMPLIFY = FALSE, mc.cores = 8))
stopifnot(hub[, all(end == week - 2L + 7L * horizon)],
          hub[, uniqueN(quantile)] == 23,
          hub[, uniqueN(week), by = model][, all(V1 == length(weeks))],
          !anyNA(hub$value))
setkey(hub, week, location, model, horizon, quantile)
fwrite(hub[, !"end"], "data/hub.csv.gz")
cat("Hub forecasts:", nrow(unique(hub[, .(week, location, model, horizon)])), "\n")
