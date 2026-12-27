# Reported weekly deaths from Johns Hopkins University (JHU), as finally revised
# and as first reported.
#
# Weeks run Sunday to Saturday. Each count is the difference between two
# Saturday cumulative totals, so negative corrections are kept.
# data/jhu-vintages.csv lists the JHU commit that was live each Monday.
# Weekly cases are read the same way, only to see what was later revised.

library(data.table)
source("R/functions.R")

locations <- fread("data/locations.csv", colClasses = c(location = "character"))
vintages <- fread("data/jhu-vintages.csv", colClasses = "character")
jhu <- paste0("https://raw.githubusercontent.com/CSSEGISandData/COVID-19/%s/",
              "csse_covid_19_data/csse_covid_19_time_series/",
              "time_series_covid19_%s_US.csv")

read_vintage <- function(monday, sha, what = "deaths") {
  f <- file.path("data-raw", if (what == "deaths") "jhu" else "jhu-cases",
                 paste0(sha, ".csv"))
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    what <- if (what == "cases") "confirmed" else what
    part <- paste0(f, ".part")
    for (try in 1:4) {
      ok <- tryCatch(utils::download.file(sprintf(jhu, sha, what), part, quiet = TRUE),
                     error = function(e) 1, warning = function(w) 1)
      if (ok == 0) break
      Sys.sleep(2^try)
    }
    if (ok != 0) stop("Could not download JHU version ", sha)
    file.rename(part, f)
  }
  x <- fread(f, showProgress = FALSE)
  days <- grep("^[0-9]+/[0-9]+/[0-9]+$", names(x), value = TRUE)
  dates <- as.IDate(days, format = "%m/%d/%y")
  saturdays <- days[wday(dates) == 7]
  x <- x[!Province_State %in% c("Diamond Princess", "Grand Princess"),
         lapply(.SD, sum), by = .(state = Province_State), .SDcols = saturdays]
  us <- x[, lapply(.SD, sum), .SDcols = saturdays][, state := "US"]
  x <- melt(rbind(x, us, use.names = TRUE), id.vars = "state",
            variable.name = "week_end", value.name = "cumulative",
            variable.factor = FALSE)
  x[, week_end := as.IDate(week_end, format = "%m/%d/%y")]
  setorder(x, state, week_end)
  x[, deaths := cumulative - shift(cumulative), by = state]
  x[, monday := monday]
  x[]
}

options(timeout = 600)
all <- rbindlist(parallel::mcmapply(read_vintage, vintages$monday, vintages$sha,
                                    SIMPLIFY = FALSE, mc.cores = 4))
all <- merge(all, locations[, .(location, state)], by = "state")
# Every forecast location must be present (US Minor Outlying Islands never were)
stopifnot(setdiff(locations$location, all$location) == "74")

latest <- all[monday == "latest", .(location, week_end, latest = deaths)]
seen <- all[monday != "latest"][, monday := as.IDate(monday)]

# First reported: the version live on the Monday after the week ended
first <- seen[week_end == monday - 2, .(location, week_end, first = deaths)]
deaths <- merge(first, latest, by = c("location", "week_end"))
setkey(deaths, week_end, location)
fwrite(deaths, "data/deaths.csv")

# What forecasters could see each Monday: the latest five weeks
recent <- seen[week_end >= monday - 2 - 28 & week_end <= monday - 2 &
                 monday >= first_week & monday <= last_week,
               .(week = monday, location, week_end, deaths)]
setkey(recent, week, location, week_end)
fwrite(recent, "data/deaths-as-seen.csv")

# Cases for the same five weeks, as seen each Monday and as finally reported
study <- vintages[monday == "latest" | (monday >= first_week & monday <= last_week)]
cases <- rbindlist(parallel::mcmapply(read_vintage, study$monday, study$sha,
                                      MoreArgs = list(what = "cases"),
                                      SIMPLIFY = FALSE, mc.cores = 6))
cases <- merge(cases, locations[, .(location, state)], by = "state")
setnames(cases, "deaths", "cases")
final <- cases[monday == "latest", .(location, week_end, latest = cases)]
cases <- cases[monday != "latest"][, week := as.IDate(monday)]
cases <- cases[week_end >= week - 2 - 28 & week_end <= week - 2,
               .(week, location, week_end, cases)]
cases <- merge(cases, final, by = c("location", "week_end"))
setcolorder(cases, c("week", "location", "week_end"))
setkey(cases, week, location, week_end)
fwrite(cases, "data/cases-as-seen.csv.gz")

cat("Weeks:", uniqueN(deaths$week_end), " Locations:", uniqueN(deaths$location), "\n")
print(deaths[, .(negative_first = sum(first < 0), negative_latest = sum(latest < 0),
                 revised = mean(first != latest))])
