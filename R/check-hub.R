# Check that the submitted files match what the US Forecast Hub received.
# The Hub archive is used for nothing else.

library(data.table)
source("R/functions.R")

hub_sha <- "3a6997b6abdcfabe321dd059ebe32334095d49b5"
hub_url <- paste0("https://raw.githubusercontent.com/reichlab/covid19-forecast-hub/",
                  hub_sha, "/data-processed/epiforecasts-ensemble1/%s-epiforecasts-ensemble1.csv")

ours <- fread("data/forecasts.csv.gz", colClasses = c(location = "character"))
ours <- ours[model == "submitted"]

check_week <- function(w) {
  f <- tempfile(fileext = ".csv")
  ok <- tryCatch(utils::download.file(sprintf(hub_url, w), f, quiet = TRUE) == 0,
                 error = function(e) FALSE, warning = function(e) FALSE)
  if (!ok) return(data.table(week = w, hub = "not found"))
  hub <- fread(f, colClasses = c(location = "character"))
  hub <- hub[type == "quantile" & target %like% "wk ahead inc death"]
  hub[, horizon := as.integer(substr(target, 1, 1))]
  x <- merge(ours[week == as.IDate(w)], hub[horizon %in% 1:4],
             by = c("location", "horizon", "quantile"), all = TRUE)
  data.table(week = w, hub = "found", rows = nrow(x),
             only_one_side = x[, sum(is.na(value.x) | is.na(value.y))],
             differ = x[, sum(abs(value.x - value.y) > 1e-6, na.rm = TRUE)])
}
res <- rbindlist(parallel::mclapply(as.character(sort(unique(ours$week))),
                                    check_week, mc.cores = 4), fill = TRUE)
cat("Weeks checked:", nrow(res), " identical:",
    res[hub == "found" & only_one_side == 0 & differ == 0, .N], "\n")
print(res[hub != "found" | only_one_side > 0 | differ > 0])
