# Scoring functions shared by 04 and 05

suppressPackageStartupMessages(library(scoringutils))
deaths <- fread("data/deaths.csv", colClasses = c(location = "character"))

# WIS, its components and interval coverage for each forecast.
# x: week, location, model, horizon, quantile, value
# offset: score log(x + offset) instead of x
score_forecasts <- function(x, truth, offset = NULL) {
  x <- copy(x)[, week_end := week - 2L + 7L * horizon]
  x <- merge(x, deaths[, .(location, week_end, observed = get(truth))],
             by = c("location", "week_end"))
  x <- x[observed >= 0]
  if (!is.null(offset)) {
    x[, `:=`(value = log(value + offset), observed = log(observed + offset))]
  }
  f <- as_forecast_quantile(
    x[, .(week, location, model, horizon, quantile_level = round(quantile, 3),
          predicted = value, observed)],
    forecast_unit = c("week", "location", "model", "horizon"))
  metrics <- get_metrics(f, select = c("wis", "overprediction",
    "underprediction", "dispersion", "interval_coverage_50"))
  metrics$interval_coverage_95 <- function(...) {
    interval_coverage(..., interval_range = 95)
  }
  s <- as.data.table(score(f, metrics = metrics))
  s[, `:=`(truth = truth, scale = if (is.null(offset)) "natural" else
    paste0("log(x + ", offset, ")"))][]
}
