# What reviewers changed: level, width, direction and model weights. No scores.

source("R/comparisons.R")

# --- Level and width --------------------------------------------------------
wide <- melt(values, measure.vars = c("value_default", "value_alternative"),
             variable.name = "which", value.name = "value")
wide[, which := sub("value_", "", which)]
wide[, quantile := round(quantile, 3)]
q <- function(v, p, at) v[match(at, p)]
summary <- wide[, .(
  level   = q(value, quantile, 0.5),
  width50 = q(value, quantile, 0.75) - q(value, quantile, 0.25),
  width95 = q(value, quantile, 0.975) - q(value, quantile, 0.025),
  rel50   = log((q(value, quantile, 0.75) + 1) / (q(value, quantile, 0.25) + 1)),
  rel95   = log((q(value, quantile, 0.975) + 1) / (q(value, quantile, 0.025) + 1))
), by = .(week, location, which, horizon)]
summary <- summary[, lapply(.SD, mean), by = .(week, location, which),
                   .SDcols = c("level", "width50", "width95", "rel50", "rel95")]
changes <- dcast(summary, week + location ~ which,
                 value.var = c("level", "width50", "width95", "rel50", "rel95"))
ratio <- function(a, d) (a + 1) / (d + 1)
changes <- changes[, .(week, location,
  level_default, level = ratio(level_alternative, level_default),
  width50 = ratio(width50_alternative, width50_default),
  width95 = ratio(width95_alternative, width95_default),
  rel95_default,
  rel50 = rel50_alternative - rel50_default,
  rel95 = rel95_alternative - rel95_default)]
keep <- c("week", "location", "state", "group", "default", "alternative",
          "statement", "A", "B", "single_models", "strength")
changes <- merge(pairs[, ..keep], changes, by = c("week", "location"))
fwrite(changes, "data/changes.csv")

# --- Direction of each forecast ---------------------------------------------
direction <- function(first, last) {
  change <- last - first
  flat <- abs(change) < 1 | abs(change) < 0.1 * first
  fcase(flat, "flat", change > 0, "rise", default = "fall")
}
single <- c("Rt", "Timeseries", "Case convolution")
medians <- forecasts[abs(quantile - 0.5) < 1e-6 & horizon %in% c(1, 4)]
medians <- dcast(medians, week + location + model ~ paste0("h", horizon),
                 value.var = "value")
medians[, direction := direction(h1, h4)]
directions <- dcast(medians, week + location ~ model, value.var = "direction")
directions <- directions[complete.cases(directions[, ..single])]
directions[, models := {
  d <- cbind(Rt, Timeseries, `Case convolution`)
  n <- apply(d, 1, uniqueN)
  opposed <- rowSums(d == "rise") > 0 & rowSums(d == "fall") > 0
  fcase(n == 1, "agree", opposed, "opposed", default = "partly disagree")
}]
directions <- merge(directions,
                    pairs[, .(week, location, state, group, default, alternative, B)],
                    by = c("week", "location"))
fwrite(directions, "data/directions.csv")

# --- Weight the default QRA gave each model ---------------------------------
read_weights <- function(week) {
  f <- tryCatch(source_file(sprintf("ensembles/data/weighted/weights/%s.csv", week)),
                error = function(e) NULL, warning = function(w) NULL)
  if (is.null(f)) return(NULL)
  if (file.size(f) < 100) return(NULL) # empty once the QRA stopped running
  x <- fread(f)
  if (!"window" %in% names(x) || !nrow(x)) return(NULL)
  x <- x[window == 4 & horizons == "4" & !is.na(quantile)]
  x[, .(week = as.IDate(week), weight = mean(weight)), by = model]
}
if (nzchar(Sys.getenv("COVID_US_FORECASTS")) || !file.exists("data/qra-weights.csv")) {
  weights <- rbindlist(lapply(as.character(unique(pairs$week)), read_weights))
  weights <- weights[, if (sum(weight) > 0) .SD, by = week] # QRA failed: all zero
  fwrite(weights[, .(week, model, weight = round(weight, 4))], "data/qra-weights.csv")
}

# --- Report -----------------------------------------------------------------
gm <- function(x) exp(mean(log(x)))
show <- function(x, by) print(x[, .(n = .N, level = round(gm(level), 2),
  lower = round(mean(level < 1), 2), width95 = round(gm(width95), 2),
  narrower = round(mean(width95 < 1), 2), rel95 = round(mean(rel95), 2),
  rel_narrower = round(mean(rel95 < 0), 2)), by = by][order(-n)])
cat("By group\n"); show(changes[group != "not discussed"], "group")
state <- changes[group == "state choice"]
cat("State choices, by reason for doubt\n"); show(state, "B")
cat("State choices, by what looked wrong\n"); show(state, "A")
cat("State choices, by strength\n"); show(state, "strength")
cat("Near misses, by reason\n"); show(changes[group == "near miss"], "B")
