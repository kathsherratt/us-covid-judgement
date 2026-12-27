# Score every choice, near miss and model against reported deaths.
# See analysis-plan.md for definitions.

source("R/comparisons.R")
source("R/score-functions.R")

# --- Default and alternative for each decision ------------------------------
decided <- pairs[group != "not discussed"]
two <- melt(values[decided[, .(week, location)], on = c("week", "location")],
            id.vars = c("week", "location", "horizon", "quantile"),
            variable.name = "model", value.name = "value")
two[, model := sub("value_", "", model)]

# --- Every model, every week, in the format it would have been submitted -----
every <- forecasts[model != "submitted"]
every[, value := finalise(value, quantile, population[1], truncate = TRUE),
      by = .(week, location, model, horizon)]
every <- rbind(every, forecasts[model == "submitted"])
every <- every[, .(week, location, model, horizon, quantile, value)]

variants <- list(list("latest", NULL), list("first", NULL),
                 list("latest", 0.01), list("latest", 1))
score_all <- function(x) rbindlist(parallel::mclapply(
  variants, function(v) score_forecasts(x, v[[1]], v[[2]]), mc.cores = 4))
by_choice <- score_all(two)
by_model <- score_all(every)

number <- c("wis", "overprediction", "underprediction", "dispersion")
by_choice[, (number) := lapply(.SD, signif, 7), .SDcols = number]
by_model[, (number) := lapply(.SD, signif, 7), .SDcols = number]
fwrite(by_choice, "data/scores-choices.csv.gz")
fwrite(by_model, "data/scores-models.csv.gz")

# --- Relative WIS for each decision -----------------------------------------
by_choice[, horizons := .N, by = .(week, location, model, truth, scale)]
means <- by_choice[, lapply(.SD, mean),
                   by = .(week, location, model, truth, scale, horizons),
                   .SDcols = number]
relative <- dcast(means, week + location + truth + scale + horizons ~ model,
                  value.var = number)
relative[, relative_wis := wis_alternative / wis_default]
relative[wis_default == 0, relative_wis := NA]
for (part in number[-1]) {
  relative[, (part) := (get(paste0(part, "_alternative")) -
                          get(paste0(part, "_default"))) / wis_default]
}
keep <- c("week", "location", "state", "group", "default", "alternative",
          "statement", "A", "B", "single_models", "strength")
relative <- merge(pairs[, ..keep], relative[, .(week, location, truth, scale,
  horizons, wis_default, wis_alternative, relative_wis, overprediction,
  underprediction, dispersion)], by = c("week", "location"))
fwrite(relative, "data/relative-wis.csv")

# --- Checks -----------------------------------------------------------------
stopifnot(
  # Components add up to the score
  by_choice[, max(abs(wis - overprediction - underprediction - dispersion) /
                    pmax(1, wis))] < 1e-5,
  relative[!is.na(relative_wis), max(abs(relative_wis - 1 - overprediction -
    underprediction - dispersion) / pmax(1, relative_wis))] < 1e-4,
  # Identical forecasts score the same
  relative[group == "no effect" & scale == "natural",
           all(abs(relative_wis - 1) < 0.05)])
cat("Decisions scored:", relative[truth == "latest" & scale == "natural", .N],
    " undefined:", relative[truth == "latest" & scale == "natural",
                            sum(is.na(relative_wis))], "\n")
