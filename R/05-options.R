# The options: how each forecast tended to miss, which misses reviewers caught, and
# whether they corrected them by the right amount. Exploratory, designed after seeing
# scores. See analysis-plan.md. Writes to data/supplement/.

source("R/comparisons.R")
read <- function(f) fread(f, colClasses = c(location = "character"))
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
gm <- function(x) exp(mean(log(x[!is.na(x) & x > 0])))
id <- c("week", "location")
single <- c("Rt", "Case convolution", "Timeseries")
options <- c(single, "mean", "median")
parts <- c("wis", "overprediction", "underprediction", "dispersion")
offset <- 1

# The same forecasts as 05-detection-correction.R: weeks when the QRA was the default
reviewed <- merge(pairs[, .(week, location, state, alternative, statement, single_models,
                            swapped = group == "state choice")],
                  read("data/supplement/detection-each.csv"), by = id)
stopifnot(nrow(reviewed) == 1906, reviewed[, sum(swapped)] == 110)

# --- What happened next: did deaths rise or fall over the four weeks? --------
deaths <- read("data/deaths.csv")
on_day <- function(days) deaths[reviewed[, .(location, week_end = week - 2L + days)],
                                on = c("location", "week_end"), latest]
reviewed[, `:=`(now = on_day(0L), later = on_day(28L))]
reviewed[, phase := fcase(later > 1.1 * now, "rose", later < 0.9 * now, "fell", default = "flat")]
stopifnot(!anyNA(reviewed[, .(now, later)]))

# --- Whether each forecast was too high or too low --------------------------
# The median's distance from deaths on the log scale, averaged over four weeks
# using forecasts as scored in 04-score.R, in whole deaths
medians <- forecasts[model %in% c(options, "QRA", "submitted"),
                     .(quantile, value = finalise(value, quantile, population[1], truncate = model != "submitted")),
                     by = .(week, location, model, horizon)][abs(quantile - 0.5) < 1e-6]
medians[, week_end := week - 2L + 7L * horizon]
medians <- merge(medians, deaths[latest >= 0, .(location, week_end, deaths = latest)],
                 by = c("location", "week_end"))
miss <- medians[, .(miss = round(mean(log((value + offset) / (deaths + offset))), 9)), by = c(id, "model")]

scores <- read("data/scores-models.csv.gz")[truth == "latest" & scale %in% c("natural", "log(x + 1)")]
scores <- scores[, c(lapply(.SD, mean), .(cover50 = mean(interval_coverage_50), cover95 = mean(interval_coverage_95))),
                 by = c(id, "model", "scale"), .SDcols = parts]
scored <- merge(merge(scores, miss, by = c(id, "model")), reviewed, by = id)

# --- How each option missed, where all three models made a forecast ---------
complete <- scored[scale == "natural" & model %in% single, .(ok = .N == 3), by = id][ok == TRUE]
fair <- scored[complete, on = id]
# On the natural scale a few failures swamp the rest, so leave out forecasts where any option failed
failed <- fair[scale == "natural" & model %in% c(options, "QRA"), .(failed = any(wis > 1000)), by = id]
fair <- merge(fair, failed, by = id)[scale != "natural" | !failed]
describe <- function(x) x[, c(.(forecasts = .N, too_high = mean(miss > 0), too_low = mean(miss < 0)),
                              lapply(.SD, mean)),
                          by = .(scale, model), .SDcols = c(parts, "cover50", "cover95")]
by_phase <- function(x) rbind(cbind(phase = "all", describe(x)),
                              x[, describe(.SD), by = phase, .SDcols = setdiff(names(x), "phase")])
save(by_phase(fair), "options-misses")
# Rt had a coding error from 7 June 2021, so look before and after it
error <- as.IDate("2021-06-07")
save(fair[scale == "log(x + 1)" & model %in% c(options, "QRA"),
          .(forecasts = .N, too_high = mean(miss > 0), too_low = mean(miss < 0), wis = mean(wis),
            overprediction = mean(overprediction), underprediction = mean(underprediction)),
          keyby = .(period = fifelse(week < error, "before 7 June 2021", "from 7 June 2021"), phase, model)],
     "options-misses-period")

# --- Detection: which kind of miss did reviewers catch? ----------------------
default <- scored[model == "QRA" & scale == "natural"]
default[, `:=`(worst = tenth == 10, kind = fcase(miss > 0, "too high", miss < 0, "too low", default = "neither"))]
save(rbind(default[, .(set = "all", forecasts = .N, swapped = sum(swapped)), keyby = kind],
           default[worst == TRUE, .(set = "worst tenth", forecasts = .N, swapped = sum(swapped)), keyby = kind],
           default[abs(miss) > log(1.5), .(set = "missed by more than half", forecasts = .N, swapped = sum(swapped)), keyby = kind],
           default[, .(set = paste("deaths", phase[1]), forecasts = .N, swapped = sum(swapped)), keyby = .(phase, kind)][, !"phase"],
           default[phase == "rose", .(forecasts = .N, swapped = sum(swapped)),
                   keyby = .(kind, set = paste("deaths rose,", fifelse(week < error, "before 7 June 2021", "from 7 June 2021")))]),
     "detection-kind")

# Tenths of default forecasts, from best to worst against the Hub ensemble
save(default[, .(forecasts = .N, swapped = sum(swapped)), keyby = .(tenth, kind)], "detection-tenths")

# --- Correction: which way did we move the forecast, and how far? ------------
who <- c("default", "chosen", options)
swaps <- scored[swapped == TRUE & model %in% c("QRA", options)]
swaps <- rbind(swaps[model == "QRA"][, what := "default"], swaps[model == alternative][, what := "chosen"],
               swaps[model %in% options][, what := model])
wide <- dcast(swaps[what %in% c("default", "chosen", "median")],
              week + location + phase + alternative ~ scale + what, value.var = c("miss", "wis"))
setnames(wide, sub("log\\(x \\+ 1\\)", "log", names(wide)))
wide[, moved := fifelse(miss_natural_chosen < miss_natural_default, "moved down", "moved up")]
summary_of <- function(x) x[, .(swaps = .N,
  default_too_high = sum(miss_natural_default > 0), chosen_too_high = sum(miss_natural_chosen > 0),
  moved_down = sum(miss_natural_chosen < miss_natural_default),
  right_way = sum(sign(miss_natural_chosen - miss_natural_default) == -sign(miss_natural_default)),
  overshot = sum(sign(miss_natural_chosen) == -sign(miss_natural_default)),
  closer = sum(abs(miss_natural_chosen) < abs(miss_natural_default)),
  better = sum(wis_natural_chosen < wis_natural_default),
  better_log = sum(wis_log_chosen < wis_log_default),
  median_too_high = sum(miss_natural_median > 0),
  median_better = sum(wis_natural_median < wis_natural_default),
  median_better_log = sum(wis_log_median < wis_log_default))]
save(rbind(cbind(phase = "all", summary_of(wide)), wide[, summary_of(.SD), by = phase],
           wide[, summary_of(.SD), keyby = .(phase = paste("swapped to", alternative))],
           wide[, summary_of(.SD), keyby = .(phase = fifelse(week < error, "before 7 June 2021", "from 7 June 2021"))],
           wide[, summary_of(.SD), keyby = .(phase = moved)]),
     "correction-direction")
save(wide[, .(week, location, phase, alternative, miss_default = miss_natural_default,
              miss_chosen = miss_natural_chosen)], "correction-each")
stopifnot(nrow(wide) == 110)

# Parts of the score for the same swaps, with and without defaults that failed
big <- wide[, .(week, location, failed = wis_natural_default > 1000)]
swaps <- merge(swaps, big, by = id)
of_parts <- function(x, name) cbind(set = name, x[, c(.(swaps = .N), lapply(.SD, mean)),
                                    keyby = .(scale, phase, what), .SDcols = parts])
save(rbind(of_parts(copy(swaps)[, phase := "all"], "all swaps"), of_parts(swaps, "all swaps"),
           of_parts(copy(swaps)[failed == FALSE][, phase := "all"], "without failures"),
           of_parts(swaps[failed == FALSE], "without failures")), "correction-parts")

# --- How well could any choice have done? With hindsight, the best option ---
wis <- dcast(scored[scale == "natural"], week + location + swapped + alternative + single_models + statement ~ model,
             value.var = "wis")
wis[, `:=`(best = do.call(pmin, c(.SD, na.rm = TRUE)),
           beat_default = rowSums(as.matrix(.SD) < QRA, na.rm = TRUE)), .SDcols = options]
wis[, chosen := as.matrix(.SD)[cbind(.I, match(alternative, options))], .SDcols = options]
flagged <- wis[swapped == TRUE]
save(flagged[, .(swaps = .N, some_option_better = sum(best < QRA), chose_best = sum(chosen <= best),
                 typical_best = gm(best / QRA), typical_chosen = gm(chosen / QRA),
                 typical_median = gm(median / QRA))], "correction-ceiling")

# --- The model we doubted most -----------------------------------------------
doubted <- flagged[single_models %like% "convolution"]
save(doubted[, .(swaps = .N, messages = uniqueN(statement), weeks = uniqueN(week),
                 available = sum(!is.na(`Case convolution`)),
                 beat_chosen = sum(`Case convolution` < chosen, na.rm = TRUE),
                 chosen_beat_default = sum(chosen < QRA),
                 typical_doubted = gm(`Case convolution` / QRA), typical_chosen = gm(chosen / QRA),
                 typical_median = gm(median / QRA))], "doubted-model")

# --- What reviewers said was wrong, and whether they were right --------------
# Part A of the codebook, with "level or direction" split by what the message said
direction <- fread("data/codes-direction.csv") # two coders, who agreed on every message
stopifnot(direction[, all(first == second)])
stopifnot(setequal(direction$statement, codes[A %like% "level", statement]))
worry <- merge(pairs[group %in% c("state choice", "near miss"),
                     .(week, location, state, statement, A, alternative, swapped = group == "state choice")],
               direction, by = "statement", all.x = TRUE)
worry[, said := fcase(first %in% c("too high", "too low"), first, first == "neither", "no direction",
                      A %in% c("wide", "narrow"), paste("too", A), default = "not said")]
relative <- dcast(read("data/relative-wis.csv")[truth == "latest" & scale %in% c("natural", "log(x + 1)")],
                  week + location ~ fifelse(scale == "natural", "natural", "log"), value.var = "relative_wis")
one_of <- function(m, v) scored[scale == "natural" & model == m, c(id, v), with = FALSE]
worry <- merge(worry, one_of("QRA", c("miss", "dispersion", "phase")), by = id)
worry <- merge(worry, scored[scale == "natural", .(week, location, alternative = model, new_miss = miss,
                                                   new_dispersion = dispersion)], by = c(id, "alternative"))
worry <- merge(worry, relative, by = id)
stopifnot(worry[, sum(swapped)] == 110, !anyNA(worry[, .(miss, new_miss, natural)]))
save(worry[, .(changes = .N, messages = uniqueN(statement[!is.na(statement) & statement != ""]), weeks = uniqueN(week),
               first_week = min(week), last_week = max(week),
               default_too_high = sum(miss > 0), default_too_low = sum(miss < 0),
               lowered = sum(new_miss < miss), raised = sum(new_miss > miss), narrowed = sum(new_dispersion < dispersion),
               new_too_high = sum(new_miss > 0), new_too_low = sum(new_miss < 0),
               default_typical = exp(median(miss)), new_typical = exp(median(new_miss)),
               better = sum(natural < 1), better_log = sum(log < 1),
               then_fell = sum(phase == "fell"), then_rose = sum(phase == "rose")),
           keyby = .(swapped, said)], "said")
# Swaps where the default missed a rise, by what reviewers had said
save(worry[swapped & phase == "rose" & miss < 0, .(swaps = .N), keyby = said], "said-missed-rise")
