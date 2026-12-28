# Detection and correction: did reviewers swap the right forecasts, and did they pick
# good replacements? Exploratory, designed after seeing scores. See analysis-plan.md.
# Writes to data/supplement/.

source("R/comparisons.R")
source("R/score-functions.R")
read <- function(f) fread(f, colClasses = c(location = "character"))
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
gm <- function(x) exp(mean(log(x[!is.na(x) & x > 0])))
id <- c("week", "location")
options <- c("Rt", "Case convolution", "Timeseries", "mean", "median")

# --- Scores for every option, averaged over four weeks ahead ----------------
scored <- read("data/scores-models.csv.gz")
hub_forecasts <- read("data/hub.csv.gz")
wide <- function(x) dcast(x[, .(wis = mean(wis)), by = .(week, location, model)],
                          week + location ~ model, value.var = "wis")

# States in weeks when choices were made state by state, with a usable default
reviewed <- pairs[state != "US" & !group %in% c("QRA failed everywhere", "median everywhere",
                                                "no usable default", "no effect"),
                  .(week, location, state, default, alternative, statement,
                    swapped = group == "state choice")]

# What simple rules could have used: disagreement between our models, steepness, and
# the QRA's distance from our median in week 4
mid <- dcast(read("data/forecasts.csv.gz")[model %in% c("QRA", "median") & horizon %in% c(1, 4) &
                                             abs(quantile - 0.5) < 1e-6],
             week + location ~ paste0(model, horizon), value.var = "value")
seen <- merge(mid[, .(week, location, steepness = abs(log((QRA4 + 1) / (QRA1 + 1))),
                      distance = abs(log((QRA4 + 1) / (median4 + 1))))],
              read("data/directions.csv")[, .(week, location, models)], by = id, all.x = TRUE)
# Where a model is missing, the others cannot be compared in the same way
seen[is.na(models), models := "model missing"]

add_scores <- function(truth_name, scale_name) {
  offset <- if (scale_name == "log(x + 1)") 1
  ours <- wide(scored[truth == truth_name & scale == scale_name])
  hub <- wide(as.data.table(score_forecasts(hub_forecasts, truth_name, offset)))
  x <- merge(merge(reviewed, ours, by = id), hub, by = id)
  x[, default_wis := fifelse(default == "QRA", QRA, median)]
  x[, chosen := as.matrix(.SD)[cbind(.I, match(alternative, options))], .SDcols = options]
  x[default_wis > 0 & submitted > 0 & median > 0 & `Hub baseline` > 0 & `Hub ensemble` > 0]
}
checks <- list("Main: natural scale, latest deaths" = c("latest", "natural"),
               "Log scale" = c("latest", "log(x + 1)"),
               "First-reported deaths" = c("first", "natural"))
all_weeks <- lapply(checks, function(a) add_scores(a[1], a[2]))
# Weeks when the QRA was the default, the main comparison
qra_weeks <- lapply(all_weeks, function(x) merge(x[default == "QRA"], seen, by = id))
main <- qra_weeks[[1]]
stopifnot(nrow(main) == all_weeks[[1]][default == "QRA", .N], main[, sum(swapped)] == 110)

# --- Detection: were swapped defaults worse than the ones kept? ---------------
# Relative to the Hub ensemble, which allows for how hard each state and week was
detection <- function(x, label) x[, .(check = label, forecasts = .N,
  median = median(default_wis / `Hub ensemble`), typical = gm(default_wis / `Hub ensemble`),
  worse_than_baseline = mean(default_wis > `Hub baseline`)), keyby = swapped]
# Chance that a swapped default was worse than one kept, overall and in the same week
worse <- function(x) x[, mean(outer(ratio[swapped], ratio[!swapped], ">"))]
chance <- function(x) {
  x <- copy(x)[, ratio := default_wis / `Hub ensemble`]
  by_week <- x[, if (any(swapped) && any(!swapped)) .(n = sum(swapped),
                 worse = mean(outer(ratio[swapped], ratio[!swapped], ">")),
                 typical_worse = gm(ratio[swapped]) > gm(ratio[!swapped])), by = week]
  list(overall = worse(x), same_week = by_week[, weighted.mean(worse, n)],
       weeks = nrow(by_week), weeks_worse = by_week[, sum(typical_worse)])
}
sets <- c(setNames(qra_weeks, names(checks)),
          list("Without defaults with a WIS over 1,000" = main[default_wis <= 1000],
               "All weeks, whichever default" = all_weeks[[1]]))
save(rbindlist(Map(function(x, n) cbind(detection(x, n), as.data.table(chance(x))), sets, names(sets))),
     "detection")
main[, tenth := ceiling(10 * frank(default_wis / `Hub ensemble`) / .N)]
save(main[, .(week, location, tenth, baseline = signif(`Hub baseline`, 7))], "detection-each")

# --- Correction: was our choice better than the median? ------------------------
# Swaps away from the QRA to something other than the median
correction <- function(x, label) {
  y <- x[swapped & alternative != "median"]
  y[, message := fifelse(is.na(statement) | statement == "", paste("week", week), statement)]
  by_message <- y[, .(r = gm(chosen / median)), by = message]
  data.table(check = label, swaps = nrow(y), chosen_better = y[, sum(chosen < median)],
             median_better = y[, sum(chosen > median)], chosen_vs_median = y[, gm(chosen / median)],
             messages = nrow(by_message), messages_median_better = by_message[, sum(r > 1)])
}
save(rbind(rbindlist(Map(correction, qra_weeks, names(checks))),
           correction(main[default_wis <= 1000], "Without defaults with a WIS over 1,000"),
           correction(main[week < as.IDate("2021-06-07")], "Before the error in Rt, 7 June 2021"),
           correction(main[week != as.IDate("2021-04-19")], "Without 19 April 2021")), "correction-checks")
save(main[swapped == TRUE, .(week, location, alternative, default_wis, chosen, median)], "correction-swaps")
save(main[swapped & alternative != "median",
          .(swaps = .N, better = sum(chosen < median), typical = gm(chosen / median)),
          keyby = alternative], "correction-models")

# Every option for the same swaps, relative to the QRA
long <- melt(main[swapped == TRUE], id.vars = c(id, "default_wis"),
             measure.vars = c("chosen", options), variable.name = "option", value.name = "wis")
long <- long[!is.na(wis)][, ratio := wis / default_wis]
at_random <- long[option != "chosen", .(better = mean(ratio < 1), typical = gm(ratio)), by = id]
save(rbind(long[, .(swaps = .N, better = mean(ratio < 1), median = median(ratio), typical = gm(ratio)),
                by = option],
           at_random[, .(option = "one at random", swaps = .N, better = mean(better), median = NA,
                         typical = gm(typical))]), "correction-options")

# --- Rules: keep the QRA unless flagged, then use our median ----------------
rank_flag <- function(v, n) if (!is.null(v)) frank(-v, ties.method = "first") <= n
rules <- function(x, label, with_flags = TRUE) {
  n <- x[, sum(swapped)]
  worst <- x[, frank(-default_wis / `Hub ensemble`) / .N <= 0.1]
  flags <- list("No review: keep every default" = rep(FALSE, nrow(x)),
                "Median everywhere" = rep(TRUE, nrow(x)),
                "Our flags, then the median" = x$swapped,
                "Flag when our models are opposed, then the median" = x[["models"]] == "opposed",
                "Flag the steepest, then the median" = rank_flag(x[["steepness"]], n),
                "Flag the furthest from the median, then the median" = rank_flag(x[["distance"]], n))
  # When the median was the default, a rule that replaces it with the median does nothing
  if (!with_flags) flags <- flags[1:2]
  score <- function(wis, rule, flag) data.table(
    check = label, rule, flagged = sum(flag), worst_flagged = sum(flag & worst), worst = sum(worst),
    forecasts = nrow(x), mean_wis = mean(wis), vs_baseline = gm(wis / x$`Hub baseline`),
    vs_ensemble = gm(wis / x$`Hub ensemble`), beat_baseline = mean(wis < x$`Hub baseline`))
  rbind(score(x$submitted, "What we submitted", x$swapped),
        rbindlist(Map(function(f, r) score(fifelse(f, x$median, x$default_wis), r, f),
                      flags, names(flags))),
        score(x$`Hub ensemble`, "Hub ensemble", FALSE), score(x$`Hub baseline`, "Hub baseline", FALSE))
}
save(rbind(rbindlist(Map(rules, qra_weeks, names(checks))),
           rules(all_weeks[[1]], "All weeks, whichever default", with_flags = FALSE)), "rules")

# --- After the QRA stopped: the median was the default ------------------------
save(all_weeks[[1]][swapped & default == "median",
  .(week, state, alternative, median = default_wis, chosen, `Hub ensemble`,
    models_missing = is.na(`Case convolution`) + is.na(Rt) + is.na(Timeseries))][order(week)],
  "swaps-from-median")
