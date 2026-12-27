# How well did the submitted forecasts, and each model, perform?
# Compared with the US Forecast Hub's baseline and ensemble. Not in the original
# analysis plan. Writes tables to data/supplement/.

source("R/comparisons.R")
source("R/score-functions.R")
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
gm <- function(x) exp(mean(log(x)))
read <- function(f) fread(f, colClasses = c(location = "character"))

ours <- read("data/scores-models.csv.gz")
hub <- read("data/hub.csv.gz")
keep <- c("week", "location", "horizon", "model", "wis", "interval_coverage_50",
          "interval_coverage_95")

performance <- function(truth_name, offset = NULL) {
  scale_name <- if (is.null(offset)) "natural" else paste0("log(x + ", offset, ")")
  s <- rbind(ours[truth == truth_name & scale == scale_name, ..keep],
             score_forecasts(hub, truth_name, offset)[, ..keep])
  # What would have gone out without review
  unreviewed <- merge(s, pairs[, .(week, location, model = default)],
                      by = c("week", "location", "model"))[, model := "Default, no review"]
  s <- rbind(s, unreviewed)
  # Leave out 12 July 2021, when the QRA failed and forecast zero everywhere
  s <- s[!week %in% pairs[group == "QRA failed everywhere", unique(week)]]
  s[, area := fifelse(location == "US", "US", "states")][]
}
always <- c("submitted", "Default, no review", "Rt", "Timeseries", "Case convolution",
            "mean", "median", "Hub baseline", "Hub ensemble")

# Forecasts that every model in `models` made, averaged over the horizons
common <- function(s, models) {
  x <- s[model %in% models]
  x <- x[, if (uniqueN(model) == length(models)) .SD, by = .(week, location, horizon)]
  x <- x[, .(wis = mean(wis), cover50 = mean(interval_coverage_50),
             cover95 = mean(interval_coverage_95)), by = .(area, week, location, model)]
  # Ratios need every score to be above zero
  x[, if (all(wis > 0)) .SD, by = .(area, week, location)]
}
against <- function(x) {
  ref <- dcast(x[model %like% "^Hub"], week + location ~ model, value.var = "wis")
  setnames(ref, c("week", "location", "baseline", "ensemble"))
  merge(x, ref, by = c("week", "location"))
}
summarise <- function(x, by) x[, .(
  forecasts = .N, mean_wis = mean(wis), median_wis = median(wis),
  total_vs_baseline = sum(wis) / sum(baseline), vs_baseline = gm(wis / baseline),
  vs_ensemble = gm(wis / ensemble), beat_baseline = mean(wis < baseline),
  beat_ensemble = mean(wis < ensemble), cover50 = mean(cover50),
  cover95 = mean(cover95)), by = by]

natural <- performance("latest")
all_weeks <- against(common(natural, always))
qra_weeks <- against(common(natural, c(always, "QRA")))
stopifnot(all_weeks[model == "Hub baseline", all(wis == baseline)])
save(rbind(summarise(all_weeks, c("area", "model"))[, set := "all weeks"],
           summarise(qra_weeks, c("area", "model"))[, set := "weeks with a QRA"]),
     "performance")

# Same comparison with other choices of truth and scale
save(rbindlist(lapply(list(list("first", NULL, "first-reported deaths"),
                           list("latest", 1, "log(x + 1)")), function(a) {
  x <- against(common(performance(a[[1]], a[[2]]), always))
  summarise(x[area == "states"], "model")[, .(check = a[[3]], model, forecasts,
    vs_baseline, vs_ensemble, beat_baseline)]
})), "performance-checks")

# --- When did each do well? -------------------------------------------------
directions <- read("data/directions.csv")[, .(week, location, models)]
seen <- function(h) deaths[, .(location, week = week_end + 2L - 7L * h, value = latest)]
observed <- merge(seen(1), seen(4), by = c("week", "location"), suffixes = c("1", "4"))
observed <- observed[value1 >= 0 & value4 >= 0]
observed[, observed := fcase(
  abs(value4 - value1) < 1 | abs(value4 - value1) < 0.1 * value1, "flat",
  value4 > value1, "rise", default = "fall")]
states <- all_weeks[area == "states"]
states <- merge(states, directions, by = c("week", "location"), all.x = TRUE)
states <- merge(states, observed[, .(week, location, observed)],
                by = c("week", "location"), all.x = TRUE)
states[, period := fcase(week < as.IDate("2021-07-01"), "February to June 2021",
                         week < as.IDate("2021-11-01"), "July to October 2021",
                         default = "November 2021 to March 2022")]
# An error changed the Rt model from 7 June 2021: see R/05-rt-turning.R
states[!is.na(models), era := paste0(models, fifelse(week < as.IDate("2021-06-07"),
                                                     ", before 7 June 2021", ", from 7 June 2021"))]
when <- function(column, split) states[!is.na(get(column)), .(
  split = split, forecasts = .N, vs_baseline = gm(wis / baseline),
  vs_ensemble = gm(wis / ensemble)), by = c(level = column, "model")]
save(rbind(when("observed", "what deaths did"), when("models", "our three models"),
           when("period", "period"), when("era", "our three models, by date")), "performance-when")
save(states[, .(vs_baseline = gm(wis / baseline), vs_ensemble = gm(wis / ensemble),
                forecasts = .N), by = .(week, model)], "performance-weekly")

# --- Multilevel model of performance ----------------------------------------
# Same forecasts for every model, so this adds how certain the differences are
fit_performance <- function(x, formula) {
  x <- copy(x)[model != "Default, no review"]
  x[, `:=`(y = log(wis), model = relevel(factor(model), "submitted"),
           forecast = paste(week, location))]
  lme4::lmer(formula, data = x, control = lme4::lmerControl(
    optimizer = "bobyqa", optCtrl = list(maxfun = 1e5)))
}
ratios <- function(fit, name) {
  e <- as.data.table(coef(summary(fit)), keep.rownames = "term")
  e[grepl("model", term), .(fit = name, term = sub("^model", "", term),
    ratio = exp(Estimate), low = exp(Estimate - 1.96 * `Std. Error`),
    high = exp(Estimate + 1.96 * `Std. Error`))]
}
# Differences between models may themselves vary by week and by state
f <- y ~ model + (1 | forecast) + (1 | location) + (1 | week) +
  (1 | model:location) + (1 | model:week)
sets <- c("all", "agree", "partly disagree", "opposed")
fits <- parallel::mclapply(sets, function(k) fit_performance(
  if (k == "all") states else states[models == k], f), mc.cores = 4)
save(rbindlist(Map(ratios, fits, sets)), "performance-multilevel")
main <- fits[[1]]
v <- as.data.table(lme4::VarCorr(main))
save(v[, .(grp, sd = sdcor)], "performance-variation")

# --- Where we did and did not swap ------------------------------------------
wide <- dcast(states[model %in% c("submitted", "Default, no review")],
              week + location + baseline + ensemble ~ model, value.var = "wis")
wide <- merge(wide, pairs[, .(week, location, group)], by = c("week", "location"))
wide[, choice := fcase(group == "state choice", "swapped",
                       group %like% "near miss", "near miss",
                       group %in% c("not discussed", "no effect"), "kept")]
save(wide[!is.na(choice), .(
  forecasts = .N, default_vs_ensemble = gm(`Default, no review` / ensemble),
  submitted_vs_ensemble = gm(submitted / ensemble),
  default_vs_baseline = gm(`Default, no review` / baseline),
  submitted_vs_baseline = gm(submitted / baseline),
  ensemble_vs_baseline = gm(ensemble / baseline),
  ensemble_median_wis = median(ensemble)), by = choice], "performance-by-choice")
