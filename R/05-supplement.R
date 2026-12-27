# Supplementary analyses and checks. See analysis-plan.md.
# Writes one small table per question to data/supplement/.

source("R/comparisons.R")
source("R/score-functions.R")
dir.create("data/supplement", showWarnings = FALSE)
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
gm <- function(x) exp(mean(log(x)))

read_scores <- function(f) fread(f, colClasses = c(location = "character"))
relative <- read_scores("data/relative-wis.csv")
by_model <- read_scores("data/scores-models.csv.gz")

# --- Do the results hold? ---------------------------------------------------
summarise <- function(x, check) {
  x <- x[!is.na(relative_wis)]
  overall <- x[, .(B = "all", n = .N, geometric_mean = gm(relative_wis),
                   median = median(relative_wis), better = mean(relative_wis < 1))]
  by_b <- x[, .(n = .N, geometric_mean = gm(relative_wis),
                median = median(relative_wis), better = mean(relative_wis < 1)), by = B]
  rbind(overall, by_b)[, check := check][]
}
coded <- fread("data/codes-round2.csv", colClasses = "character")
agreed <- coded[, .(same = uniqueN(B) == 1), by = statement][same == TRUE, statement]
blind <- coded[coder == "blind-1", .(statement, blind_B = B)]

for (g in c("state choice", "near miss")) {
  all <- relative[group == g]
  x <- all[truth == "latest" & scale == "natural"]
  b <- merge(x, blind, by = "statement", all.x = TRUE)
  b[!is.na(blind_B), B := blind_B]
  rebuilt <- as.IDate(c("2021-03-08", "2021-11-22"))
  checks <- rbind(
    summarise(x, "main"),
    summarise(all[truth == "first" & scale == "natural"], "first-reported deaths"),
    summarise(all[scale == "log(x + 0.01)"], "log(x + 0.01)"),
    summarise(all[scale == "log(x + 1)"], "log(x + 1)"),
    summarise(x[statement %in% agreed], "only statements all coders agreed on"),
    summarise(b, "blind model's codes"),
    summarise(x[week != as.IDate("2021-04-19")], "without 19 April 2021"),
    summarise(x[!week %in% rebuilt], "without rebuilt defaults"))
  save(checks, paste0("checks-", gsub(" ", "-", g)))
}

# --- Always submitting the median -------------------------------------------
natural <- by_model[truth == "latest" & scale == "natural"]
m <- dcast(natural[, .(wis = mean(wis)), by = .(week, location, model)],
           week + location ~ model, value.var = "wis")
m <- merge(m, pairs[, .(week, location, state, group, B, default)],
           by = c("week", "location"))
m[, default_wis := fifelse(default == "QRA", QRA, median)]
failed <- c("QRA failed everywhere", "no usable default")
strategies <- function(x) {
  x <- x[!is.na(default_wis) & default_wis > 0 & median > 0 & submitted > 0]
  long <- melt(x, measure.vars = c("submitted", "median"), variable.name = "strategy",
               value.name = "wis")
  long[, r := wis / default_wis]
  long[, .(n = .N, geometric_mean = gm(r), middle = median(r), better = mean(r < 1),
           worse = mean(r > 1)), by = strategy]
}
s <- m[state != "US" & !group %in% failed]
save(rbind(
  strategies(s[group == "state choice"])[, set := "state choices"],
  strategies(s[default == "QRA"])[, set := "all state forecasts when the QRA was the default"],
  strategies(s)[, set := "all state forecasts"]), "always-median")

# --- Coverage ---------------------------------------------------------------
choices <- read_scores("data/scores-choices.csv.gz")[truth == "latest" & scale == "natural"]
choices <- merge(choices, pairs[, .(week, location, group, A, B, strength)],
                 by = c("week", "location"))
cover <- function(x, by) x[, .(forecasts = .N, cover50 = mean(interval_coverage_50),
                               cover95 = mean(interval_coverage_95)), by = by]
save(rbind(cover(choices[, code := "all"], c("group", "code", "model")),
           cover(choices[group %in% c("state choice", "near miss")][, code := B],
                 c("group", "code", "model"))), "coverage-choices")

# --- Each model -------------------------------------------------------------
ref <- natural[model == "QRA", .(week, location, horizon, qra = wis)]
ok <- !natural$week %in% pairs[group == "QRA failed everywhere", unique(week)] &
  natural$location != "US"
versus <- merge(natural[ok], ref, by = c("week", "location", "horizon"))
one <- versus[, .(wis = mean(wis), qra = mean(qra)), by = .(week, location, model)]
save(merge(
  one[wis > 0 & qra > 0, .(n = .N, relative_to_qra = gm(wis / qra),
                           better_than_qra = mean(wis < qra)), by = model],
  versus[, .(cover50 = mean(interval_coverage_50), cover95 = mean(interval_coverage_95)),
         by = model], by = "model"), "models")

# --- Direction --------------------------------------------------------------
directions <- fread("data/directions.csv", colClasses = c(location = "character"))
seen <- function(h) deaths[, .(location, week = week_end + 2L - 7L * h, value = latest)]
observed <- merge(seen(1), seen(4), by = c("week", "location"), suffixes = c("1", "4"))
observed <- observed[value1 >= 0 & value4 >= 0]
observed[, observed := fcase(
  abs(value4 - value1) < 1 | abs(value4 - value1) < 0.1 * value1, "flat",
  value4 > value1, "rise", default = "fall")]
directions <- merge(directions, observed[, .(week, location, observed)],
                    by = c("week", "location"))
directions <- merge(directions, pairs[, .(week, location, single_models)],
                    by = c("week", "location"))
directions <- directions[default == "QRA" & !group %in% c(failed, "median everywhere")]
directions[, choice := fcase(group %in% c("state choice", "US choice"), "replaced",
                             group %like% "near miss", "near miss", default = "kept")]
who <- c("QRA", "mean", "median", "submitted", "Rt", "Timeseries", "Case convolution")
right <- function(x, set) x[, c(.(set = set, n = .N), lapply(.SD, function(v)
  mean(v == observed))), .SDcols = who]
save(rbind(right(directions, "all"),
           right(directions[choice == "replaced"], "replaced"),
           right(directions[choice == "near miss"], "near miss"),
           rbindlist(lapply(unique(directions$models), function(k)
             right(directions[models == k], paste("models", k)))),
           rbindlist(lapply(c("information", "rigour", "volatility", "none"), function(k)
             right(directions[choice == "replaced" & B == k], paste("replaced:", k)))),
           # Added after scoring: state choices where case convolution was doubted
           right(directions[group == "state choice" & single_models %like% "convolution"],
                 "replaced: case convolution doubted")),
     "direction-right")
save(directions[, .(n = .N, replaced = sum(choice == "replaced"),
                    near_miss = sum(choice == "near miss")), by = models],
     "direction-disagreement")

# --- Multilevel model: what made a replacement more likely? -----------------
qra <- forecasts[model == "QRA" & location != "US"]
qra[, quantile := round(quantile, 3)]
at <- function(h, p, name) setnames(
  qra[horizon == h & quantile == p, .(week, location, value)], "value", name)[]
x <- Reduce(function(a, b) merge(a, b, by = c("week", "location")),
            list(at(1, 0.5, "m1"), at(4, 0.5, "m4"), at(4, 0.025, "low"), at(4, 0.975, "high")))
recent <- fread("data/deaths-as-seen.csv", colClasses = c(location = "character"))
recent[, t := as.integer(week_end - (week - 2L)) / 7]
recent[, y := log(pmax(deaths, 0) + 1)]
trend <- recent[t >= -3, {
  fit <- .lm.fit(cbind(1, t), y)$coefficients
  .(trend4 = fit[1] + 4 * fit[2], last = y[t == 0])
}, by = .(week, location)]
x <- merge(x, trend, by = c("week", "location"))
x <- merge(x, unique(directions[, .(week, location, models)]), by = c("week", "location"))
x <- merge(x, pairs[!group %in% c(failed, "median everywhere") & default == "QRA",
                    .(week, location, state, group)], by = c("week", "location"))
x[, `:=`(replaced = as.integer(group == "state choice"),
         width = log((high + 1) / (low + 1)), jump = abs(log(m1 + 1) - last),
         change = abs(log((m4 + 1) / (m1 + 1))), off_trend = abs(log(m4 + 1) - trend4))]
z <- c("width", "jump", "change", "off_trend")
x[, (z) := lapply(.SD, function(v) as.numeric(scale(v))), .SDcols = z]
x[, models := factor(models, c("agree", "partly disagree", "opposed"))]
fit <- lme4::glmer(replaced ~ width + jump + change + off_trend + models +
                     (1 | state) + (1 | week), data = x, family = binomial,
                   control = lme4::glmerControl(optimizer = "bobyqa"))
est <- as.data.table(coef(summary(fit)), keep.rownames = "term")
save(est[, .(term, odds_ratio = exp(Estimate), low = exp(Estimate - 1.96 * `Std. Error`),
             high = exp(Estimate + 1.96 * `Std. Error`), forecasts = nrow(x),
             replaced = sum(x$replaced))], "multilevel")
v <- as.data.table(lme4::VarCorr(fit))
save(v[, .(grp, sd = sdcor)], "multilevel-variation")
# The same pattern in plain counts: quarters of steepness, relative width and size
quarter <- function(v) cut(rank(v, ties.method = "first"), 4, labels = 1:4)
x[, `:=`(steepness = quarter(change), relative_width = quarter(width),
         size = as.numeric(scale(last)), size_quarter = quarter(last))]
# Added after seeing the planned model: swaps were more common at both ends of
# relative width, which a straight line hides, and in states with more deaths,
# where relative width is smaller
x[, width_group := factor(fcase(relative_width == 1, "narrowest quarter",
                                relative_width == 4, "widest quarter",
                                default = "middle half"),
                          c("middle half", "narrowest quarter", "widest quarter"))]
fuller <- lme4::glmer(replaced ~ width_group + size + jump + change + off_trend + models +
                        (1 | state) + (1 | week), data = x, family = binomial,
                      control = lme4::glmerControl(optimizer = "bobyqa"))
est <- as.data.table(coef(summary(fuller)), keep.rownames = "term")
v <- as.data.table(lme4::VarCorr(fuller))
save(est[, .(term, odds_ratio = exp(Estimate), low = exp(Estimate - 1.96 * `Std. Error`),
             high = exp(Estimate + 1.96 * `Std. Error`), sd_state = v[grp == "state", sdcor],
             sd_week = v[grp == "week", sdcor], aic = AIC(fuller), aic_planned = AIC(fit),
             forecasts = nrow(x), weeks = uniqueN(x$week))], "multilevel-fuller")
save(rbindlist(lapply(c("steepness", "relative_width", "size_quarter", "models"), function(k)
  x[, .(measure = k, forecasts = .N, replaced = sum(replaced),
        weeks = uniqueN(x$week)), keyby = .(level = as.character(get(k)))])),
  "multilevel-counts")

# --- Submissions before the settled phase -----------------------------------
if (nzchar(Sys.getenv("COVID_US_FORECASTS"))) {
  files <- list.files(file.path(Sys.getenv("COVID_US_FORECASTS"), "submissions/submitted"),
                      "^20.*ensemble1.csv$", full.names = TRUE)
  dates <- as.IDate(substr(basename(files), 1, 10))
  early <- rbindlist(lapply(files[dates < first_week], function(f) {
    e <- fread(f, colClasses = c(location = "character"))
    e <- e[type == "quantile" & grepl("wk ahead inc death", target)]
    d <- as.IDate(substr(basename(f), 1, 10))
    # Some files rounded two quantile labels to two decimal places
    if (!any(abs(e$quantile - 0.025) < 1e-6)) {
      e[abs(quantile - 0.03) < 1e-6 | abs(quantile - 0.02) < 1e-6, quantile := 0.025]
      e[abs(quantile - 0.98) < 1e-6 | abs(quantile - 0.97) < 1e-6, quantile := 0.975]
    }
    e[, .(week = d + fifelse(wday(d) == 1, 1L, 0L), location, model = "submitted",
          horizon = as.integer(substr(target, 1, 1)), quantile, value = as.numeric(value),
          target_end_date = as.IDate(target_end_date))]
  }))
  early <- early[horizon %in% 1:4]
  stopifnot(early[, all(target_end_date == week - 2L + 7L * horizon)])
  scored <- score_forecasts(early[, !"target_end_date"], "latest")
  fwrite(scored[, .(week, location, horizon, wis, overprediction, underprediction,
                    dispersion, interval_coverage_50, interval_coverage_95)],
         "data/scores-early.csv")
  late <- natural[model == "submitted"]
  phase <- function(s, name) s[, .(phase = name, weeks = uniqueN(week), forecasts = .N,
    mean_wis = mean(wis), cover50 = mean(interval_coverage_50),
    cover95 = mean(interval_coverage_95), over = sum(overprediction) / sum(wis),
    under = sum(underprediction) / sum(wis), dispersion = sum(dispersion) / sum(wis)),
    by = .(area = fifelse(location == "US", "US", "states"))]
  save(rbind(phase(scored, "June 2020 to 15 February 2021"),
             phase(late, "22 February 2021 to 7 March 2022")), "earlier-submissions")
}
