# Low confidence: how people weighted the models, why they doubted the default, and what
# a swap did to the message. Exploratory: designed after seeing scores (see
# analysis-plan.md). Writes tables to data/supplement/.

source("R/comparisons.R")
source("R/score-functions.R")
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
gm <- function(x) exp(mean(log(x)))
read <- function(f) fread(f, colClasses = c(location = "character"))
single <- c("Case convolution", "Rt", "Timeseries")
failed <- as.IDate("2021-07-12") # the QRA forecast zero everywhere
swaps <- pairs[group == "state choice"]

# --- 1. Weights: the QRA's, and people's -----------------------------------
# Only weeks when the QRA ran, was the default, and choices were made state by state
used <- pairs[default == "QRA" & !group %in% c("QRA failed everywhere", "median everywhere"),
              unique(week)]
weights <- dcast(fread("data/qra-weights.csv")[week %in% used], week ~ model, value.var = "weight")
stopifnot(weights[, all(abs(`Case convolution` + Rt + Timeseries - 1) < 0.01)])
chosen <- dcast(swaps[default == "QRA"], week ~ alternative, value.var = "state",
                fun.aggregate = length)
weekly <- merge(weights, chosen, by = "week", all.x = TRUE, suffixes = c("_weight", "_chosen"))
setnafill(weekly, fill = 0, cols = setdiff(names(weekly), "week"))
save(weekly, "weights-weekly")
w <- merge(swaps[default == "QRA", .(week, alternative)], weights, by = "week")
w[, weight := fcase(alternative == "Rt", Rt, alternative == "Timeseries", Timeseries,
                    alternative == "Case convolution", `Case convolution`)]
save(w[, .(swaps = .N, weeks = uniqueN(week), median_weight = median(weight),
           under_10 = sum(weight < 0.1)), keyby = alternative], "weights-chosen")

# --- 2. Likelihood in the words of PHIA's yardstick ------------------------
# How likely did each forecast make "more deaths in four weeks than in the latest week"?
words <- c("Remote chance", "Highly unlikely", "Unlikely", "Realistic possibility",
           "Likely", "Highly likely", "Almost certain")
# The yardstick leaves gaps between its ranges. Split each gap in the middle
cuts <- c(-Inf, 0.075, 0.225, 0.375, 0.525, 0.775, 0.925, Inf)
chance_above <- function(quantile, value, x) {
  o <- order(quantile); q <- quantile[o]; v <- cummax(value[o]); n <- length(v)
  if (x < v[1]) return(1 - q[1] / 2)
  if (x >= v[n]) return((1 - q[n]) / 2)
  i <- max(which(v <= x))
  1 - (q[i] + (q[i + 1] - q[i]) * (x - v[i]) / (v[i + 1] - v[i]))
}
seen <- read("data/deaths-as-seen.csv")[, .SD[which.max(week_end)], by = .(week, location)]
outcome <- deaths[, .(location, week = week_end + 2L - 28L, observed = latest)]
event <- merge(seen[, .(week, location, latest_seen = deaths)], outcome, by = c("week", "location"))
# With under five deaths in the latest week, "more" means little
event <- event[latest_seen >= 5 & observed >= 0][, rose := observed > latest_seen]
as_words <- function(x) {
  x <- merge(x, event, by = c("week", "location"))
  x <- x[, .(chance = chance_above(quantile, value, latest_seen[1])),
         by = .(week, location, model, latest_seen, observed, rose)]
  x[, word := factor(cut(chance, cuts, words), words)][]
}
four <- values[horizon == 4 & location != "US"]
said <- as_words(rbind(four[, .(week, location, model = "default", quantile, value = value_default)],
                       four[, .(week, location, model = "chosen", quantile, value = value_alternative)]))
said <- dcast(said, week + location + latest_seen + observed + rose ~ model,
              value.var = c("chance", "word"))
said <- merge(said, pairs[, .(week, location, state, group, default, alternative, B, statement)],
              by = c("week", "location"))
said[, `:=`(changed = word_default != word_chosen,
            reversed = (chance_default > 0.5) != (chance_chosen > 0.5),
            closer = abs(chance_chosen - rose) < abs(chance_default - rose),
            same = abs(chance_chosen - chance_default) < 0.01,
            less_certain = abs(chance_chosen - 0.5) < abs(chance_default - 0.5))]
swapped <- said[group == "state choice"]
save(swapped, "yardstick-swaps")
tab <- function(x) x[, .(swaps = .N, changed = sum(changed), reversed = sum(reversed),
  default_right = sum(reversed & (chance_default > 0.5) == rose),
  chosen_right = sum(reversed & (chance_chosen > 0.5) == rose), closer = sum(closer),
  less_certain = sum(less_certain), brier_default = mean((chance_default - rose)^2),
  brier_chosen = mean((chance_chosen - rose)^2))]
by_reason <- rbind(tab(swapped)[, B := "all"], swapped[, tab(.SD), by = B], use.names = TRUE)
save(by_reason, "yardstick-reasons")

# Did the words mean the same when our models agreed and when they did not?
directions <- read("data/directions.csv")[, .(week, location, models)]
kept <- said[!week %in% failed]
sent <- kept[, .(week, location, rose, word = word_chosen, chance = chance_chosen)]
# Where the default was kept, or only nearly swapped, the default is what was sent
near <- kept$group %like% "near miss"
sent[near, `:=`(word = kept$word_default[near], chance = kept$chance_default[near])]
sent <- merge(sent, directions, by = c("week", "location"))
save(rbind(sent[, .(models = "all", forecasts = .N, rose = mean(rose)), keyby = word],
           sent[, .(forecasts = .N, rose = mean(rose)), keyby = .(models, word)]),
     "yardstick-meaning")

# --- 3. Signs of low confidence that could be seen that Monday --------------
# One for each of PHIA's three reasons, using definitions already in the paper
spike <- function(file, column) {
  x <- read(file)[order(week_end)]
  x[, tail(.SD, 5), by = .(week, location)][
    , .(spike = (max(get(column)) + 1) / (median(pmax(get(column), 0)) + 1) > 2),
    by = .(week, location)] # as in R/05-revisions.R
}
information <- rbind(spike("data/deaths-as-seen.csv", "deaths"),
                     spike("data/cases-as-seen.csv.gz", "cases"))[
  , .(information = any(spike)), by = .(week, location)]
signs <- merge(directions, information, by = c("week", "location"))
signs <- merge(signs, weights[, .(week, rigour = pmax(`Case convolution`, Rt, Timeseries) > 0.9)],
               by = "week")
signs[, volatility := models == "opposed"]
signs <- merge(signs, pairs[default == "QRA" & !week %in% failed & location != "US" &
                              !group %in% c("median everywhere", "no usable default")],
               by = c("week", "location"))
signs[, count := information + rigour + volatility]

natural <- read("data/scores-models.csv.gz")[truth == "latest" & scale == "natural"]
hub <- score_forecasts(read("data/hub.csv.gz"), "latest")
mean_score <- function(x) x[, .(wis = mean(wis), cover50 = mean(interval_coverage_50),
                                cover95 = mean(interval_coverage_95)), by = .(week, location, model)]
scored <- rbind(mean_score(natural[model %in% c("QRA", "submitted")]), mean_score(hub))
scored <- merge(scored, scored[model == "Hub baseline", .(week, location, baseline = wis)],
                by = c("week", "location"))[wis > 0 & baseline > 0 & model != "Hub baseline"]
scored <- merge(scored, signs[, .(week, location, information, rigour, volatility, count)],
                by = c("week", "location"))
long <- melt(scored, measure.vars = c("information", "rigour", "volatility"),
             variable.name = "sign", value.name = "present")
save(rbind(long[, .(forecasts = .N, weeks = uniqueN(week), vs_baseline = gm(wis / baseline),
                    cover50 = mean(cover50), cover95 = mean(cover95)), keyby = .(model, sign, present)],
           scored[, .(sign = "count", forecasts = .N, weeks = uniqueN(week),
                      vs_baseline = gm(wis / baseline), cover50 = mean(cover50),
                      cover95 = mean(cover95)), keyby = .(model, present = count)]), "signs-performance")
fit <- function(m) {
  f <- lme4::lmer(log(wis / baseline) ~ information + rigour + volatility + (1 | week) +
                    (1 | location), data = scored[model == m])
  e <- as.data.table(coef(summary(f)), keep.rownames = "sign")[sign != "(Intercept)"]
  e[, .(model = m, sign = sub("TRUE", "", sign), ratio = exp(Estimate),
        low = exp(Estimate - 1.96 * `Std. Error`), high = exp(Estimate + 1.96 * `Std. Error`))]
}
save(rbindlist(lapply(c("QRA", "submitted", "Hub ensemble"), fit)), "signs-model")
# Did reviewers act on them, and did what they said match?
all <- melt(signs, id.vars = c("week", "location", "group", "B"),
            measure.vars = c("information", "rigour", "volatility"),
            variable.name = "sign", value.name = "present")
save(all[, .(forecasts = .N, swapped = sum(group == "state choice")), keyby = .(sign, present)],
     "signs-swapped")
save(all[group == "state choice", .(swaps = .N, present = sum(present)), keyby = .(B, sign)],
     "signs-said")

# --- 4. What else could we have done? ---------------------------------------
options <- merge(values, swaps[, .(week, location, B)], by = c("week", "location"))
options[, value_blend := (value_default + value_alternative) / 2]
options <- melt(options, id.vars = c("week", "location", "horizon", "quantile"),
                measure.vars = c("value_default", "value_alternative", "value_blend"),
                variable.name = "model")[, model := sub("value_", "", model)]
compare <- function(offset) {
  o <- mean_score(score_forecasts(options, "latest", offset))
  o <- merge(o, o[model == "default", .(week, location, default = wis)], by = c("week", "location"))
  o <- merge(o, swaps[, .(week, location, B)], by = c("week", "location"))
  out <- function(x) x[, .(swaps = .N, better = sum(wis < default), median = median(wis / default),
                           typical = gm(pmax(wis, 1e-9) / default), mean_wis = mean(wis),
                           cover50 = mean(cover50), cover95 = mean(cover95)), by = model]
  rbind(out(o)[, B := "all"], o[, out(.SD), by = B], use.names = TRUE)[
    , scale := if (is.null(offset)) "natural" else "log(x + 1)"][]
}
save(rbind(compare(NULL), compare(1)), "options-swaps")

# The QRA averages the models' intervals. Keeping the three models as separate, equally
# likely possibilities adds the disagreement between them
f <- forecasts[location != "US" & model %in% c(single, "QRA") & !week %in% failed]
f <- f[, if (uniqueN(model) == 4) .SD, by = .(week, location, horizon)]
f <- dcast(f, week + location + horizon + quantile ~ model, value.var = "value")
setorder(f, week, location, horizon, quantile)
separate <- function(q, x) {
  x <- apply(x, 2, cummax) + seq_along(q) * 1e-7
  g <- sort(as.vector(x))
  p <- rowMeans(apply(x, 2, function(v) approx(v, q, g, yleft = 0, yright = 1)$y))
  # Rounding removes the tiny steps added to separate tied values
  round(approx(cummax(p) + seq_along(p) * 1e-10, g, q, rule = 2)$y, 4)
}
f[, `Three separate` := separate(quantile, as.matrix(.SD)), by = .(week, location, horizon),
  .SDcols = single]
f <- melt(f[, .(week, location, horizon, quantile, QRA, `Three separate`)],
          id.vars = c("week", "location", "horizon", "quantile"), variable.name = "model")
f <- mean_score(score_forecasts(f[, model := as.character(model)], "latest"))
f <- merge(rbind(f, mean_score(hub[model == "Hub ensemble"])),
           mean_score(hub[model == "Hub baseline"])[, .(week, location, baseline = wis)],
           by = c("week", "location"))
f <- f[, if (.N == 3 && all(wis > 0 & baseline > 0)) .SD, by = .(week, location)]
f <- merge(f, directions, by = c("week", "location"))
out <- function(x) x[, .(forecasts = .N, mean_wis = mean(wis), vs_baseline = gm(wis / baseline),
                         cover50 = mean(cover50), cover95 = mean(cover95)), by = model]
save(rbind(out(f)[, models := "all"], f[, out(.SD), by = models], use.names = TRUE), "separate")
