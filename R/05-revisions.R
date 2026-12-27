# Were the data behind a swapped forecast later revised? Not in the original
# analysis plan. Compares the last five weeks as seen each Monday with the final
# JHU file, for deaths and cases. Writes tables to data/supplement/.

source("R/comparisons.R")
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
read <- function(f) fread(f, colClasses = c(location = "character"))

final <- read("data/deaths.csv")[, .(location, week_end, latest)]
deaths <- merge(read("data/deaths-as-seen.csv"), final, by = c("location", "week_end"))
setnames(deaths, "deaths", "seen")
cases <- read("data/cases-as-seen.csv.gz")
setnames(cases, "cases", "seen")
both <- rbind(deaths[, what := "deaths"], cases[, what := "cases"], use.names = TRUE)
stopifnot(both[, .N, by = .(what, week, location)][, all(N == 5)])

# Revised: any change of at least one. Large: changes add up to more than a
# quarter of the final count, and at least 10. Spike: the highest week, as seen,
# was more than twice the median week.
signals <- both[, {
  change <- sum(abs(latest - seen))
  .(revised = change >= 1, large = change >= 10 & change > 0.25 * sum(pmax(latest, 0)),
    spike = (max(seen) + 1) / (median(pmax(seen, 0)) + 1) > 2,
    size = log(mean(pmax(seen, 0)) + 1))
}, by = .(what, week, location)]
signals <- merge(signals, pairs[state != "US", .(week, location, group, B, A)],
                 by = c("week", "location"))
signals <- signals[!group %in% c("QRA failed everywhere", "median everywhere",
                                 "no usable default")]
signals[, choice := fcase(group == "state choice", "swapped",
                          group %like% "near miss", "near miss", default = "kept")]

count <- function(x, by) x[, .(forecasts = .N, revised = sum(revised), large = sum(large),
                               spike = sum(spike)), by = by]
either <- signals[, .(what = "either", revised = any(revised), large = any(large),
                      spike = any(spike)), by = .(week, location, choice, B)]
long <- rbind(signals[, .(what, choice, B, revised, large, spike)],
              either[, .(what, choice, B, revised, large, spike)])
save(rbind(count(long, c("what", "choice"))[, reason := "all"],
           count(long[choice == "swapped"], c("what", "choice", "B"))[
             , .(what, choice, forecasts, revised, large, spike, reason = B)]),
     "revisions")

# Odds of a swap, comparing states of similar size within a week
# Large revisions of deaths are mostly in Ohio and Colorado, so also without them
fits <- CJ(what = c("deaths", "cases"), signal = c("revised", "large", "spike"),
           reasons = c("all swaps", "swaps where data were not mentioned",
                       "without Ohio and Colorado"), sorted = FALSE)
odds <- function(data_type, signal_type, reasons) {
  x <- signals[what == data_type]
  if (reasons == "without Ohio and Colorado") x <- x[!location %in% c("39", "08")]
  if (reasons == "swaps where data were not mentioned") x <- x[!(choice == "swapped" & B == "information")]
  x[, `:=`(swap = as.integer(choice == "swapped"), signal = as.integer(x[[signal_type]]))]
  fit <- lme4::glmer(swap ~ signal + size + (1 | week) + (1 | location), data = x,
                     family = binomial,
                     control = lme4::glmerControl(optimizer = "bobyqa"))
  e <- coef(summary(fit))["signal", ]
  data.table(what = data_type, signal = signal_type, reasons, forecasts = nrow(x), swaps = sum(x$swap),
             swaps_with_signal = x[, sum(swap * signal)], odds_ratio = exp(e[1]),
             low = exp(e[1] - 1.96 * e[2]), high = exp(e[1] + 1.96 * e[2]))
}
save(rbindlist(parallel::mcmapply(odds, fits$what, fits$signal, fits$reasons,
                                  SIMPLIFY = FALSE, mc.cores = 4)), "revisions-odds")
