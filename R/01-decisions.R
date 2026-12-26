# Rebuild every weekly decision: which forecast was the default, which was
# submitted, and whether that was a choice.
#
# Uses forecast values and logged replacements only. No scores.

library(data.table)
source("R/functions.R")

forecasts <- fread("data/forecasts.csv.gz", colClasses = c(location = "character"))
locations <- fread("data/locations.csv", colClasses = c(location = "character"))
logged <- fread("data/logged-replacements.csv")
forecasts <- merge(forecasts, locations, by = "location")

# --- The default -----------------------------------------------------------
# in_file:   what the script submitted wherever nobody made a change
# reference: what reviewers were judging against
# These differ on 22 and 29 March 2021. The script was switched to the median on
# 15 March, when the QRA failed, and not switched back until 5 April, while
# reviewers were judging against the QRA.
weeks <- unique(forecasts[, .(week)])
median_weeks <- as.IDate(c("2021-03-15", "2021-03-22", "2021-03-29"))
no_qra <- weeks[!week %in% forecasts[model == "QRA", unique(week)], week]
weeks[, in_file := fifelse(week %in% c(median_weeks, no_qra), "median", "QRA")]
weeks[, reference := in_file]
weeks[week %in% as.IDate(c("2021-03-22", "2021-03-29")), reference := "QRA"]

# Weeks when the median was submitted for nearly every state
all_state_weeks <- as.IDate(c("2021-07-12", "2021-07-19", "2021-07-26"))

# --- Match what was submitted to the candidates -----------------------------
submitted <- forecasts[model == "submitted",
                       .(week, location, horizon, quantile, submitted = value)]
candidate <- merge(forecasts[model != "submitted"], weeks, by = "week")
candidate[, value := finalise(value, quantile, population[1],
                              truncate = model[1] == in_file[1]),
          by = .(week, location, model, horizon)]

match <- merge(candidate, submitted, by = c("week", "location", "horizon", "quantile"))
match <- match[, .(largest_gap = max(abs(value - submitted)), n = .N),
               by = .(week, location, state, model, in_file, reference)]
match <- merge(match, logged, by = c("week", "state"), all.x = TRUE)

# Prefer the default, then the logged choice, when several candidates match
match[, priority := fcase(model == in_file, 1, model == logged, 2, default = 3)]
setorder(match, week, location, largest_gap, priority)
decisions <- match[, {
  exact <- .SD[largest_gap <= 1e-6][order(priority)]
  pick <- if (nrow(exact)) exact[1] else .SD[order(largest_gap)][1]
  .(submitted = pick$model, gap = pick$largest_gap)
}, by = .(week, location, state, in_file, reference, logged)]

# Largest change a choice made at any horizon and quantile, in weekly deaths,
# against what reviewers were judging. Below 1 means it changed nothing real.
ref <- candidate[model == reference,
                 .(week, location, horizon, quantile, ref = value)]
change <- merge(submitted, ref, by = c("week", "location", "horizon", "quantile"))
change <- change[, .(largest_change = max(abs(submitted - ref))),
                 by = .(week, location)]
decisions <- merge(decisions, change, by = c("week", "location"), all.x = TRUE)

# --- Classify ---------------------------------------------------------------
decisions[, type := fcase(
  week %in% all_state_weeks & submitted != in_file, "all states changed",
  submitted != in_file,                              "replaced",
  submitted != reference & !is.na(logged),           "replaced, hidden by slip",
  submitted != reference,                            "slip",
  default = "default kept")]

setorder(decisions, week, location)
fwrite(decisions, "data/decisions.csv")

# --- Report -----------------------------------------------------------------
cat("State-weeks:", nrow(decisions), "in", uniqueN(decisions$week), "weeks\n")
print(decisions[, .(n = .N, states = sum(location != "US"), US = sum(location == "US"),
                    weeks = uniqueN(week)), by = type])
cat("\nChosen instead:\n")
print(decisions[type == "replaced", .N, by = submitted][order(-N)])
cat("\nSubmitted file not matched exactly by any candidate:\n")
print(decisions[gap > 1e-6, .(week, state, submitted, gap)])
cat("\nLogged but not what was submitted:\n")
print(decisions[!is.na(logged) & logged != submitted & !week %in% all_state_weeks])
cat("\nChoices that changed nothing real (under 1 death everywhere):\n")
print(decisions[type %like% "replaced" & largest_change < 1,
                .(week, state, reference, submitted, largest_change)])
cat("\nReplaced but not logged:\n")
print(decisions[type == "replaced" & is.na(logged), .(week, state, submitted)])
