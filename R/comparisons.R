# Which forecasts to compare: every choice and near miss, with its codes.
# Returns `pairs` (one row per decision) and `values` (submitted-format
# quantiles for the default and the alternative). Used by 03, 04 and 05.

library(data.table)
source("R/functions.R")

decisions <- fread("data/decisions.csv", colClasses = c(location = "character"))
reviewed <- fread("data/reviewed.csv")
codes <- fread("data/codes.csv")
forecasts <- merge(
  fread("data/forecasts.csv.gz", colClasses = c(location = "character")),
  fread("data/locations.csv", colClasses = c(location = "character")),
  by = "location")

pairs <- merge(decisions, reviewed[state != "all states"],
               by = c("week", "state"), all.x = TRUE)

# July 2021 weeks when the median was submitted everywhere
everywhere <- reviewed[state == "all states"]
pairs[everywhere, on = "week", `:=`(statement = i.statement)]
pairs <- merge(pairs, codes, by = c("statement", "week"), all.x = TRUE)

chose <- c("replaced", "replaced, hidden by slip")
pairs[, group := fcase(
  week %in% everywhere$week & no_default == "yes", "QRA failed everywhere",
  week %in% everywhere$week,                       "median everywhere",
  type %in% chose & largest_change < 1,            "no effect",
  type %in% chose & no_default %in% "yes",         "no usable default",
  type %in% chose & state == "US",                 "US choice",
  type %in% chose,                                 "state choice",
  role %in% "near miss" & suggested != "",         "near miss",
  role %in% "near miss",                           "near miss, no alternative",
  default = "not discussed")]
pairs[, default := reference]
pairs[, alternative := fcase(group == "near miss", suggested,
                             group == "median everywhere", "median",
                             default = submitted)]

# Decisions with no recorded reason count as "not stated"
pairs[group == "state choice" & is.na(statement), `:=`(A = "none", B = "none")]
pairs[, strength := fcase(marginal == "yes", "marginal", marginal == "no", "clear",
                          default = "not recorded")]

stopifnot(pairs[group == "state choice", .N] == 124,
          pairs[group == "US choice", .N] == 6,
          pairs[group == "no usable default", .N] == 5,
          pairs[group == "no effect", .N] == 1,
          pairs[group == "near miss", .N] == 37,
          pairs[group == "near miss, no alternative", .N] == 11)

# Quantiles as submitted, or as they would have been
as_submitted <- function(model_column, is_default) {
  p <- pairs[, .(week, location, model = get(model_column))]
  x <- merge(forecasts, p, by = c("week", "location", "model"))
  x[, value := finalise(value, quantile, population[1], truncate = is_default),
    by = .(week, location, horizon)]
  x[, .(week, location, horizon, quantile, value)]
}
values <- merge(as_submitted("default", TRUE), as_submitted("alternative", FALSE),
                by = c("week", "location", "horizon", "quantile"),
                suffixes = c("_default", "_alternative"))
