# Why did Rt's forecasts turn downwards? Not in the original analysis plan.
# From 7 June 2021 the Rt model limited how many people could still be infected. The
# pull request (#112) says 20% of people were assumed protected. The code multiplied
# the population by 0.2, which leaves only 20% who could be infected.
# Writes tables to data/supplement/.

source("R/comparisons.R")
deaths <- fread("data/deaths.csv", colClasses = c(location = "character"))
save <- function(x, name) fwrite(x, sprintf("data/supplement/%s.csv", name))
changed <- as.IDate("2021-06-07")
infection_fatality <- 0.005 # as set in the Rt model

pop <- fread(source_file("data/state_pop.csv"), colClasses = c(state_code = "character"))
single <- c("Rt", "Timeseries", "Case convolution")
x <- forecasts[abs(quantile - 0.5) < 1e-6 & model %in% single & location != "US"]
x <- dcast(x, week + location + model ~ paste0("h", horizon), value.var = "value")
x[, period := fifelse(week < changed, "before 7 June 2021", "from 7 June 2021")]

# Infections implied by the 12 weeks of deaths the model was fitted to
past <- CJ(row = seq_len(nrow(x)), back = 0:11)
past[, `:=`(location = x$location[row], week_end = x$week[row] - 2L - 7L * back)]
past[deaths, n := i.latest, on = c("location", "week_end")]
x[, infected := past[, sum(n), keyby = row]$V1 / infection_fatality]
x[pop, pop := i.tot_pop, on = c(location = "state_code")]
stopifnot(!anyNA(x$infected), !anyNA(x$pop))
x[, used := infected / (pop * fifelse(week < changed, 1, 0.2))]
x[, used_as_intended := infected / (pop * fifelse(week < changed, 1, 0.8))]

# Forecasts that rose by over 5% into week 2, then fell by over 5% into week 4
growth <- function(from, to) log((to + 1) / (from + 1))
rising <- x[h1 >= 20 & growth(h1, h2) > 0.05]
rising[, turned := growth(h3, h4) < -0.05]
rising[, group := cut(used, c(-Inf, 0.1, 0.2, 0.3, Inf), c("under 10%", "10-20%", "20-30%", "over 30%"))]
tab <- function(d, by) d[, .(rising = .N, turned = sum(turned), median_used = median(used),
                             median_used_as_intended = median(used_as_intended)), keyby = by]
save(rbind(tab(rising, c("model", "period"))[, group := "all"],
           tab(rising[model == "Rt"], c("model", "period", "group"))), "rt-turning")

# How much of the conflict between models did this create? Carry on each Rt forecast's
# growth from week 1 to week 2, then compare directions again.
direction <- function(first, last) {
  change <- last - first
  fcase(abs(change) < 1 | abs(change) < 0.1 * first, "flat", change > 0, "rise", default = "fall")
}
x[, actual := direction(h1, h4)]
x[, steady := fifelse(model == "Rt", direction(h1, (h1 + 1) * exp(3 * growth(h1, h2)) - 1), actual)]
opposed <- function(d) any(d == "rise") & any(d == "fall")
conflict <- x[, if (.N == 3) .(opposed = opposed(actual), still = opposed(steady)),
              by = .(week, location, period)]
save(conflict[, .(forecasts = .N, opposed = sum(opposed), opposed_if_rt_kept_going = sum(still),
                  opposed_both = sum(opposed & still)), keyby = period], "rt-conflict")

# Swaps by agreement between models, before and after
directions <- fread("data/directions.csv", colClasses = c(location = "character"))
directions <- directions[default == "QRA" & location != "US" &
                           !group %in% c("QRA failed everywhere", "median everywhere")]
directions[, period := fifelse(week < changed, "before 7 June 2021", "from 7 June 2021")]
save(directions[, .(forecasts = .N, swapped = sum(group == "state choice"),
                    to_rt = sum(group == "state choice" & alternative == "Rt")),
                keyby = .(period, models)], "rt-swaps")
