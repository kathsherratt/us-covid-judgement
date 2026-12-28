# Figures for the paper. Reads results only.

library(data.table)
library(ggplot2)

ink <- "#191919"; muted <- "#666666"; grid <- "#e6e6e6"
reasons <- c(information = "Faulty data", rigour = "Doubt about a model",
             volatility = "Volatile epidemic", none = "Not stated")
hue <- c("Faulty data" = "#257de0", "Doubt about a model" = "#f47230",
         "Volatile epidemic" = "#00b894", "Not stated" = "#8c8c8c")
theme_set(theme_minimal(base_size = 10) + theme(
  panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = grid, linewidth = 0.3),
  axis.text = element_text(colour = muted), axis.title = element_text(colour = muted, size = 9),
  strip.text = element_text(colour = ink, face = "bold", hjust = 0),
  plot.title = element_text(colour = ink, face = "bold", size = 10),
  plot.title.position = "plot", legend.position = "top", legend.justification = "left",
  legend.title = element_blank(), legend.key.size = unit(3.5, "mm"), legend.text = element_text(colour = ink),
  plot.background = element_rect(fill = "white", colour = NA)))
name_reason <- function(b) factor(reasons[b], reasons)
read <- function(f) fread(f, colClasses = c(location = "character"))
relative <- read("data/relative-wis.csv")[truth == "latest" & scale == "natural"]
changes <- read("data/changes.csv")
single <- c("Rt", "Case convolution", "Timeseries")
forecasts <- read("data/forecasts.csv.gz")[location == "US" & model %in% c("submitted", single)]
deaths <- read("data/deaths.csv")[location == "US"]

# Stack plots of the same width without another package
stack_plots <- function(plots, heights, file, width, height, align_after = 0) {
  png(file, width = width, height = height, units = "in", res = 200)
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    length(plots), 1, heights = grid::unit(heights, "null"))))
  g <- lapply(plots, ggplotGrob)
  # Line up the left edge of the panels
  left <- sapply(g, function(x) {
    p <- grepl("^panel", x$layout$name)
    if (any(p) && ncol(x) > 5) min(x$layout$l[p]) - 1 else 0
  })
  lined <- which(left > 0 & seq_along(g) > align_after)
  w <- do.call(grid::unit.pmax, lapply(g[lined], function(x) x$widths[seq_len(min(left[lined]))]))
  for (i in lined) g[[i]]$widths[seq_len(min(left[lined]))] <- w
  for (i in seq_along(g)) {
    grid::pushViewport(grid::viewport(layout.pos.row = i))
    grid::grid.draw(g[[i]])
    grid::popViewport()
  }
  invisible(dev.off())
}

# --- Figure 1: the weekly review, US deaths, and choices made ---------------
steps <- data.table(x = 1:5, label = c(
  "Three models\nwith different\nassumptions", "Three ensembles\nmean, median,\nQRA",
  "Default\nQRA for every\nstate", "Weekly review\nKeep, or swap\nin a state",
  "Submitted\nto the US\nForecast Hub"))
flow <- ggplot(steps, aes(x, 0)) +
  geom_segment(data = steps[x < 5], aes(x = x + 0.42, xend = x + 0.57, yend = 0),
               arrow = arrow(length = unit(1.6, "mm"), type = "closed"), colour = muted) +
  geom_tile(aes(fill = x == 4), width = 0.82, height = 1, colour = "white") +
  geom_text(aes(label = label), size = 2.7, colour = ink, lineheight = 0.95) +
  scale_fill_manual(values = c("#f0f0f0", "#cfe2fa"), guide = "none") +
  coord_cartesian(xlim = c(0.6, 5.4), clip = "off") +
  labs(title = "a. What happened each Monday") + theme_void(base_size = 10) +
  theme(plot.title = element_text(colour = ink, face = "bold", size = 10,
                                  margin = margin(b = 6)), plot.title.position = "plot",
        plot.margin = margin(5, 5, 8, 5))

forecasts[, `:=`(week_end = week - 2L + 7L * horizon, quantile = round(quantile, 3))]
shown <- seq(as.IDate("2021-02-22"), as.IDate("2022-03-07"), by = 28)
fan <- dcast(forecasts[week %in% shown & model == "submitted" & quantile %in% c(0.025, 0.975)],
             week + week_end ~ paste0("q", quantile * 1000), value.var = "value")
paths <- forecasts[week %in% shown & model %in% single & quantile == 0.5]
span <- as.IDate(c("2021-02-15", "2022-04-04"))
line_hue <- c("Rt" = "#257de0", "Case convolution" = "#f47230", "Timeseries" = "#00b894",
              "Reported deaths" = ink)
us <- ggplot(fan, aes(week_end, group = week)) +
  geom_ribbon(aes(ymin = q25, ymax = q975, fill = "Submitted, 95% interval")) +
  geom_line(data = deaths[week_end %between% span], aes(week_end, latest,
            colour = "Reported deaths"), inherit.aes = FALSE, linewidth = 0.7) +
  geom_line(data = paths, aes(week_end, value, colour = model, group = paste(week, model)),
            linewidth = 0.7) +
  scale_fill_manual(values = c("Submitted, 95% interval" = "#e3e3e3")) +
  scale_colour_manual(values = line_hue, breaks = names(line_hue)) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(limits = span, date_breaks = "2 months", date_labels = "%b %Y") +
  coord_cartesian(ylim = c(0, 32000)) +
  labs(title = "b. Weekly US deaths, with each model's median forecast every fourth week",
       x = NULL, y = NULL)

made <- changes[group %in% c("state choice", "US choice"), .N, by = week]
count <- ggplot(made, aes(week, N)) +
  geom_col(width = 5, fill = "#257de0") +
  annotate("text", x = as.IDate("2021-07-19"), y = 9.5, size = 2.6, colour = muted,
           label = "Median submitted\neverywhere, three weeks", lineheight = 0.95) +
  annotate("segment", x = as.IDate("2021-07-09"), xend = as.IDate("2021-07-29"),
           y = 6.4, yend = 6.4, colour = muted) +
  scale_x_date(limits = span, date_breaks = "2 months", date_labels = "%b %Y") +
  labs(title = "c. Forecasts swapped each week", x = NULL, y = NULL)
stack_plots(list(flow, us, count), c(1.15, 2.8, 1.5), "figures/fig1.png", 7, 6.6,
            align_after = 1)

# --- Figure 2: how each option tended to miss -------------------------------
side <- c("Too high" = "#f47230", "Too low" = "#257de0")
option_name <- c(Rt = "Rt", "Case convolution" = "Case convolution", Timeseries = "Timeseries",
                 mean = "Mean", median = "Median", QRA = "QRA (default)")
misses <- fread("data/supplement/options-misses.csv")[scale == "log(x + 1)" & model %in% names(option_name) &
                                                        phase %in% c("fell", "rose")]
count_phase <- unique(misses[, .(phase, forecasts)])
phase_name <- setNames(sprintf("%s (%d forecasts)", c("Deaths then fell", "Deaths then rose"),
                               count_phase[match(c("fell", "rose"), phase), forecasts]), c("fell", "rose"))
misses <- melt(misses, id.vars = c("phase", "model"), measure.vars = c("overprediction", "underprediction"))
misses[, `:=`(name = factor(option_name[model], rev(option_name)), phase = factor(phase_name[phase], phase_name),
              kind = factor(fifelse(variable == "overprediction", "Too high", "Too low"), names(side)),
              x = fifelse(variable == "overprediction", value, -value))]
options_plot <- ggplot(misses, aes(x, name, fill = kind)) +
  geom_col(width = 0.68) + geom_vline(xintercept = 0, colour = muted, linewidth = 0.3) +
  geom_hline(yintercept = 3.5, colour = grid, linewidth = 0.4) +
  scale_fill_manual(values = side, breaks = c("Too low", "Too high")) +
  scale_x_continuous(breaks = c(-0.3, -0.15, 0, 0.15, 0.3), labels = c("0.3", "0.15", "0", "0.15", "0.3")) +
  facet_wrap(~phase, nrow = 1) +
  labs(x = "Average penalty for being too low (left) or too high (right)", y = NULL) +
  theme(panel.grid.major.y = element_blank(), panel.spacing = unit(14, "pt"),
        legend.box.spacing = unit(2, "pt"), legend.margin = margin(0, 0, 0, 0))
ggsave("figures/fig2.png", options_plot, width = 7.2, height = 2.9, dpi = 200)

# --- Figure 3: what prompted a swap -----------------------------------------
terms <- c(modelsopposed = "Models opposed (vs agree)",
           "modelspartly disagree" = "Models partly disagree (vs agree)",
           size = "More recent deaths*", change = "Steeper forecast*",
           jump = "Bigger jump from latest data*", off_trend = "Further from recent trend*",
           "width_groupnarrowest quarter" = "Narrowest forecasts (vs middle half)",
           "width_groupwidest quarter" = "Widest forecasts (vs middle half)")
odds <- fread("data/supplement/multilevel-fuller.csv")[term != "(Intercept)"]
odds[, name := factor(terms[term], rev(terms))]
stopifnot(!anyNA(odds$name))
forest <- ggplot(odds, aes(odds_ratio, name)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_segment(aes(x = low, xend = high, yend = name), colour = "#257de0", linewidth = 0.8) +
  geom_point(size = 2.8, colour = "#257de0") +
  scale_x_log10(breaks = c(0.5, 1, 2, 5, 10)) +
  labs(x = "Odds ratio for a swap, with 95% interval (above 1: more likely). *Per standard deviation", y = NULL)
ggsave("figures/fig3.png", forest, width = 7.2, height = 3, dpi = 200)

# --- Figure 4: detection and correction -------------------------------------
tenths <- fread("data/supplement/detection-tenths.csv")
all_tenths <- tenths[, .(swapped = sum(swapped), forecasts = sum(forecasts)), by = tenth]
tenths <- merge(tenths[, .(tenth, kind = factor(kind, c("too high", "neither", "too low"), c("Too high", "Neither", "Too low")), swapped)],
                all_tenths[, .(tenth, forecasts)], by = "tenth")
detection <- ggplot(tenths, aes(tenth, swapped / forecasts)) +
  geom_col(aes(fill = kind), width = 0.8, colour = "white", linewidth = 0.3) +
  geom_hline(yintercept = all_tenths[, sum(swapped) / sum(forecasts)], colour = muted,
             linewidth = 0.3, linetype = "22") +
  annotate("text", x = 5.5, y = all_tenths[, sum(swapped) / sum(forecasts)] + 0.006, vjust = 0,
           label = "All forecasts", size = 2.8, colour = muted) +
  geom_text(data = all_tenths[tenth %in% c(1, 10)], aes(label = sprintf("%d of %d", swapped, forecasts)),
            vjust = -0.5, size = 2.9, colour = ink) +
  scale_fill_manual(values = c(side, Neither = "#8c8c8c"), breaks = c("Too low", "Too high", "Neither")) +
  scale_x_continuous(breaks = c(1, 10), labels = c("Best tenth", "Worst tenth")) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.31), expand = expansion(add = 0)) +
  labs(title = "a. Detection: share of defaults swapped, from best to worst against the Hub ensemble",
       x = NULL, y = NULL) + theme(panel.grid.major.x = element_blank())

# Each swap: where the default was, and where its replacement ended up
moved <- read("data/supplement/correction-each.csv")[phase != "flat"]
edge <- 16
clamp <- function(miss) pmin(pmax(exp(miss), 1 / edge), edge)
moved[, `:=`(from = clamp(miss_default), to = clamp(miss_chosen),
             ended = factor(fifelse(miss_chosen > 0, "Too high", "Too low"), names(side)))]
moved[order(miss_default), place := seq_len(.N), by = phase]
count_moved <- moved[, .N, by = phase]
moved_name <- setNames(sprintf("%s (%d swaps)", c("Deaths then fell", "Deaths then rose"),
                               count_moved[match(c("fell", "rose"), phase), N]), c("fell", "rose"))
moved[, phase := factor(moved_name[phase], moved_name)]
correction <- ggplot(moved, aes(y = place)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.4) +
  geom_segment(aes(x = from, xend = to, yend = place), colour = "#bdbdbd", linewidth = 0.4) +
  geom_point(aes(from), shape = 21, fill = "white", colour = "#8c8c8c", size = 1.3, stroke = 0.5) +
  geom_point(aes(to, colour = ended), size = 1.7) +
  scale_colour_manual(values = side, guide = "none") +
  scale_x_log10(breaks = c(1 / 16, 1 / 4, 1, 4, 16), labels = c("1/16", "1/4", "Right", "4x", "16x"),
                limits = c(1 / edge, edge)) +
  scale_y_continuous(breaks = NULL) + facet_wrap(~phase, nrow = 1, scales = "free_y") +
  labs(title = "b. Correction: from the default (open circle) to our replacement (filled)",
       x = "Forecast, relative to reported deaths", y = NULL) + theme(panel.spacing = unit(14, "pt"))
stack_plots(list(detection, correction), c(2.5, 3.7), "figures/fig4.png", 7.2, 6.4)

# --- Supplement: our replacement against our median -------------------------
picks <- read("data/supplement/correction-swaps.csv")[alternative != "median"]
picks[, ratio := chosen / median]
n_pick <- picks[, .(text = sprintf("%d of %d", sum(ratio < 1), .N), n = .N), by = alternative]
in_order <- n_pick[order(n), alternative]
picks[, alternative := factor(alternative, in_order)]
n_pick[, alternative := factor(alternative, in_order)]
name_pick <- c(Rt = "Rt", mean = "Mean of the three", "Case convolution" = "Case convolution",
               Timeseries = "Timeseries")
against_median <- ggplot(picks, aes(ratio, alternative)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_point(size = 2, alpha = 0.6, colour = "#257de0",
             position = position_jitter(height = 0.18, width = 0, seed = 1)) +
  geom_text(data = n_pick, aes(x = 16, label = text), hjust = 1, size = 2.9, colour = ink) +
  annotate("text", x = 16, y = 4.75, label = "Beat our median", hjust = 1, size = 2.8, colour = muted) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4), labels = c("0.1", "0.25", "0.5", "1", "2", "4"),
                limits = c(min(picks$ratio) * 0.95, 16)) +
  scale_y_discrete(labels = name_pick, expand = expansion(add = c(0.5, 0.95))) +
  labs(x = "WIS relative to our median (below 1: our replacement was better)", y = NULL) +
  theme(panel.grid.major.y = element_blank())
ggsave("figures/figS8.png", against_median, width = 7.2, height = 2.7, dpi = 200)

# --- Supplement: how the QRA and people weighted the three models -----------
weights <- fread("data/supplement/weights-weekly.csv")
model_hue <- line_hue[single]
qra_span <- as.IDate(c("2021-02-15", "2021-11-29"))
long <- melt(weights, id.vars = "week", measure.vars = paste0(single, "_weight"),
             variable.name = "model", value.name = "weight")
long[, model := factor(sub("_weight", "", model), single)]
by_qra <- ggplot(long, aes(week, weight, fill = model)) +
  geom_col(width = 6.2, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = model_hue) +
  scale_y_continuous(labels = scales::percent, breaks = c(0, 0.5, 1)) +
  scale_x_date(limits = qra_span, date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "a. The QRA: weight on each model, from past performance", x = NULL, y = NULL) +
  annotate("text", x = as.IDate("2021-07-19"), y = 0.5, label = "QRA\nnot used", size = 2.5,
           colour = muted, lineheight = 0.95)
picked <- melt(weights[, .(week, Rt = Rt_chosen, `Case convolution` = `Case convolution_chosen`,
                           Timeseries = Timeseries_chosen, `All three (mean or median)` = mean + median)],
               id.vars = "week", variable.name = "model", value.name = "swaps")
picked[, model := factor(model, c(single, "All three (mean or median)"))]
by_people <- ggplot(picked[swaps > 0], aes(week, swaps, fill = model)) +
  geom_col(width = 6.2, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(model_hue, "All three (mean or median)" = "#8c8c8c"), drop = FALSE) +
  scale_x_date(limits = qra_span, date_breaks = "1 month", date_labels = "%b %Y") +
  labs(title = "b. People: which forecast they swapped to, number of states", x = NULL, y = NULL)
stack_plots(list(by_qra, by_people), c(1, 1), "figures/figS6.png", 7, 5)

# --- Supplement: what a swap did to the message, by reason for doubt --------
words <- c("Remote chance", "Highly unlikely", "Unlikely", "Realistic possibility",
           "Likely", "Highly likely", "Almost certain")
cuts <- c(0, 0.075, 0.225, 0.375, 0.525, 0.775, 0.925, 1)
said <- read("data/supplement/yardstick-swaps.csv")
said[, `:=`(id = .I, reason = name_reason(B),
            result = factor(fcase(same, "No real change", closer, "Closer to what happened",
                                  default = "Further from it"),
                            c("Closer to what happened", "Further from it", "No real change")))]
lines <- melt(said, id.vars = c("id", "reason", "result"),
              measure.vars = c("chance_default", "chance_chosen"), value.name = "chance")
lines[, x := fifelse(variable == "chance_default", 0, 1)]
bands <- data.table(low = head(cuts, -1), high = tail(cuts, -1), shade = seq_along(words) %% 2 == 1)
count_label <- said[, .(text = sprintf("%d swaps,\n%d reversed", .N, sum(reversed))), by = reason]
message <- ggplot(lines, aes(x, chance)) +
  geom_rect(data = bands[shade == TRUE], aes(xmin = -Inf, xmax = Inf, ymin = low, ymax = high),
            inherit.aes = FALSE, fill = "#f2f2f2") +
  geom_hline(yintercept = 0.5, colour = muted, linewidth = 0.3, linetype = "22") +
  geom_line(aes(group = id, colour = result), alpha = 0.55, linewidth = 0.5) +
  geom_point(aes(colour = result), size = 1.2, alpha = 0.7) +
  geom_text(data = count_label, aes(0.5, 1.1, label = text), inherit.aes = FALSE, size = 2.7,
            colour = muted, lineheight = 0.95) +
  scale_colour_manual(values = c("#257de0", "#f47230", "#8c8c8c")) +
  scale_x_continuous(breaks = 0:1, labels = c("Default", "Swap"), expand = expansion(add = 0.18)) +
  scale_y_continuous(breaks = (head(cuts, -1) + tail(cuts, -1)) / 2, labels = words,
                     limits = c(0, 1.16), expand = expansion(add = 0.01)) +
  facet_wrap(~reason, nrow = 1) + labs(x = NULL, y = NULL) +
  theme(panel.grid.major = element_blank(), panel.spacing = unit(9, "pt"))
ggsave("figures/figS7.png", message, width = 7.2, height = 4.4, dpi = 200)

# --- Supplement: performance against the Hub baseline -----------------------
grey <- "#8c8c8c"
weekly <- fread("data/supplement/performance-weekly.csv")[model %in% c("submitted", "Hub ensemble")]
weekly[, model := factor(model, c("submitted", "Hub ensemble"), c("Our submission", "Hub ensemble"))]
over_time <- ggplot(weekly, aes(week, vs_baseline, colour = model)) +
  geom_hline(yintercept = 1, colour = muted, linewidth = 0.3) +
  annotate("text", x = as.IDate("2021-02-22"), y = 1.05, label = "Hub baseline", hjust = 0,
           vjust = 0, size = 2.8, colour = muted) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("Our submission" = "#257de0", "Hub ensemble" = ink)) +
  scale_y_continuous(limits = c(0.35, 1.4), breaks = c(0.4, 0.6, 0.8, 1, 1.2, 1.4)) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y") +
  labs(title = "a. Typical state forecast each week: WIS relative to the baseline",
       x = NULL, y = NULL)

overall <- fread("data/supplement/performance.csv")[area == "states" & set == "all weeks",
  .(level = "all", model, vs_baseline)]
when <- rbind(overall, fread("data/supplement/performance-when.csv")[
  split == "our three models", .(level, model, vs_baseline)])
when <- when[model != "Hub baseline"]
order <- when[level == "all"][order(-vs_baseline), model]
name_model <- function(m) fcase(m == "submitted", "Our submission",
                                m %in% c("mean", "median"), paste("Our", m),
                                m == "Default, no review", "Our default, no review",
                                default = m)
when[, `:=`(name = factor(name_model(model), name_model(order)),
            kind = fcase(model == "submitted", "a", model == "Hub ensemble", "b", default = "c"),
            level = factor(level, c("all", "agree", "partly disagree", "opposed"),
                           c("All forecasts", "Models agree", "Partly disagree", "Opposed")))]
by_model <- ggplot(when, aes(vs_baseline, name, colour = kind)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_point(size = 2.6) +
  geom_text(aes(label = sprintf("%.2f", vs_baseline)), colour = ink, size = 2.6, vjust = -0.9) +
  scale_colour_manual(values = c(a = "#257de0", b = ink, c = grey), guide = "none") +
  scale_x_continuous(limits = c(0.5, 1.4), breaks = c(0.6, 1, 1.4)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  facet_wrap(~level, nrow = 1) +
  labs(title = "b. By model, and by whether our three models agreed on direction",
       x = "Typical WIS relative to the Hub baseline (below 1: better)", y = NULL)
stack_plots(list(over_time, by_model), c(2.1, 3), "figures/figS1.png", 7.6, 6.2)

# --- Supplement: whether each swap helped -----------------------------------
swaps <- relative[group %in% c("state choice", "near miss")]
swaps[, set := factor(group, c("near miss", "state choice"),
                      c("Near miss: suggested, not made", "Swapped"))]
mid <- swaps[, .(relative_wis = median(relative_wis), n = .N,
                 better = sum(relative_wis < 1)), by = set]
helped <- ggplot(swaps, aes(pmax(relative_wis, 0.01), set)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_point(size = 1.8, alpha = 0.6, colour = "#257de0",
             position = position_jitter(height = 0.22, width = 0, seed = 1)) +
  geom_point(data = mid, aes(relative_wis), shape = "|", size = 10, colour = ink) +
  geom_text(data = mid, aes(x = 60, label = sprintf("%d of %d\nbetter", better, n)),
            colour = ink, size = 2.9, hjust = 1, lineheight = 0.95) +
  scale_x_log10(breaks = c(0.01, 0.1, 1, 10), labels = c("<0.01", "0.1", "1", "10"),
                limits = c(0.009, 70)) +
  labs(x = "Relative WIS (below 1: changing was better). Line shows the median",
       y = NULL)
ggsave("figures/figS2.png", helped, width = 7.2, height = 2.2, dpi = 200)

# --- Supplement: change in level and width, by reason -----------------------
two <- changes[group == "state choice"]
two[, reason := name_reason(B)]
floor2 <- 0.01
label <- two[, .(text = sprintf("%d of %d narrower", sum(width95 < 1), .N)), by = reason]
fig2 <- ggplot(two, aes(pmax(level, floor2), pmax(width95, floor2), colour = reason)) +
  geom_hline(yintercept = 1, colour = muted, linewidth = 0.3) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_abline(slope = 1, linetype = "dashed", colour = muted, linewidth = 0.3) +
  geom_point(size = 2, alpha = 0.75) +
  geom_text(data = label, aes(x = floor2, y = 12, label = text), hjust = 0, size = 3,
            colour = ink, inherit.aes = FALSE) +
  scale_x_log10(breaks = c(0.01, 0.1, 1, 10), labels = c("<0.01", "0.1", "1", "10")) +
  scale_y_log10(breaks = c(0.01, 0.1, 1, 10), labels = c("<0.01", "0.1", "1", "10")) +
  scale_colour_manual(values = hue, guide = "none") + facet_wrap(~reason, nrow = 1) +
  coord_equal(xlim = c(0.01, 12), ylim = c(0.01, 14)) +
  labs(x = "Level: chosen forecast divided by default", y = "Width of 95% interval:\nchosen divided by default")
ggsave("figures/figS3.png", fig2, width = 7.6, height = 2.45, dpi = 200)

# --- Supplement: relative WIS and its components, by reason -----------------
three <- relative[group %in% c("state choice", "near miss")]
three[, `:=`(reason = name_reason(B), set = factor(group, c("state choice", "near miss"),
  c("Replaced in a state", "Near miss: suggested, not made")))]
middle <- three[, .(relative_wis = median(relative_wis), n = .N,
                    better = sum(relative_wis < 1)), by = .(reason, set)]
top <- ggplot(three, aes(pmax(relative_wis, 0.01), reason, colour = reason)) +
  geom_vline(xintercept = 1, colour = muted, linewidth = 0.3) +
  geom_point(aes(shape = strength == "marginal"), size = 1.8, alpha = 0.75,
             position = position_jitter(height = 0.18, width = 0, seed = 1)) +
  geom_point(data = middle, aes(pmax(relative_wis, 0.01)), shape = "|", size = 7, colour = ink) +
  geom_text(data = middle, aes(x = 45, label = sprintf("%d of %d", better, n)),
            colour = ink, size = 2.9, hjust = 1) +
  scale_x_log10(breaks = c(0.01, 0.1, 1, 10), labels = c("<0.01", "0.1", "1", "10"),
                limits = c(0.009, 50)) +
  scale_y_discrete(limits = rev) + scale_colour_manual(values = hue, guide = "none") +
  scale_shape_manual(values = c(16, 1), labels = c("Clear, or no message", "Marginal")) +
  facet_wrap(~set) +
  labs(title = "a. Relative WIS of each decision, with the median (|) and number improved",
       x = "Alternative divided by default (below 1: changing was better)", y = NULL)
part <- melt(three[group == "state choice"], id.vars = "reason",
             measure.vars = c("dispersion", "overprediction", "underprediction"))
part <- part[, .(value = mean(value)), by = .(reason, variable)]
part[, variable := factor(tools::toTitleCase(as.character(variable)))]
bottom <- ggplot(part, aes(value, reason, colour = reason)) +
  geom_vline(xintercept = 0, colour = muted, linewidth = 0.3) +
  geom_segment(aes(x = 0, xend = value, yend = reason), linewidth = 1.2) +
  geom_point(size = 2.8) +
  scale_y_discrete(limits = rev) + scale_colour_manual(values = hue, guide = "none") +
  facet_wrap(~variable) +
  labs(title = "b. Mean change in each part of WIS, for replaced state forecasts",
       x = "Change as a share of the default's WIS (below 0: less penalty)", y = NULL)
stack_plots(list(top, bottom), c(3.1, 2), "figures/figS4.png", 7.6, 5.8)
