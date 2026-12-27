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
forecasts <- read("data/forecasts.csv.gz")[location == "US" & model == "submitted"]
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
  "Three models\nRt, timeseries,\ncase convolution", "Three ensembles\nmean, median,\nQRA",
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

forecasts[, week_end := week - 2L + 7L * horizon]
fan <- dcast(forecasts[round(quantile, 3) %in% c(0.025, 0.25, 0.5, 0.75, 0.975)],
             week + week_end ~ paste0("q", round(quantile, 3) * 1000), value.var = "value")
fan <- fan[week %in% seq(as.IDate("2021-02-22"), as.IDate("2022-03-07"), by = 28)]
span <- as.IDate(c("2021-02-15", "2022-04-04"))
us <- ggplot(fan, aes(week_end, group = week)) +
  geom_ribbon(aes(ymin = q25, ymax = q975, fill = "95% interval")) +
  geom_ribbon(aes(ymin = q250, ymax = q750, fill = "50% interval")) +
  geom_line(aes(y = q500, colour = "Submitted median"), linewidth = 0.7) +
  geom_line(data = deaths[week_end %between% span], aes(week_end, latest,
            colour = "Reported deaths"), inherit.aes = FALSE, linewidth = 0.7) +
  scale_fill_manual(values = c("95% interval" = "#cfe2fa", "50% interval" = "#8fbcf0")) +
  scale_colour_manual(values = c("Submitted median" = "#257de0", "Reported deaths" = ink)) +
  scale_y_continuous(labels = scales::comma) +
  scale_x_date(limits = span, date_breaks = "2 months", date_labels = "%b %Y") +
  coord_cartesian(ylim = c(0, 32000)) +
  labs(title = "b. Weekly deaths in the US, with every fourth submitted forecast",
       x = NULL, y = NULL)

made <- changes[group %in% c("state choice", "US choice"),
                .N, by = .(week, reason = name_reason(B))]
count <- ggplot(made, aes(week, N, fill = reason)) +
  geom_col(width = 5, colour = "white", linewidth = 0.3) +
  annotate("text", x = as.IDate("2021-07-19"), y = 9.5, size = 2.6, colour = muted,
           label = "Median submitted\neverywhere, three weeks", lineheight = 0.95) +
  annotate("segment", x = as.IDate("2021-07-09"), xend = as.IDate("2021-07-29"),
           y = 6.4, yend = 6.4, colour = muted) +
  scale_fill_manual(values = hue) +
  scale_x_date(limits = span, date_breaks = "2 months", date_labels = "%b %Y") +
  labs(title = "c. Forecasts replaced each week, by main reason for doubt",
       x = NULL, y = NULL)
stack_plots(list(flow, us, count), c(1.15, 2.6, 2), "figures/fig1.png", 7, 7,
            align_after = 1)

# --- Figure 2: change in level and width ------------------------------------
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
ggsave("figures/fig2.png", fig2, width = 7.6, height = 2.45, dpi = 200)

# --- Figure 3: relative WIS and its components ------------------------------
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
stack_plots(list(top, bottom), c(3.1, 2), "figures/fig3.png", 7.6, 5.8)
