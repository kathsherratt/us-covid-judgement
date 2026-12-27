# Figure S3: how the models' code changed over time

library(data.table)
library(ggplot2)
ink <- "#191919"; muted <- "#666666"
end <- as.IDate("2022-03-14")
bars <- fread("data/history-forecasts.csv")
code <- fread("data/history-code.csv")[date <= end]
bars[last > end, last := end]
families <- c("Rt", "Timeseries", "Case convolution", "Our own forecasts", "Ensembles")
hue <- c("#257de0", "#00b894", "#f47230", "#8c8c8c", "#8c8c8c")
names(hue) <- families
rows <- c(rev(bars$version), "Days code changed")
bars[, `:=`(family = factor(family, families), version = factor(version, unique(rows)))]
code[, `:=`(family = factor(part, families), version = factor("Days code changed", unique(rows)))]
# Changes to what a model assumed during the study period
edits <- data.table(
  family = factor(c("Timeseries", "Case convolution", "Rt"), families),
  version = factor(c("Daily, with cases", "Deaths from cases", "Rt held at latest value"), unique(rows)),
  date = as.IDate(c("2021-02-28", "2021-04-26", "2021-06-07")))
study <- data.table(from = as.IDate("2021-02-22"), to = as.IDate("2022-03-07"))
notes <- data.table(family = factor("Rt", families), version = factor("First version", unique(rows)),
                    date = as.IDate(c("2020-12-19", "2021-08-30")),
                    text = c("Cut to\nthree", "Study period"))

p <- ggplot() +
  geom_rect(data = study, aes(xmin = from, xmax = to, ymin = -Inf, ymax = Inf), fill = "#f2f2f2") +
  geom_vline(xintercept = as.IDate("2020-12-14"), colour = muted, linewidth = 0.4, linetype = "22") +
  # Forecasts made only once still need a visible bar
  geom_segment(data = bars, aes(x = first, xend = pmax(last, first + 5L), y = version,
                                yend = version, colour = family), linewidth = 2.6) +
  geom_point(data = code, aes(date, version), shape = "|", size = 2.6, colour = ink, alpha = 0.6) +
  geom_point(data = edits, aes(date, version), shape = 23, size = 2.4, fill = "white", colour = ink) +
  geom_text(data = notes, aes(date, version, label = text), hjust = c(0, 0.5), size = 2.8,
            colour = muted, lineheight = 0.9) +
  facet_grid(family ~ ., scales = "free_y", space = "free_y", switch = "y",
             labeller = label_wrap_gen(12)) +
  scale_colour_manual(values = hue, guide = "none") +
  scale_x_date(breaks = as.Date(c("2020-07-01", "2020-10-01", "2021-01-01", "2021-04-01",
                                  "2021-07-01", "2021-10-01", "2022-01-01")),
               date_labels = "%b %Y", expand = expansion(mult = 0.01)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "#e6e6e6", linewidth = 0.3),
        text = element_text(colour = ink), axis.text = element_text(colour = muted),
        strip.placement = "outside", panel.spacing = unit(7, "pt"),
        strip.text.y.left = element_text(angle = 0, hjust = 0, face = "bold", colour = ink))
ggsave("figures/figS3.png", p, width = 7.6, height = 4.9, dpi = 200, bg = "white")
