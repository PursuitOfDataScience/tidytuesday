# TidyTuesday 2024-12-03 -- A64 Road Traffic Counts
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-12-03
# Four automatic traffic counters on the A64 in Yorkshire, every 15 minutes in May 2021.

library(tidyverse)
library(scales)

## ---- shared house style -----------------------------------------------------
theme_tt <- function(base_size = 13, grid = "xy", dark = FALSE) {
  ink   <- if (dark) "grey92" else "grey12"
  ink2  <- if (dark) "grey72" else "grey35"
  ink3  <- if (dark) "grey58" else "grey55"
  paper <- if (dark) "#14161C" else "white"
  line  <- if (dark) "grey27"  else "grey90"
  th <- theme_minimal(base_size = base_size) +
    theme(
      plot.title            = element_text(face = "bold", size = rel(1.45), colour = ink),
      plot.subtitle         = element_text(size = rel(0.95), colour = ink2,
                                           margin = margin(t = 4, b = 14)),
      plot.caption          = element_text(size = rel(0.7), colour = ink3, hjust = 0,
                                           margin = margin(t = 14)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title.x          = element_text(colour = ink2, margin = margin(t = 8)),
      axis.title.y          = element_text(colour = ink2, margin = margin(r = 8)),
      axis.text             = element_text(colour = ink2),
      strip.text            = element_text(colour = ink, face = "bold", size = rel(0.9)),
      legend.position       = "top",
      legend.justification  = "left",
      legend.box            = "vertical",
      legend.box.just       = "left",
      legend.title          = element_text(colour = ink2, size = rel(0.85)),
      legend.text           = element_text(colour = ink2),
      panel.grid.minor      = element_blank(),
      panel.grid.major      = element_line(colour = line, linewidth = 0.3),
      plot.background       = element_rect(fill = paper, colour = NA),
      panel.background      = element_rect(fill = paper, colour = NA),
      plot.margin           = margin(20, 24, 16, 20)
    )
  if (grid == "x")    th <- th + theme(panel.grid.major.y = element_blank())
  if (grid == "y")    th <- th + theme(panel.grid.major.x = element_blank())
  if (grid == "none") th <- th + theme(panel.grid.major = element_blank())
  th
}
theme_set(theme_tt())
cbar <- function(title = NULL, w = 11)
  guide_colourbar(title = title, barwidth = unit(w, "lines"), barheight = unit(0.5, "lines"),
                  title.position = "top")

src <- "Source: TidyTuesday 2024-12-03 - National Highways WebTRIS (via Nicola Rennie)"
tar <- "#22333B"; lane <- "#E9A03C"; grass <- "#4F772D"; sky <- "#3E7CB1"

a64 <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-12-03/A64_traffic.csv",
  show_col_types = FALSE
) |>
  rename(volume = `Total Volume`, avg_mph = `Avg mph`, site = SiteId) |>
  mutate(date  = as_date(`Report Date`),
         mins  = `Time Interval` * 15,
         hour  = mins / 60,
         dow   = wday(date, label = TRUE, week_start = 1),
         stamp = date + minutes(mins),
         site  = factor(site))

spal <- setNames(c(tar, lane, grass, sky), levels(a64$site))

# ---- Plot 1: a month of traffic ------------------------------------------------
p1 <- a64 |>
  filter(!is.na(volume)) |>
  ggplot(aes(stamp, volume, colour = site)) +
  geom_line(linewidth = 0.35, alpha = 0.9) +
  facet_wrap(~site, ncol = 1) +
  scale_colour_manual(values = spal, guide = "none") +
  scale_x_datetime(date_breaks = "5 days", date_labels = "%d %b") +
  labs(
    title    = "Every quarter hour on the A64, May 2021",
    subtitle = "Vehicles counted at each of the four sites",
    x = NULL, y = "Vehicles per 15 minutes", caption = src
  )

ggsave("plot1.png", p1, width = 10, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: the shape of a day ------------------------------------------------
p2_dat <- a64 |>
  filter(!is.na(volume)) |>
  summarise(volume = mean(volume), .by = c(site, dow, hour))

p2 <- ggplot(p2_dat, aes(hour, volume, colour = dow)) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~site) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(breaks = seq(0, 24, 6), labels = function(x) paste0(x, ":00")) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "The daily rhythm of the A64",
    subtitle = "Mean vehicles per 15 minutes by time of day and weekday",
    x = NULL, y = "Vehicles per 15 minutes", caption = src
  )

ggsave("plot2.png", p2, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: the week as a heat map --------------------------------------------
p3_dat <- a64 |>
  filter(!is.na(volume)) |>
  summarise(volume = mean(volume), .by = c(dow, hour))

p3 <- ggplot(p3_dat, aes(hour, fct_rev(dow), fill = volume)) +
  geom_tile() +
  scale_fill_viridis_c(option = "inferno", direction = -1,
                       guide = cbar("Mean vehicles per 15 minutes")) +
  scale_x_continuous(breaks = seq(0, 24, 3), labels = function(x) paste0(x, ":00"),
                     expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "When the A64 is busy",
    subtitle = "Averaged across all four counting sites",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.4, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 4: speed against volume ---------------------------------------------
p4 <- a64 |>
  filter(!is.na(volume), !is.na(avg_mph), volume > 0) |>
  ggplot(aes(volume, avg_mph)) +
  geom_hex(bins = 40) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = lane,
              linewidth = 1, se = FALSE) +
  facet_wrap(~site) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       guide = cbar("15-minute periods per cell")) +
  labs(
    title    = "Traffic speed against traffic volume",
    subtitle = "Each cell is a group of 15-minute periods",
    x = "Vehicles per 15 minutes", y = "Average speed (mph)", caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: what is on the road ----------------------------------------------
len <- c(`0 - 520 cm` = "Cars and vans (under 5.2 m)",
         `521 - 660 cm` = "5.2 to 6.6 m",
         `661 - 1160 cm` = "6.6 to 11.6 m",
         `1160+ cm` = "Over 11.6 m")

p5 <- a64 |>
  select(hour, all_of(names(len))) |>
  pivot_longer(-hour, names_to = "class", values_to = "n") |>
  filter(!is.na(n)) |>
  summarise(n = mean(n), .by = c(hour, class)) |>
  mutate(class = factor(len[class], len)) |>
  mutate(share = n / sum(n), .by = hour) |>
  ggplot(aes(hour, share, fill = class)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(tar, sky, grass, lane), name = NULL) +
  scale_x_continuous(breaks = seq(0, 24, 3), labels = function(x) paste0(x, ":00"),
                     expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Lorries own the small hours",
    subtitle = "Share of vehicles by length class through the day",
    x = NULL, y = "Share of vehicles", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.4, height = 5.6, dpi = 300, bg = "white")
