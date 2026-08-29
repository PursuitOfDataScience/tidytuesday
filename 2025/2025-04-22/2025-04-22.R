# TidyTuesday 2025-04-22 -- Fatal Car Crashes on 4/20
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-04-22
# Daily US traffic fatalities 1992-2016, used to test the 4/20 effect.

library(tidyverse)
library(scales)
library(ggrepel)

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

src  <- "Source: TidyTuesday 2025-04-22 - US FARS daily fatalities (Harper & Palayew)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-22/"
road <- "#22333B"; leaf <- "#4F772D"; flare <- "#E4572E"; dusk <- "#8367C7"

daily <- read_csv(paste0(base, "daily_accidents.csv"),          show_col_types = FALSE)
d420  <- read_csv(paste0(base, "daily_accidents_420.csv"),      show_col_types = FALSE)
dtime <- read_csv(paste0(base, "daily_accidents_420_time.csv"), show_col_types = FALSE)

# ---- Plot 1: twenty-five years of the daily toll ------------------------------
p1_dat <- daily |>
  mutate(year = year(date)) |>
  summarise(mean = mean(fatalities_count), lo = quantile(fatalities_count, 0.1),
            hi = quantile(fatalities_count, 0.9), .by = year)

p1 <- ggplot(p1_dat, aes(year, mean)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = road, alpha = 0.14) +
  geom_line(colour = road, linewidth = 1.2) +
  geom_point(colour = flare, size = 2) +
  scale_x_continuous(breaks = seq(1992, 2016, 4)) +
  labs(
    title    = "US road deaths per day",
    subtitle = "Yearly mean with the middle 80% of days shaded",
    x = NULL, y = "Fatalities per day", caption = src
  )

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the shape of the driving year -------------------------------------
p2_dat <- daily |>
  mutate(doy = yday(date)) |>
  summarise(mean = mean(fatalities_count), .by = doy) |>
  mutate(is420 = doy == yday(as.Date("2015-04-20")))

p2 <- ggplot(p2_dat, aes(doy, mean)) +
  geom_point(aes(colour = is420, size = is420), alpha = 0.85) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.15, se = FALSE,
              colour = road, linewidth = 1) +
  geom_text_repel(data = filter(p2_dat, is420), aes(label = "20 April"),
                  size = 3.2, colour = flare, nudge_y = 14, seed = 2,
                  segment.colour = flare) +
  scale_colour_manual(values = c(`TRUE` = flare, `FALSE` = "grey72"), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3.4, `FALSE` = 1.2), guide = "none") +
  scale_x_continuous(breaks = yday(as.Date(paste0("2015-", 1:12, "-01"))),
                     labels = month.abb) +
  labs(
    title    = "The road-death calendar",
    subtitle = "Mean fatalities on each day of the year, 1992-2016; 20 April is highlighted",
    x = NULL, y = "Mean fatalities", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: 4/20 against its control days -------------------------------------
p3_dat <- d420 |>
  filter(!is.na(e420)) |>
  mutate(day = if_else(e420, "20 April", "Every other day"))

p3 <- ggplot(p3_dat, aes(fatalities_count, fill = day)) +
  geom_density(alpha = 0.45, colour = NA, adjust = 1.1) +
  geom_vline(data = summarise(p3_dat, m = mean(fatalities_count), .by = day),
             aes(xintercept = m, colour = day), linewidth = 1) +
  scale_fill_manual(values = c(`20 April` = leaf, `Every other day` = road),
                    name = NULL) +
  scale_colour_manual(values = c(`20 April` = leaf, `Every other day` = road),
                      guide = "none") +
  labs(
    title    = "Is 20 April deadlier on the roads?",
    subtitle = "Distribution of daily fatalities; vertical lines mark the means",
    x = "Fatalities that day", y = "Density", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: year by year -------------------------------------------------------
p4_dat <- d420 |>
  filter(!is.na(e420)) |>
  mutate(year = year(date)) |>
  summarise(mean = mean(fatalities_count), n = n(), .by = c(year, e420)) |>
  mutate(day = if_else(e420, "20 April", "Rest of the year"))

p4 <- ggplot(p4_dat, aes(year, mean, colour = day)) +
  geom_line(aes(group = day), linewidth = 1) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c(`20 April` = leaf, `Rest of the year` = road),
                      name = NULL) +
  scale_x_continuous(breaks = seq(1992, 2016, 4)) +
  labs(
    title    = "20 April against the rest of the year",
    subtitle = "Mean daily fatalities in each year",
    x = NULL, y = "Mean fatalities per day", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: before and after 4.20pm --------------------------------------------
p5_dat <- dtime |>
  filter(!is.na(d420)) |>
  mutate(year = year(date),
         part = if_else(d420, "After 16:20", "Before 16:20")) |>
  summarise(mean = mean(fatalities_count), .by = c(year, part))

p5 <- ggplot(p5_dat, aes(year, mean, fill = part)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c(`After 16:20` = dusk, `Before 16:20` = "#A8C0D8"),
                    name = NULL) +
  scale_x_continuous(breaks = seq(1992, 2016, 4), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Road deaths, split at 4.20 in the afternoon",
    subtitle = "The evening window is only 7 hours 40 minutes long, yet carries nearly 40% of the deaths",
    x = NULL, y = "Mean fatalities per day", caption = src
  )

ggsave("plot5.png", p5, width = 9.2, height = 5.4, dpi = 300, bg = "white")
