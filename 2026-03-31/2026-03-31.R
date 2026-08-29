# TidyTuesday 2026-03-31 -- Ocean Temperature off Nova Scotia
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-03-31
# Daily temperature at seven depths on one mooring, 2018-2025.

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

src  <- "Source: TidyTuesday 2026-03-31 - Nova Scotia coastal ocean temperature mooring"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-03-31/"
cold <- "#2A6F97"; warm <- "#E76F51"; ice <- "#A8C6E8"; deep <- "#0B2545"

ocean <- read_csv(paste0(base, "ocean_temperature.csv"), show_col_types = FALSE) |>
  rename(depth = sensor_depth_at_low_tide_m, temp = mean_temperature_degree_c,
         sd = sd_temperature_degree_c)
depl  <- read_csv(paste0(base, "ocean_temperature_deployments.csv"),
                  show_col_types = FALSE)

# ---- Plot 1: seven years at seven depths ---------------------------------------
p1 <- ggplot(ocean, aes(date, temp, colour = factor(depth))) +
  geom_line(linewidth = 0.4, alpha = 0.9) +
  scale_colour_viridis_d(option = "mako", direction = -1, end = 0.9,
                         name = "Sensor depth (m)") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(suffix = "°C")) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "Water temperature at seven depths",
    subtitle = "Daily mean temperature on a single Nova Scotia mooring",
    x = NULL, y = "Temperature", caption = src
  )

ggsave("plot1.png", p1, width = 9.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the seasonal cycle by depth ------------------------------------------
p2_dat <- ocean |>
  mutate(doy = yday(date)) |>
  summarise(temp = mean(temp), .by = c(depth, doy))

p2 <- ggplot(p2_dat, aes(doy, factor(depth), fill = temp)) +
  geom_tile() +
  scale_fill_gradientn(colours = c(deep, cold, ice, "#F6EAC2", warm),
                       labels = label_number(suffix = "°C"),
                       guide = cbar("Mean temperature")) +
  scale_x_continuous(breaks = yday(as.Date(paste0("2021-", 1:12, "-01"))),
                     labels = month.abb, expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "The ocean's year, depth by depth",
    subtitle = "Mean daily temperature averaged across all study years",
    x = NULL, y = "Sensor depth (m)", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 3: the temperature profile ------------------------------------------------
p3_dat <- ocean |>
  mutate(season = case_when(month(date) %in% 3:5 ~ "Spring",
                            month(date) %in% 6:8 ~ "Summer",
                            month(date) %in% 9:11 ~ "Autumn",
                            TRUE ~ "Winter"),
         season = factor(season, c("Winter", "Spring", "Summer", "Autumn")))

p3 <- ggplot(p3_dat, aes(temp, factor(depth), fill = season)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.3,
               colour = "grey30", position = position_dodge(width = 0.72)) +
  scale_fill_manual(values = c(Winter = deep, Spring = cold, Summer = warm,
                               Autumn = "#E9C46A"), name = NULL) +
  scale_x_continuous(labels = label_number(suffix = "°C")) +
  scale_y_discrete(limits = rev) +
  labs(
    title    = "Warm on top, cold below",
    subtitle = "Temperature distribution at each sensor depth, by season",
    x = "Daily mean temperature", y = "Sensor depth (m)", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: how variable is a day ----------------------------------------------------
p4 <- ocean |>
  filter(sd > 0) |>
  ggplot(aes(temp, sd)) +
  geom_hex(bins = 40) +
  facet_wrap(~paste0(depth, " m"), ncol = 4) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       guide = cbar("Days per cell")) +
  scale_x_continuous(labels = label_number(suffix = "°C")) +
  labs(
    title    = "Daily variability against daily mean",
    subtitle = "Within-day standard deviation at each depth",
    x = "Daily mean temperature", y = "Within-day standard deviation (°C)",
    caption = src
  )

ggsave("plot4.png", p4, width = 9.8, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the deployments ------------------------------------------------------------
p5_dat <- depl |>
  mutate(days = as.numeric(end_date - start_date),
         deployment_id = fct_reorder(deployment_id, start_date, .desc = TRUE))

p5 <- ggplot(p5_dat, aes(y = deployment_id)) +
  geom_segment(aes(x = start_date, xend = end_date, yend = deployment_id,
                   colour = days), linewidth = 3, lineend = "round") +
  scale_colour_viridis_c(option = "rocket", direction = -1,
                         guide = cbar("Days deployed")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title    = "Fourteen deployments of the mooring",
    subtitle = "Start to end date of each instrument deployment",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 5.4, dpi = 300, bg = "white")
