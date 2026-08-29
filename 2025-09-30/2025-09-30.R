# TidyTuesday 2025-09-30 -- Crane Observations at Lake Hornborga
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-09-30
# 1,548 daily counts of common cranes stopping at Lake Hornborga, Sweden.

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

src <- "Source: TidyTuesday 2025-09-30 - Lake Hornborga crane counts (Georgios Karamanis)"
marsh <- "#5B8266"; sky <- "#3E7CB1"; dusk <- "#B5651D"; ink <- "#22333B"

cranes <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-30/cranes.csv",
  show_col_types = FALSE
) |>
  mutate(year = year(date), doy = yday(date), month = month(date, label = TRUE),
         season = if_else(month(date) <= 7, "Spring passage", "Autumn passage"))

# ---- Plot 1: every count, over thirty years --------------------------------------
p1 <- cranes |>
  filter(!is.na(observations)) |>
  ggplot(aes(date, observations)) +
  geom_col(aes(fill = season), width = 1, position = "identity") +
  scale_fill_manual(values = c(`Spring passage` = marsh,
                               `Autumn passage` = dusk), name = NULL) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Cranes counted at Lake Hornborga",
    subtitle = "Every daily count on record",
    x = NULL, y = "Cranes counted", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the migration calendar --------------------------------------------------
p2_dat <- cranes |>
  filter(!is.na(observations)) |>
  summarise(peak = max(observations), .by = c(year, doy))

p2 <- ggplot(p2_dat, aes(doy, factor(year), fill = peak)) +
  geom_tile(colour = NA, width = 1.4, height = 0.9) +
  scale_fill_viridis_c(option = "viridis", direction = -1, trans = "sqrt",
                       labels = comma, guide = cbar("Cranes counted")) +
  scale_x_continuous(breaks = yday(as.Date(paste0("2021-", 1:12, "-01"))),
                     labels = month.abb, expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "Two passages a year, thirty years running",
    subtitle = "Daily counts placed on the calendar",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot2.png", p2, width = 9.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: the size of the peak -----------------------------------------------------
p3_dat <- cranes |>
  filter(!is.na(observations)) |>
  summarise(peak = max(observations), peak_doy = doy[which.max(observations)],
            counts = n(), .by = c(year, season))

p3 <- ggplot(p3_dat, aes(year, peak, colour = season)) +
  geom_line(linewidth = 1) +
  geom_point(aes(size = counts)) +
  scale_colour_manual(values = c(`Spring passage` = marsh,
                                 `Autumn passage` = dusk), name = NULL) +
  scale_size_area(max_size = 5, name = "Counts made that season") +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "The biggest single count of each passage",
    subtitle = "Peak number of cranes seen in one day",
    x = NULL, y = "Peak daily count", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: is the peak moving? --------------------------------------------------------
p4 <- p3_dat |>
  ggplot(aes(year, peak_doy, colour = season)) +
  geom_point(aes(size = peak), alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, linewidth = 0.9,
              fill = "grey88") +
  facet_wrap(~season, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = c(`Spring passage` = marsh,
                                 `Autumn passage` = dusk), guide = "none") +
  scale_size_area(max_size = 6, labels = comma, name = "Peak count") +
  labs(
    title    = "When the peak arrives",
    subtitle = "Day of the year with the largest count in each passage",
    x = NULL, y = "Day of the year", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: when counting fails --------------------------------------------------------
p5_dat <- cranes |>
  mutate(state = case_when(weather_disruption ~ "Weather disruption",
                           is.na(observations) ~ "No count made",
                           TRUE ~ "Counted")) |>
  count(year, state)

p5 <- ggplot(p5_dat, aes(factor(year), n, fill = state)) +
  geom_col(width = 0.82) +
  scale_fill_manual(values = c(Counted = marsh, `No count made` = "grey72",
                               `Weather disruption` = sky), name = NULL) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  scale_x_discrete(breaks = function(x) x[seq(1, length(x), 3)]) +
  labs(
    title    = "How often the count actually happened",
    subtitle = "Scheduled observation days per year",
    x = NULL, y = "Observation days", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.4, height = 5.2, dpi = 300, bg = "white")
