# TidyTuesday 2026-02-10 -- Milano Cortina 2026 Olympic Schedule
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-02-10
# 1,866 scheduled sessions at the 2026 Winter Olympics.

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

src <- "Source: TidyTuesday 2026-02-10 - Milano Cortina 2026 official schedule"
ice <- "#3E7CB1"; snow <- "#A8C6E8"; medal <- "#E9A03C"; alp <- "#264653"

sched <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-02-10/schedule.csv",
  show_col_types = FALSE
) |>
  mutate(start = as_datetime(start_datetime_local),
         end   = as_datetime(end_datetime_local),
         mins  = as.numeric(difftime(end, start, units = "mins")),
         hour  = hour(start) + minute(start) / 60,
         day   = as_date(start))

# ---- Plot 1: the seventeen days of the Games -----------------------------------
p1 <- sched |>
  count(day, discipline_name) |>
  mutate(discipline_name = fct_reorder(discipline_name, n, sum)) |>
  ggplot(aes(day, n, fill = discipline_name)) +
  geom_col(width = 0.85) +
  scale_fill_viridis_d(option = "turbo", end = 0.96, name = NULL) +
  scale_x_date(date_breaks = "3 days", date_labels = "%d %b") +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 4)) +
  labs(
    title    = "Every session of Milano Cortina 2026",
    subtitle = "Scheduled sessions per day and discipline",
    x = NULL, y = "Sessions", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 2: the daily timetable -------------------------------------------------
p2 <- sched |>
  ggplot(aes(day, hour)) +
  geom_segment(aes(xend = day, y = hour, yend = hour + mins / 60,
                   colour = is_medal_event), linewidth = 2.4, alpha = 0.75,
               lineend = "round") +
  scale_colour_manual(values = c(`TRUE` = medal, `FALSE` = ice), name = NULL,
                      labels = c(`TRUE` = "Medal event", `FALSE` = "Other session")) +
  scale_x_date(date_breaks = "2 days", date_labels = "%d %b") +
  scale_y_reverse(breaks = seq(0, 24, 3),
                  labels = function(x) sprintf("%02d:00", x)) +
  labs(
    title    = "When the Games happen",
    subtitle = "Every session placed by local start time and duration",
    x = NULL, y = "Local time", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: the venues ------------------------------------------------------------
p3_dat <- sched |>
  filter(!is.na(venue_name)) |>
  count(venue_name, discipline_name) |>
  mutate(total = sum(n), .by = venue_name) |>
  mutate(venue_name = fct_reorder(str_trunc(venue_name, 34), total))

p3 <- ggplot(p3_dat, aes(n, venue_name, fill = discipline_name)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.96, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 6)) +
  labs(
    title    = "Which venue hosts what",
    subtitle = "Sessions per venue",
    x = "Sessions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.8, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 4: how long a session runs -------------------------------------------------
p4_dat <- sched |>
  filter(mins > 0, mins <= 400) |>
  mutate(discipline_name = fct_reorder(discipline_name, mins, median))

p4 <- ggplot(p4_dat, aes(mins, discipline_name, fill = discipline_name)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30") +
  geom_jitter(height = 0.15, size = 0.8, alpha = 0.3, colour = "grey25") +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9,
                       guide = "none") +
  scale_x_continuous(labels = label_number(suffix = " min")) +
  labs(
    title    = "How long an Olympic session lasts",
    subtitle = "Scheduled duration by discipline",
    x = "Minutes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.2, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: where the medals fall ---------------------------------------------------
p5_dat <- sched |>
  filter(is_medal_event) |>
  count(day, discipline_name) |>
  mutate(discipline_name = fct_reorder(discipline_name, n, sum))

p5 <- ggplot(p5_dat, aes(day, discipline_name, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "inferno", direction = -1,
                       guide = cbar("Medal sessions that day")) +
  scale_x_date(date_breaks = "2 days", date_labels = "%d %b", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "The medal calendar",
    subtitle = "Medal sessions by day and discipline",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.6, height = 5.6, dpi = 300, bg = "white")
