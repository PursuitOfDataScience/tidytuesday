# TidyTuesday 2023-11-21 -- R-Ladies Chapter Events
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-11-21
# 4,268 Meetup events held by 209 R-Ladies chapters between 2012 and 2023.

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

src <- "Source: TidyTuesday 2023-11-21 - R-Ladies chapter events (Federica Gazzelloni)"
lpal <- c("In person" = "#562457", "Online" = "#88398A")

rl <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-11-21/rladies_chapters.csv",
  show_col_types = FALSE
) |>
  mutate(mode  = if_else(location == "online", "Online", "In person"),
         month = month(date, label = TRUE),
         dow   = wday(date, label = TRUE, week_start = 1))

# ---- Plot 1: the year the meetups moved online -------------------------------
p1 <- rl |>
  count(year, mode) |>
  ggplot(aes(year, n, fill = mode)) +
  geom_area(colour = "white", linewidth = 0.4) +
  scale_fill_manual(values = lpal, name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2023, 2), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "R-Ladies met in rooms, then met on screens",
    subtitle = "Chapter events per year; 2023 is a partial year (data end 30 November 2023)",
    x = "Year", y = "Events held", caption = src
  )

ggsave("plot1.png", p1, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the calendar of a global community ------------------------------
p2_dat <- rl |> count(year, month) |> complete(year = 2012:2023, month, fill = list(n = 0))

p2 <- ggplot(p2_dat, aes(factor(year), fct_rev(month), fill = n)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_gradientn(colours = c("#F6EFF7", "#C994C7", "#88398A", "#3B0F3F"),
                       guide = cbar("Events in the month")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Twelve years of R-Ladies, month by month",
    subtitle = "Events drop away every December and January",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the busiest chapters --------------------------------------------
p3_dat <- rl |>
  summarise(events = n(), online = mean(mode == "Online"), .by = chapter) |>
  slice_max(events, n = 22, with_ties = FALSE) |>
  mutate(chapter = str_remove(chapter, "^rladies-"),
         chapter = fct_reorder(chapter, events))

p3 <- ggplot(p3_dat, aes(events, chapter, fill = online)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = "#562457", high = "#E4B4E6", labels = label_percent(),
                      guide = cbar("Share of the chapter's events held online")) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The 22 most active R-Ladies chapters",
    subtitle = "Lighter bars ran a larger share of their programme online",
    x = "Events held", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: how the network grew --------------------------------------------
p4_dat <- rl |>
  summarise(first_event = min(date), .by = chapter) |>
  arrange(first_event) |>
  mutate(chapters = row_number())

p4 <- ggplot(p4_dat, aes(first_event, chapters)) +
  geom_step(colour = "#88398A", linewidth = 1.1) +
  geom_area(fill = "#88398A", alpha = 0.13) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "209 chapters, one first meetup at a time",
    subtitle = "Cumulative number of chapters that have held at least one event",
    x = "Date of a chapter's first event", y = "Chapters active", caption = src
  )

ggsave("plot4.png", p4, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: which evening do R-Ladies meet? ---------------------------------
p5 <- rl |>
  count(dow, mode) |>
  ggplot(aes(dow, n, fill = mode)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66) +
  scale_fill_manual(values = lpal, name = NULL) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Midweek belongs to R-Ladies",
    subtitle = "Events by day of the week",
    x = NULL, y = "Events held", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.6, height = 5.2, dpi = 300, bg = "white")
