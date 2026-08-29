# TidyTuesday 2025-07-29 -- What Netflix Watched
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-07-29
# Netflix's twice-yearly engagement reports: 36,121 films and 27,803 show seasons.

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

theme_set(theme_tt(dark = TRUE))
src   <- "Source: TidyTuesday 2025-07-29 - Netflix engagement reports"
base  <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-07-29/"
night <- "#14161C"; nred <- "#E50914"; grey <- "#B3B3B3"; teal <- "#4EA5D9"

parse_runtime <- function(x) {
  h <- as.numeric(str_extract(x, "\\d+(?=H)"))
  m <- as.numeric(str_extract(x, "\\d+(?=M)"))
  coalesce(h, 0) * 60 + coalesce(m, 0)
}

movies <- read_csv(paste0(base, "movies.csv"), show_col_types = FALSE) |>
  filter(!is.na(title), available_globally %in% c("Yes", "No")) |>
  mutate(kind = "Film", minutes = parse_runtime(runtime))
shows <- read_csv(paste0(base, "shows.csv"), show_col_types = FALSE) |>
  filter(!is.na(title), available_globally %in% c("Yes", "No")) |>
  mutate(kind = "Show season", minutes = parse_runtime(runtime))

both <- bind_rows(movies, shows) |>
  mutate(report = factor(report, c("2023Jul-Dec", "2024Jan-Jun", "2024Jul-Dec",
                                   "2025Jan-Jun")))

# ---- Plot 1: what Netflix reports each half-year --------------------------------
p1 <- both |>
  summarise(hours = sum(hours_viewed, na.rm = TRUE), titles = n(),
            .by = c(report, kind)) |>
  ggplot(aes(report, hours, fill = kind)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68) +
  geom_text(aes(label = comma(titles)),
            position = position_dodge(width = 0.76), vjust = -0.5,
            size = 3.2, colour = "grey75") +
  scale_fill_manual(values = c(Film = nred, `Show season` = teal), name = NULL) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.1))) +
  labs(
    title    = "Hours viewed in each Netflix report",
    subtitle = "Numbers above the bars are how many titles the report lists",
    x = NULL, y = "Hours viewed", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.2, height = 5.4, dpi = 300, bg = night)

# ---- Plot 2: the long tail of attention -------------------------------------------
p2_dat <- both |>
  filter(!is.na(hours_viewed), hours_viewed > 0) |>
  arrange(desc(hours_viewed), .by_group = FALSE) |>
  mutate(rank = row_number(), share = cumsum(hours_viewed) / sum(hours_viewed),
         .by = c(report, kind))

p2 <- ggplot(p2_dat, aes(rank, share, colour = kind, linetype = report)) +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(Film = nred, `Show season` = teal), name = NULL) +
  scale_linetype_discrete(name = NULL) +
  scale_x_log10(labels = comma) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(order = 1), linetype = guide_legend(nrow = 2, order = 2)) +
  labs(
    title    = "A few titles carry the viewing",
    subtitle = "Cumulative share of hours viewed, titles ranked from most to least watched",
    x = "Title rank (log scale)", y = "Cumulative share of hours", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot2.png", p2, width = 9.4, height = 5.8, dpi = 300, bg = night)

# ---- Plot 3: the biggest titles ----------------------------------------------------
p3_dat <- both |>
  slice_max(hours_viewed, n = 24, with_ties = FALSE) |>
  mutate(title = fct_reorder(str_trunc(title, 40), hours_viewed))

p3 <- ggplot(p3_dat, aes(hours_viewed, title, fill = kind)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Film = nred, `Show season` = teal), name = NULL) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The most-watched titles in the reports",
    subtitle = "Hours viewed in a single reporting half-year",
    x = "Hours viewed", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6.8, dpi = 300, bg = night)

# ---- Plot 4: views against hours ----------------------------------------------------
p4_dat <- both |>
  filter(!is.na(views), !is.na(hours_viewed), views > 0, hours_viewed > 0,
         !is.na(minutes), minutes > 0)

p4_lab <- slice_max(p4_dat, hours_viewed, n = 8, with_ties = FALSE)

p4 <- ggplot(p4_dat, aes(views, hours_viewed)) +
  geom_point(aes(colour = kind), size = 0.9, alpha = 0.35) +
  geom_text_repel(data = p4_lab, aes(label = str_trunc(title, 26)), size = 2.9,
                  colour = "grey88", bg.color = night, bg.r = 0.14,
                  box.padding = 0.6, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey55") +
  scale_colour_manual(values = c(Film = nred, `Show season` = teal), name = NULL,
                      guide = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_log10(labels = label_number(scale_cut = cut_short_scale())) +
  labs(
    title    = "Views against hours viewed",
    subtitle = "Every reported title; the gap between the two is the runtime",
    x = "Views", y = "Hours viewed", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot4.png", p4, width = 9.2, height = 6.2, dpi = 300, bg = night)

# ---- Plot 5: global or not -----------------------------------------------------------
p5_dat <- both |>
  filter(!is.na(hours_viewed)) |>
  summarise(hours = sum(hours_viewed), titles = n(),
            .by = c(report, kind, available_globally)) |>
  mutate(share = hours / sum(hours), .by = c(report, kind)) |>
  mutate(available_globally = factor(available_globally, c("Yes", "No"),
                                     c("Available globally", "Region limited")))

p5 <- ggplot(p5_dat, aes(report, share, fill = available_globally)) +
  geom_col(width = 0.72) +
  facet_wrap(~kind) +
  scale_fill_manual(values = c(`Available globally` = teal,
                               `Region limited` = grey), name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "How much viewing is on globally available titles",
    subtitle = "Share of reported hours",
    x = NULL, y = "Share of hours viewed", caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave("plot5.png", p5, width = 9.2, height = 5.6, dpi = 300, bg = night)
