# TidyTuesday 2026-06-09 -- Video Game Films
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-06-09
# 439 films and documentaries based on or about video games.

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
src   <- "Source: TidyTuesday 2026-06-09 - Wikipedia, films based on video games"
night <- "#14161C"
cpal  <- c(`Theatrical releases` = "#E4572E",
           `Documentaries on video games` = "#4EA5D9",
           `Direct-to-video` = "#F7B32B", `Short films` = "#A0E8AF",
           `Television films` = "#8367C7")

films <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-06-09/game_films.csv",
  show_col_types = FALSE
) |>
  mutate(year = year(release_date),
         category = factor(category, names(cpal)))

# ---- Plot 1: forty years of adaptations -------------------------------------------
p1 <- films |>
  filter(!is.na(year), year >= 1985, year <= 2026) |>
  count(year, category) |>
  ggplot(aes(year, n, fill = category)) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(breaks = seq(1985, 2025, 5)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Films made from video games",
    subtitle = "Releases per year by kind of production",
    x = NULL, y = "Films", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.4, height = 5.4, dpi = 300, bg = night)

# ---- Plot 2: box office against critics ---------------------------------------------
p2_dat <- films |>
  filter(!is.na(worldwide_box_office), !is.na(rotten_tomatoes),
         worldwide_box_office_currency == "$")

p2_lab <- bind_rows(slice_max(p2_dat, worldwide_box_office, n = 8,
                              with_ties = FALSE),
                    slice_max(p2_dat, rotten_tomatoes, n = 4, with_ties = FALSE),
                    slice_min(p2_dat, rotten_tomatoes, n = 4, with_ties = FALSE)) |>
  distinct(title, .keep_all = TRUE)

p2 <- ggplot(p2_dat, aes(worldwide_box_office, rotten_tomatoes)) +
  geom_point(aes(colour = category, size = budget_high), alpha = 0.85) +
  geom_text_repel(data = p2_lab, aes(label = str_trunc(title, 26)), size = 2.9,
                  colour = "grey88", bg.color = night, bg.r = 0.14,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey55") +
  scale_colour_manual(values = cpal, name = NULL) +
  scale_size_area(max_size = 7,
                  labels = label_dollar(scale_cut = cut_short_scale()),
                  name = "Budget") +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Money against reviews",
    subtitle = "Worldwide box office and Tomatometer score, US-dollar releases",
    x = "Worldwide box office (log scale)", y = "Rotten Tomatoes score",
    caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = night)

# ---- Plot 3: the publishers behind the films -------------------------------------------
p3_dat <- films |>
  filter(!is.na(original_game_publisher)) |>
  separate_longer_delim(original_game_publisher, " | ") |>
  mutate(pub = str_squish(original_game_publisher)) |>
  filter(pub != "") |>
  count(pub) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(pub = fct_reorder(str_trunc(pub, 30), n))

p3 <- ggplot(p3_dat, aes(n, pub, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#3D4A6B", "#4EA5D9", "#F7B32B"),
                       guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Whose games get filmed",
    subtitle = "Films per original game publisher",
    x = "Films", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = night)

# ---- Plot 4: budget against takings -----------------------------------------------------
p4_dat <- films |>
  filter(!is.na(budget_high), !is.na(worldwide_box_office),
         worldwide_box_office_currency == "$", budget_currency == "$")

p4 <- ggplot(p4_dat, aes(budget_high, worldwide_box_office)) +
  geom_abline(slope = 1, colour = "grey55", linetype = "22") +
  geom_point(aes(colour = rotten_tomatoes), size = 3, alpha = 0.9) +
  geom_text_repel(data = slice_max(p4_dat, worldwide_box_office, n = 10,
                                   with_ties = FALSE),
                  aes(label = str_trunc(title, 24)), size = 2.9,
                  colour = "grey88", bg.color = night, bg.r = 0.14,
                  box.padding = 0.55, force = 6, seed = 4, max.overlaps = Inf,
                  segment.colour = "grey55") +
  scale_colour_viridis_c(option = "turbo", end = 0.9,
                         guide = cbar("Rotten Tomatoes score")) +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  labs(
    title    = "Did the film make its money back?",
    subtitle = "Above the dashed line the film out-grossed its budget",
    x = "Budget", y = "Worldwide box office", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot4.png", p4, width = 9.4, height = 6.4, dpi = 300, bg = night)

# ---- Plot 5: the directors who keep coming back --------------------------------------------
p5_dat <- films |>
  filter(!director %in% c("TBA", "Unknown")) |>
  count(director, category) |>
  mutate(total = sum(n), .by = director) |>
  filter(director %in% head(unique(director[order(-total)]), 18)) |>
  mutate(director = fct_reorder(str_trunc(director, 28), total))

p5 <- ggplot(p5_dat, aes(n, director, fill = category)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The directors of video-game cinema",
    subtitle = "Films directed, by kind of production",
    x = "Films", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot5.png", p5, width = 9.4, height = 6, dpi = 300, bg = night)
