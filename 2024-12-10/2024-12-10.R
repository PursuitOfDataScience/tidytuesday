# TidyTuesday 2024-12-10 -- Parfumo Fragrance Data
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-12-10
# 59,325 fragrances scraped from Parfumo, with notes, ratings and perfumers.

library(tidyverse)
library(scales)
library(ggrepel)
library(ggridges)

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

src <- "Source: TidyTuesday 2024-12-10 - Parfumo fragrance dataset (Olga Chernova)"
rose <- "#B5446E"; amber <- "#DDA15E"; musk <- "#6D6875"; leaf <- "#5B8266"

parf <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-12-10/parfumo_data_clean.csv",
  show_col_types = FALSE
) |>
  filter(!is.na(Name))

# ---- Plot 1: two centuries of perfume ----------------------------------------
p1 <- parf |>
  filter(!is.na(Release_Year), Release_Year >= 1900, Release_Year <= 2024) |>
  count(Release_Year) |>
  ggplot(aes(Release_Year, n)) +
  geom_area(fill = rose, alpha = 0.18) +
  geom_line(colour = rose, linewidth = 1.1) +
  scale_x_continuous(breaks = seq(1900, 2020, 20)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Fragrance releases per year",
    subtitle = "Entries on Parfumo with a recorded release year",
    x = NULL, y = "Fragrances released", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the note vocabulary ----------------------------------------------
notes <- parf |>
  select(Top_Notes, Middle_Notes, Base_Notes) |>
  pivot_longer(everything(), names_to = "layer", values_to = "note") |>
  filter(!is.na(note)) |>
  separate_longer_delim(note, ", ") |>
  mutate(note = str_squish(note),
         layer = factor(layer, c("Top_Notes", "Middle_Notes", "Base_Notes"),
                        c("Top notes", "Middle notes", "Base notes"))) |>
  filter(note != "")

p2_dat <- notes |>
  count(layer, note) |>
  slice_max(n, n = 12, by = layer, with_ties = FALSE)

reorder_within <- function(x, by, within) {
  factor(paste(x, within, sep = "___"),
         levels = unique(paste(x, within, sep = "___")[order(within, by)]))
}

p2 <- ggplot(p2_dat, aes(n, reorder_within(note, n, layer), fill = layer)) +
  geom_col(width = 0.72) +
  facet_wrap(~layer, scales = "free", ncol = 3) +
  scale_fill_manual(values = c(`Top notes` = leaf, `Middle notes` = rose,
                               `Base notes` = amber), guide = "none") +
  scale_y_discrete(labels = function(x) str_remove(x, "___.*$")) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     breaks = pretty_breaks(3), expand = expansion(c(0, 0.1))) +
  labs(
    title    = "The notes a perfume is built from",
    subtitle = "Most common ingredients at each stage of the fragrance",
    x = "Fragrances using the note", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 10.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the big houses ----------------------------------------------------
p3_dat <- parf |>
  filter(!is.na(Brand)) |>
  summarise(n = n(), rating = mean(Rating_Value, na.rm = TRUE), .by = Brand) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(Brand = fct_reorder(str_trunc(Brand, 30), n))

p3 <- ggplot(p3_dat, aes(n, Brand)) +
  geom_segment(aes(x = 0, xend = n, yend = Brand), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = rating), size = 4.8) +
  scale_colour_viridis_c(option = "plasma", direction = -1, end = 0.9,
                         guide = cbar("Mean Parfumo rating")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The houses with the most fragrances",
    subtitle = "Entries on Parfumo per brand",
    x = "Fragrances listed", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: what people actually rate highly ---------------------------------
p4_dat <- parf |>
  filter(!is.na(Rating_Value), !is.na(Rating_Count), Rating_Count >= 5,
         !is.na(Release_Year), Release_Year >= 1950)

p4 <- ggplot(p4_dat, aes(Rating_Count, Rating_Value)) +
  geom_hex(bins = 40) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = rose,
              linewidth = 1, se = FALSE) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Fragrances per cell")) +
  scale_x_log10(labels = comma) +
  labs(
    title    = "Ratings against the number of raters",
    subtitle = "Fragrances with at least five ratings, released since 1950",
    x = "Ratings received (log scale)", y = "Mean rating (0-10)", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: how tastes moved ---------------------------------------------------
p5_dat <- parf |>
  filter(!is.na(Main_Accords), !is.na(Release_Year),
         Release_Year >= 1950, Release_Year <= 2024) |>
  transmute(decade = 10 * (Release_Year %/% 10),
            accord = str_split(Main_Accords, ", ")) |>
  unnest(accord) |>
  mutate(accord = str_squish(accord)) |>
  filter(accord != "") |>
  mutate(accord = fct_lump_n(accord, 10, other_level = "Other accords", ties.method = "first")) |>
  count(decade, accord) |>
  mutate(share = n / sum(n), .by = decade)

p5 <- ggplot(p5_dat, aes(decade, share, fill = fct_reorder(accord, share, sum))) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_viridis_d(option = "turbo", end = 0.93, name = NULL) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), expand = c(0, 0),
                     labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The accords of each decade",
    subtitle = "Share of listed main accords in fragrances released each decade",
    x = NULL, y = "Share of accord mentions", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 9.6, height = 6, dpi = 300, bg = "white")
