# TidyTuesday 2025-08-26 -- Billboard Number Ones
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-08-26
# 1,177 US number-one singles, 1958-2025, annotated by the Chartmasters project.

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

src  <- "Source: TidyTuesday 2025-08-26 - Chris Dalla Riva, Billboard number ones"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-08-26/"
hot <- "#E4572E"; cool <- "#3E7CB1"; gold <- "#E9A03C"; ink <- "#22333B"

bb <- read_csv(paste0(base, "billboard.csv"), show_col_types = FALSE) |>
  mutate(day = as_date(date), year = year(day))

# ---- Plot 1: how a number one sounds -------------------------------------------
p1_dat <- bb |>
  select(year, bpm, energy, danceability, happiness, acousticness, length_sec) |>
  pivot_longer(-year) |>
  filter(!is.na(value)) |>
  mutate(name = factor(name,
    c("bpm", "energy", "danceability", "happiness", "acousticness", "length_sec"),
    c("Tempo (bpm)", "Energy", "Danceability", "Happiness", "Acousticness",
      "Length (seconds)")))

p1 <- ggplot(p1_dat, aes(year, value)) +
  geom_point(aes(colour = name), size = 0.7, alpha = 0.3) +
  geom_smooth(aes(colour = name), method = "loess", formula = y ~ x, span = 0.4,
              se = TRUE, linewidth = 1, fill = "grey85") +
  facet_wrap(~name, scales = "free_y") +
  scale_colour_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  scale_x_continuous(breaks = seq(1960, 2020, 20)) +
  labs(
    title    = "Sixty-seven years of number ones",
    subtitle = "Six audio features of every US chart-topper",
    x = NULL, y = NULL, caption = src
  )

ggsave("plot1.png", p1, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the genres of the top spot ------------------------------------------
p2_dat <- bb |>
  filter(!is.na(cdr_genre)) |>
  mutate(decade = 10 * (year %/% 10),
         genre = fct_lump_n(cdr_genre, 8, other_level = "Other genres", ties.method = "first")) |>
  count(decade, genre) |>
  mutate(share = n / sum(n), .by = decade)

p2 <- ggplot(p2_dat, aes(decade, share, fill = fct_reorder(genre, share, sum))) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), expand = c(0, 0),
                     labels = function(x) paste0(x, "s")) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "What kind of music tops the chart",
    subtitle = "Share of each decade's number ones by genre",
    x = NULL, y = "Share of number ones", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the longest runs at number one ---------------------------------------
p3_dat <- bb |>
  slice_max(weeks_at_number_one, n = 24, with_ties = FALSE) |>
  mutate(lab = fct_reorder(paste0(str_trunc(song, 30), " - ",
                                  str_trunc(artist, 20)), weeks_at_number_one))

p3 <- ggplot(p3_dat, aes(weeks_at_number_one, lab)) +
  geom_col(aes(fill = year), width = 0.72) +
  geom_text(aes(label = weeks_at_number_one), hjust = -0.3, size = 3.1,
            colour = "grey35") +
  scale_fill_viridis_c(option = "inferno", direction = -1, end = 0.9,
                       guide = cbar("Year it reached number one")) +
  scale_x_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "The longest stays at number one",
    subtitle = "Weeks at the top of the Billboard Hot 100",
    x = "Weeks at number one", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: the instruments of a hit ----------------------------------------------
instruments <- c(vocally_based = "Vocals", guitar_based = "Guitar",
                 bass_based = "Bass", piano_keyboard_based = "Piano or keyboard",
                 orchestral_strings = "Strings", horns_winds = "Horns and winds",
                 saxophone = "Saxophone", handclaps_snaps = "Handclaps",
                 falsetto_vocal = "Falsetto", harmonica = "Harmonica",
                 trumpet = "Trumpet", violin = "Violin", banjo = "Banjo",
                 cowbell = "Cowbell", sitar = "Sitar", flute_piccolo = "Flute")

p4_dat <- bb |>
  mutate(decade = 10 * (year %/% 10)) |>
  select(decade, all_of(names(instruments))) |>
  pivot_longer(-decade, names_to = "inst", values_to = "used") |>
  summarise(share = mean(used, na.rm = TRUE), .by = c(decade, inst)) |>
  mutate(inst = fct_reorder(instruments[inst], share, mean))

p4 <- ggplot(p4_dat, aes(factor(decade), inst, fill = share)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "rocket", direction = -1, labels = percent,
                       trans = "sqrt", breaks = c(0.02, 0.15, 0.5, 0.95),
                       guide = cbar("Share of the decade's number ones")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) paste0(x, "s")) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "What you hear on a number one",
    subtitle = "Share of each decade's chart-toppers featuring the instrument",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.2, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: tempo against energy ---------------------------------------------------
p5_dat <- bb |> filter(!is.na(bpm), !is.na(energy))
p5_lab <- bind_rows(slice_max(p5_dat, bpm, n = 4, with_ties = FALSE),
                    slice_min(p5_dat, bpm, n = 4, with_ties = FALSE),
                    slice_max(p5_dat, energy, n = 3, with_ties = FALSE),
                    slice_min(p5_dat, energy, n = 3, with_ties = FALSE)) |>
  distinct(song, .keep_all = TRUE)

p5 <- ggplot(p5_dat, aes(bpm, energy)) +
  geom_point(aes(colour = year, size = weeks_at_number_one), alpha = 0.75) +
  geom_text_repel(data = p5_lab, aes(label = str_trunc(song, 26)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 4, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year")) +
  scale_size_area(max_size = 6, name = "Weeks at number one") +
  labs(
    title    = "Tempo against energy",
    subtitle = "Every US number one with both features measured",
    x = "Beats per minute", y = "Energy (0-100)", caption = src
  )

ggsave("plot5.png", p5, width = 9.6, height = 6.4, dpi = 300, bg = "white")
