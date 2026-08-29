# TidyTuesday 2025-03-11 -- Pixar Films
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-03-11
# 27 Pixar features and the scores critics gave them.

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

src  <- "Source: TidyTuesday 2025-03-11 - {pixarfilms} package (Eric Leung)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-03-11/"
lamp <- "#F5C518"; teal <- "#2A9D8F"; coral <- "#E76F51"; navy <- "#264653"

films <- read_csv(paste0(base, "pixar_films.csv"),    show_col_types = FALSE)
resp  <- read_csv(paste0(base, "public_response.csv"), show_col_types = FALSE)

pix <- films |>
  filter(!is.na(film)) |>
  left_join(resp, by = "film") |>
  mutate(year = year(release_date))

# ---- Plot 1: thirty years of Pixar --------------------------------------------
p1 <- pix |>
  filter(!is.na(rotten_tomatoes)) |>
  ggplot(aes(release_date, rotten_tomatoes)) +
  geom_segment(aes(xend = release_date, yend = 40), colour = "grey87",
               linewidth = 0.5) +
  geom_point(aes(colour = metacritic, size = run_time)) +
  geom_text_repel(aes(label = film), size = 2.9, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Metacritic score")) +
  scale_size_area(max_size = 7, name = "Running time (minutes)") +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  scale_y_continuous(limits = c(38, 102)) +
  labs(
    title    = "Every Pixar film and its Tomatometer",
    subtitle = "Rotten Tomatoes score at release date",
    x = NULL, y = "Rotten Tomatoes score", caption = src
  )

ggsave("plot1.png", p1, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: critics against critics -------------------------------------------
p2_dat <- pix |>
  select(film, year, rotten_tomatoes, metacritic, critics_choice) |>
  pivot_longer(c(metacritic, critics_choice), names_to = "source",
               values_to = "score") |>
  filter(!is.na(score), !is.na(rotten_tomatoes)) |>
  mutate(source = factor(source, c("metacritic", "critics_choice"),
                         c("Metacritic", "Critics' Choice")))

p2 <- ggplot(p2_dat, aes(rotten_tomatoes, score, colour = source)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(size = 3, alpha = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.9) +
  scale_colour_manual(values = c(Metacritic = navy, `Critics' Choice` = coral),
                      name = NULL) +
  coord_equal() +
  labs(
    title    = "Three scoring panels, one ranking",
    subtitle = "Metacritic and Critics' Choice scores against the Tomatometer",
    x = "Rotten Tomatoes score", y = "Other score", caption = src
  )

ggsave("plot2.png", p2, width = 8.4, height = 8, dpi = 300, bg = "white")

# ---- Plot 3: how long a Pixar film runs ---------------------------------------
p3 <- pix |>
  filter(!is.na(run_time)) |>
  mutate(film = fct_reorder(film, run_time)) |>
  ggplot(aes(run_time, film, fill = year)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = run_time), hjust = -0.3, size = 3, colour = "grey35") +
  scale_fill_viridis_c(option = "cividis", guide = cbar("Year of release")) +
  scale_x_continuous(expand = expansion(c(0, 0.09))) +
  labs(
    title    = "Pixar films are getting longer",
    subtitle = "Running time in minutes",
    x = "Running time (minutes)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: rating and reception ---------------------------------------------
p4_dat <- pix |>
  filter(!is.na(film_rating), !is.na(rotten_tomatoes))

p4 <- ggplot(p4_dat, aes(film_rating, rotten_tomatoes)) +
  geom_boxplot(aes(fill = film_rating), width = 0.5, outlier.shape = NA,
               alpha = 0.5, linewidth = 0.4, colour = "grey30") +
  geom_jitter(aes(colour = cinema_score), width = 0.14, size = 3, alpha = 0.9) +
  geom_text_repel(aes(label = film), size = 2.7, colour = "grey25",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.4, force = 5,
                  seed = 4, max.overlaps = 16, segment.colour = "grey70") +
  scale_fill_manual(values = c(G = teal, PG = lamp, `Not Rated` = "grey70"),
                    guide = "none") +
  scale_colour_manual(values = c(`A+` = navy, A = teal, `A-` = coral),
                      na.value = "grey70", name = "CinemaScore") +
  labs(
    title    = "Certificate, CinemaScore and the Tomatometer",
    subtitle = "Every Pixar feature with a rating on record",
    x = "MPAA certificate", y = "Rotten Tomatoes score", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the release calendar ----------------------------------------------
p5 <- pix |>
  mutate(month = month(release_date, label = TRUE),
         decade = 10 * (year %/% 10)) |>
  count(month, decade) |>
  ggplot(aes(month, n, fill = factor(decade))) +
  geom_col(width = 0.8) +
  scale_fill_manual(values = c(`1990` = navy, `2000` = teal, `2010` = lamp,
                               `2020` = coral), name = NULL) +
  scale_y_continuous(breaks = 0:8, expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Pixar releases in summer and at Thanksgiving",
    subtitle = "Films released in each calendar month",
    x = NULL, y = "Films released", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5, dpi = 300, bg = "white")
