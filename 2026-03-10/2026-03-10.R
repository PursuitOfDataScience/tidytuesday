# TidyTuesday 2026-03-10 -- Words of Estimative Probability
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-03-10
# 5,174 people put a number on nineteen probability phrases.

library(tidyverse)
library(scales)
library(ggridges)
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

src  <- "Source: TidyTuesday 2026-03-10 - words of estimative probability survey"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-03-10/"
low <- "#2A6F97"; high <- "#A4243B"; mid <- "#E9A03C"

abs_j <- read_csv(paste0(base, "absolute_judgements.csv"),  show_col_types = FALSE)
pairs <- read_csv(paste0(base, "pairwise_comparisons.csv"), show_col_types = FALSE)
meta  <- read_csv(paste0(base, "respondent_metadata.csv"),  show_col_types = FALSE)

term_order <- abs_j |>
  summarise(med = median(probability), .by = term) |>
  arrange(med) |>
  pull(term)

abs_j <- abs_j |> mutate(term = factor(term, term_order))

# ---- Plot 1: what each phrase means ----------------------------------------------
p1 <- ggplot(abs_j, aes(probability, term, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 2.1, colour = "white", linewidth = 0.3,
                               rel_min_height = 0.004, bandwidth = 3) +
  scale_fill_gradientn(colours = c(low, mid, high), labels = percent_format(scale = 1),
                       guide = cbar("Probability given")) +
  scale_x_continuous(labels = label_percent(scale = 1), breaks = seq(0, 100, 20)) +
  labs(
    title    = "What people think these phrases mean",
    subtitle = "Probability assigned to each phrase by 5,174 respondents",
    x = "Probability", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.2, height = 8, dpi = 300, bg = "white")

# ---- Plot 2: the spread of disagreement -------------------------------------------
p2_dat <- abs_j |>
  summarise(median = median(probability), q1 = quantile(probability, 0.25),
            q3 = quantile(probability, 0.75), iqr = q3 - q1, .by = term) |>
  mutate(term = fct_reorder(term, iqr))

p2 <- ggplot(p2_dat, aes(y = term)) +
  geom_segment(aes(x = q1, xend = q3, yend = term, colour = iqr),
               linewidth = 2.6, lineend = "round") +
  geom_point(aes(x = median), colour = "white", size = 2) +
  scale_colour_viridis_c(option = "rocket", direction = -1,
                         guide = cbar("Interquartile range (points)")) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Which phrases people agree about",
    subtitle = "Interquartile range of the probabilities given; the dot is the median",
    x = "Probability", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: does a first language change the answer? -------------------------------
p3_dat <- abs_j |>
  inner_join(select(meta, response_id, english_background), by = "response_id") |>
  filter(!is.na(english_background)) |>
  mutate(bg = if_else(str_starts(english_background, "English is my first"),
                      "English first language", "English not first language")) |>
  summarise(median = median(probability), .by = c(term, bg)) |>
  pivot_wider(names_from = bg, values_from = median)

p3 <- ggplot(p3_dat, aes(`English first language`, `English not first language`)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(aes(colour = `English first language`), size = 3.4) +
  geom_text_repel(aes(label = term), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.5, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_gradientn(colours = c(low, mid, high), guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  coord_equal() +
  labs(
    title    = "First-language English speakers and everyone else",
    subtitle = "Median probability assigned to each phrase",
    x = "English is a first language", y = "English is not a first language",
    caption = src
  )

ggsave("plot3.png", p3, width = 8.6, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 4: which phrase wins a head-to-head ----------------------------------------
p4_dat <- pairs |>
  mutate(winner = selected,
         loser = if_else(selected == term1, term2, term1)) |>
  count(winner, loser) |>
  mutate(winner = factor(winner, term_order),
         loser = factor(loser, term_order))

p4 <- ggplot(p4_dat, aes(loser, winner, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = comma,
                       guide = cbar("Times the row phrase was chosen")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  coord_equal() +
  labs(
    title    = "Head-to-head: which phrase means more?",
    subtitle = "Rows are the phrase chosen as more likely; columns are the phrase rejected",
    x = "Phrase not chosen", y = "Phrase chosen", caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.72)),
        axis.text.y = element_text(size = rel(0.72)))

ggsave("plot4.png", p4, width = 9, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 5: who answered ----------------------------------------------------------
p5_dat <- meta |>
  filter(!is.na(age_band), !is.na(education_level)) |>
  count(age_band, education_level) |>
  mutate(education_level = factor(education_level,
    c("Less than high school", "High school", "Some college", "Bachelor",
      "Postgraduate")))

p5 <- ggplot(p5_dat, aes(age_band, n, fill = education_level)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_d(option = "viridis", direction = -1, end = 0.92, name = NULL) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Who answered the survey",
    subtitle = "Respondents by age band and highest qualification",
    x = "Age band", y = "Respondents", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9.4, height = 5.4, dpi = 300, bg = "white")
