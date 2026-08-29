# TidyTuesday 2025-06-03 -- Project Gutenberg
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-06-03
# 79,491 Project Gutenberg works, their authors, languages and subjects.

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

src  <- "Source: TidyTuesday 2025-06-03 - {gutenbergr} (David Robinson & Myfanwy Johnston)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-06-03/"
ink <- "#2F3E46"; page <- "#C9A227"; leather <- "#7B3F00"; sea <- "#1B7A8C"

meta     <- read_csv(paste0(base, "gutenberg_metadata.csv"),  show_col_types = FALSE)
authors  <- read_csv(paste0(base, "gutenberg_authors.csv"),   show_col_types = FALSE)
langs    <- read_csv(paste0(base, "gutenberg_languages.csv"), show_col_types = FALSE)
subjects <- read_csv(paste0(base, "gutenberg_subjects.csv"),  show_col_types = FALSE)

# ---- Plot 1: the languages of the library --------------------------------------
p1_dat <- meta |>
  count(language) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(language = fct_reorder(language, n))

p1 <- ggplot(p1_dat, aes(n, language)) +
  geom_segment(aes(x = 1, xend = n, yend = language), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_viridis_c(option = "cividis", direction = -1, trans = "log10",
                         guide = "none") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.07))) +
  labs(
    title    = "Project Gutenberg speaks 119 languages",
    subtitle = "Works per language code, log scale",
    x = "Works", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: when the authors lived ---------------------------------------------
p2_dat <- authors |>
  filter(!is.na(birthdate), birthdate > 1300, birthdate <= 2000) |>
  mutate(lifespan = deathdate - birthdate)

p2 <- ggplot(p2_dat, aes(birthdate)) +
  geom_histogram(aes(fill = after_stat(count)), binwidth = 10, boundary = 0,
                 colour = "white", linewidth = 0.2) +
  scale_fill_viridis_c(option = "cividis", direction = -1, guide = "none") +
  scale_x_continuous(breaks = seq(1300, 2000, 100)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "When Gutenberg's authors were born",
    subtitle = "Authors with a recorded birth year, in ten-year bins",
    x = "Year of birth", y = "Authors", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the most-represented authors ----------------------------------------
p3_dat <- meta |>
  filter(!is.na(author), !author %in% c("Various", "Anonymous", "Unknown")) |>
  count(author) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  left_join(select(authors, author, birthdate), by = "author") |>
  distinct(author, .keep_all = TRUE) |>
  mutate(author = fct_reorder(str_trunc(author, 32), n))

p3 <- ggplot(p3_dat, aes(n, author)) +
  geom_col(aes(fill = birthdate), width = 0.72) +
  scale_fill_viridis_c(option = "magma", direction = -1, end = 0.9,
                       guide = cbar("Author's year of birth")) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Who fills the shelves",
    subtitle = "Works per author, excluding Various and Anonymous",
    x = "Works", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 4: the subject headings -------------------------------------------------
p4_dat <- subjects |>
  filter(subject_type == "lcsh", !is.na(subject)) |>
  count(subject) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(subject = fct_reorder(str_trunc(subject, 40), n))

p4 <- ggplot(p4_dat, aes(n, subject, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#E7D9B0", page, leather), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What Project Gutenberg is about",
    subtitle = "Most common Library of Congress subject headings",
    x = "Works", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 5: how long the authors lived --------------------------------------------
p5_dat <- authors |>
  filter(!is.na(birthdate), !is.na(deathdate), birthdate > 1300,
         deathdate <= 2024, deathdate > birthdate, deathdate - birthdate < 110) |>
  mutate(century = 100 * (birthdate %/% 100) + 1,
         lifespan = deathdate - birthdate) |>
  filter(century >= 1501)

p5 <- ggplot(p5_dat, aes(factor(century), lifespan)) +
  geom_violin(aes(fill = century), colour = NA, alpha = 0.55, scale = "width") +
  geom_boxplot(width = 0.16, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  scale_fill_viridis_c(option = "cividis", direction = -1, guide = "none") +
  scale_x_discrete(labels = function(x) paste0(as.integer(x) %/% 100 + 1, "th c.")) +
  labs(
    title    = "How long a Gutenberg author lived",
    subtitle = "Lifespan by century of birth",
    x = "Century of birth", y = "Age at death (years)", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5.4, dpi = 300, bg = "white")
