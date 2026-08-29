# TidyTuesday 2026-08-18 -- IELTS Test Taker Performance
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-08-18
# Band distributions and mean scores by first language, nationality and reason.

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

src  <- "Source: TidyTuesday 2026-08-18 - IELTS test taker performance statistics"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-18/"
acad <- "#2A6F97"; gen <- "#E76F51"; band_pal <- c("#264653", "#2A9D8F", "#E9C46A",
                                                   "#F4A261", "#E76F51")

band_lv <- c("<4", "4", "4.5", "5", "5.5", "6", "6.5", "7", "7.5", "8", "8.5", "9")

dlang <- read_csv(paste0(base, "demo_by_first_language.csv"), show_col_types = FALSE)
dnat  <- read_csv(paste0(base, "demo_by_nationality.csv"),    show_col_types = FALSE)
dres  <- read_csv(paste0(base, "demo_by_reasons.csv"),        show_col_types = FALSE)
plang <- read_csv(paste0(base, "performance_by_first_language.csv"),
                  show_col_types = FALSE)
pnat  <- read_csv(paste0(base, "performance_by_nationality.csv"),
                  show_col_types = FALSE)

tlab <- c(Academic = "Academic", General_Training = "General Training")

# ---- Plot 1: the band distribution ----------------------------------------------
p1 <- dlang |>
  filter(year == "2024-2025") |>
  summarise(percent = mean(percent), .by = c(type, band)) |>
  mutate(band = factor(band, band_lv)) |>
  ggplot(aes(band, percent, fill = type)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68) +
  scale_fill_manual(values = c(Academic = acad, General_Training = gen),
                    labels = tlab, name = NULL) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Where IELTS candidates land",
    subtitle = "Mean share of candidates in each band, 2024-25",
    x = "Overall band", y = "Share of candidates", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the four skills by first language ------------------------------------
overall_lang <- plang |>
  filter(year == "2024-2025", type == "Academic", part == "overall") |>
  select(language, overall = score)

p2_dat <- plang |>
  filter(year == "2024-2025", type == "Academic", part != "overall") |>
  left_join(overall_lang, by = "language") |>
  mutate(language = fct_reorder(language, overall),
         part = factor(str_to_title(part),
                       c("Listening", "Reading", "Writing", "Speaking")))

p2 <- ggplot(p2_dat, aes(part, language, fill = score)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  scale_fill_viridis_c(option = "viridis", direction = -1,
                       guide = cbar("Mean band score")) +
  scale_x_discrete(expand = c(0, 0), labels = str_to_title) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Academic IELTS scores by first language",
    subtitle = "Mean band in each skill, 2024-25",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot2.png", p2, width = 8.6, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 3: which skill is hardest -------------------------------------------------
p3_dat <- plang |>
  filter(part != "overall") |>
  mutate(part = factor(str_to_title(part),
                       c("Listening", "Reading", "Writing", "Speaking")))

p3 <- ggplot(p3_dat, aes(score, part, fill = type)) +
  geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.65, linewidth = 0.35,
               colour = "grey30", position = position_dodge(width = 0.7)) +
  geom_point(position = position_jitterdodge(jitter.height = 0.12,
                                             dodge.width = 0.7),
             size = 0.9, alpha = 0.3, colour = "grey25", show.legend = FALSE) +
  scale_fill_manual(values = c(Academic = acad, General_Training = gen),
                    labels = tlab, name = NULL) +
  labs(
    title    = "Writing is the hardest paper",
    subtitle = "Mean band by skill across 53 first languages and three years",
    x = "Mean band score", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: the nationality league table -------------------------------------------
p4_dat <- pnat |>
  filter(part == "overall", year == "2024-2025") |>
  select(nationality, type, score) |>
  pivot_wider(names_from = type, values_from = score) |>
  drop_na() |>
  mutate(nationality = fct_reorder(nationality, Academic))

p4 <- ggplot(p4_dat, aes(y = nationality)) +
  geom_segment(aes(x = Academic, xend = General_Training, yend = nationality),
               colour = "grey84", linewidth = 1) +
  geom_point(aes(x = Academic, colour = "Academic"), size = 2.6) +
  geom_point(aes(x = General_Training, colour = "General Training"), size = 2.6) +
  scale_colour_manual(values = c(Academic = acad, `General Training` = gen),
                      name = NULL) +
  labs(
    title    = "Overall IELTS band by nationality, 2024-25",
    subtitle = "Academic against General Training candidates",
    x = "Mean overall band", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot4.png", p4, width = 9, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 5: why people take the test ------------------------------------------------
p5_dat <- dres |>
  filter(year == "2024-2025") |>
  mutate(band = factor(band, band_lv),
         band_group = case_when(band %in% c("<4", "4", "4.5", "5") ~ "Below 5.5",
                                band %in% c("5.5", "6") ~ "5.5 to 6",
                                band %in% c("6.5", "7") ~ "6.5 to 7",
                                TRUE ~ "7.5 and above"),
         band_group = factor(band_group, c("Below 5.5", "5.5 to 6", "6.5 to 7",
                                           "7.5 and above"))) |>
  summarise(percent = sum(percent), .by = c(type, reason, band_group)) |>
  mutate(reason = fct_reorder(str_trunc(reason, 40),
                              percent * (band_group == "7.5 and above"), sum))

p5 <- ggplot(p5_dat, aes(percent, reason, fill = band_group)) +
  geom_col(width = 0.74) +
  facet_wrap(~tlab[type]) +
  scale_fill_manual(values = band_pal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Why candidates sit the test, and how they do",
    subtitle = "Share of candidates in each band group, 2024-25",
    x = "Share of candidates", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 10, height = 5.8, dpi = 300, bg = "white")
