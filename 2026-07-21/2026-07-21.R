# TidyTuesday 2026-07-21 -- Near-Death Experiences
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-07-21
# 589 first-person near-death-experience accounts with Greyson scores and AI tags.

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
src   <- "Source: TidyTuesday 2026-07-21 - Near-Death Experience Research Foundation archive"
night <- "#14161C"
glow  <- c("#FFE082", "#F7B32B", "#E4572E", "#8367C7", "#4EA5D9")

nde <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-07-21/nde_experiences.csv",
  show_col_types = FALSE
) |>
  mutate(exp_year = year(exp_date), gender = factor(gender, c("F", "M"),
                                                    c("Women", "Men")))

# ---- Plot 1: the Greyson scale ------------------------------------------------------
p1 <- nde |>
  filter(!is.na(greyson_score)) |>
  ggplot(aes(greyson_score, fill = gender)) +
  geom_histogram(binwidth = 1, colour = night, linewidth = 0.3) +
  geom_vline(xintercept = 7, colour = "#FFE082", linewidth = 1) +
  annotate("text", x = 7.6, y = Inf, vjust = 1.8, hjust = 0, size = 3.3,
           colour = "#FFE082", label = "7 = threshold for an NDE") +
  scale_fill_manual(values = c(Women = "#E4572E", Men = "#4EA5D9"), name = NULL) +
  scale_x_continuous(breaks = seq(0, 32, 4)) +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "How the accounts score on the Greyson scale",
    subtitle = "Greyson NDE scale, 0 to 32",
    x = "Greyson score", y = "Accounts", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = night)

# ---- Plot 2: the features the accounts report ----------------------------------------
feats <- c(ai_clinical = "Clinical death context", ai_obe = "Out-of-body",
           ai_unity = "Sense of unity", ai_esp = "Extrasensory knowledge",
           ai_hellish = "Hellish imagery", ai_world_future = "Visions of the future",
           ai_past_lives = "Past lives", ai_aliens = "Aliens")

p2_dat <- nde |>
  select(gender, all_of(names(feats))) |>
  pivot_longer(-gender, names_to = "feature", values_to = "present") |>
  summarise(share = mean(present), n = sum(present), .by = c(gender, feature)) |>
  mutate(feature = fct_reorder(feats[feature], share, mean))

p2 <- ggplot(p2_dat, aes(share, feature, fill = gender)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.68) +
  scale_fill_manual(values = c(Women = "#E4572E", Men = "#4EA5D9"), name = NULL) +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "What people report seeing",
    subtitle = "Share of accounts tagged with each feature",
    x = "Share of accounts", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot2.png", p2, width = 9.4, height = 5.6, dpi = 300, bg = night)

# ---- Plot 3: length against intensity --------------------------------------------------
p3_dat <- nde |>
  filter(!is.na(greyson_score), narrative_length > 100, narrative_length < 60000)

p3 <- ggplot(p3_dat, aes(narrative_length, greyson_score)) +
  geom_point(aes(colour = ai_obe), size = 2, alpha = 0.6) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "#FFE082", se = TRUE,
              fill = "grey30", linewidth = 1) +
  scale_colour_manual(values = c(`TRUE` = "#E4572E", `FALSE` = "#4EA5D9"),
                      name = NULL, labels = c(`TRUE` = "Out-of-body reported",
                                              `FALSE` = "No out-of-body")) +
  scale_x_log10(labels = comma) +
  labs(
    title    = "Longer accounts score higher",
    subtitle = "Greyson score against the length of the written narrative, log scale",
    x = "Characters in the narrative", y = "Greyson score", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot3.png", p3, width = 9.2, height = 5.8, dpi = 300, bg = night)

# ---- Plot 4: when the experiences happened ------------------------------------------------
p4_dat <- nde |>
  filter(!is.na(exp_year), exp_year >= 1930, exp_year <= 2026) |>
  count(decade = 10 * (exp_year %/% 10), classification) |>
  mutate(classification = fct_lump_n(classification, 4,
                                     other_level = "Other classifications", ties.method = "first")) |>
  summarise(n = sum(n), .by = c(decade, classification))

p4 <- ggplot(p4_dat, aes(decade, n, fill = fct_reorder(classification, n, sum))) +
  geom_col(width = 9) +
  scale_fill_manual(values = c("#4EA5D9", "#F7B32B", "#E4572E", "#8367C7",
                               "grey55"), name = NULL) +
  scale_x_continuous(breaks = seq(1930, 2020, 10)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "When the experiences are dated",
    subtitle = "Accounts by decade of the reported experience",
    x = NULL, y = "Accounts", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = night)

# ---- Plot 5: where the accounts come from ---------------------------------------------------
p5_dat <- nde |>
  filter(!is.na(country)) |>
  count(country, language) |>
  mutate(total = sum(n), .by = country) |>
  filter(country %in% head(unique(country[order(-total)]), 20)) |>
  mutate(lang = fct_lump_n(language, 4, w = n, other_level = "Other languages", ties.method = "first"),
         country = fct_reorder(str_trunc(country, 24), total)) |>
  summarise(n = sum(n), .by = c(country, lang))

p5 <- ggplot(p5_dat, aes(n, country, fill = lang)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c("#4EA5D9", "#F7B32B", "#E4572E", "#8367C7",
                               "grey55"), name = NULL) +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Where the accounts were submitted from",
    subtitle = "Accounts per country and language, log scale",
    x = "Accounts", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot5.png", p5, width = 9.2, height = 6.2, dpi = 300, bg = night)
