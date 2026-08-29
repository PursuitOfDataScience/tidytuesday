# TidyTuesday 2025-08-12 -- Climate Attribution Studies
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-08-12
# 744 studies asking whether climate change made an extreme event worse.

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

src <- "Source: TidyTuesday 2025-08-12 - Carbon Brief attribution studies database"
worse <- "#A4243B"; none <- "#8A8D91"; less <- "#2A6F97"; unclear <- "#E9A03C"
cpal <- c(`More severe or more likely` = worse,
          `No discernible human influence` = none,
          `Decrease, less severe or less likely` = less,
          `Insufficient data or inconclusive` = unclear)

att <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-08-12/attribution_studies.csv",
  show_col_types = FALSE
) |>
  mutate(verdict = case_when(
    str_starts(classification, "More severe") ~ "More severe or more likely",
    str_starts(classification, "No discernible") ~ "No discernible human influence",
    str_starts(classification, "Decrease") ~ "Decrease, less severe or less likely",
    TRUE ~ "Insufficient data or inconclusive"),
    verdict = factor(verdict, names(cpal)))

# ---- Plot 1: the verdicts ----------------------------------------------------------
p1 <- att |>
  count(event_type, verdict) |>
  mutate(total = sum(n), .by = event_type) |>
  mutate(event_type = fct_reorder(event_type, total)) |>
  ggplot(aes(n, event_type, fill = verdict)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = cpal, name = NULL,
                    labels = function(x) str_wrap(x, 24)) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "What attribution studies conclude",
    subtitle = "Studies by kind of extreme event and verdict",
    x = "Studies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.8, height = 6, dpi = 300, bg = "white")

# ---- Plot 2: a field that grew ------------------------------------------------------
p2 <- att |>
  filter(!is.na(publication_year)) |>
  count(publication_year, rapid_study) |>
  ggplot(aes(publication_year, n, fill = rapid_study)) +
  geom_col(width = 0.82) +
  scale_fill_manual(values = c(Yes = worse, No = "#264653"), name = NULL,
                    labels = c(Yes = "Rapid attribution study",
                               No = "Standard study")) +
  scale_x_continuous(breaks = seq(2004, 2024, 4)) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Attribution science takes off",
    subtitle = "Studies published each year",
    x = NULL, y = "Studies", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: where the events happened -----------------------------------------------
p3_dat <- att |>
  count(cb_region, event_type) |>
  mutate(total = sum(n), .by = cb_region) |>
  mutate(cb_region = fct_reorder(str_trunc(cb_region, 34), total),
         event_type = fct_reorder(event_type, n, sum))

p3 <- ggplot(p3_dat, aes(n, cb_region, fill = event_type)) +
  geom_col(width = 0.74) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "Which regions have been studied",
    subtitle = "Studies by region and event type",
    x = "Studies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the verdict rate over time -----------------------------------------------
p4 <- att |>
  filter(!is.na(publication_year), publication_year >= 2011) |>
  count(publication_year, verdict) |>
  mutate(share = n / sum(n), .by = publication_year) |>
  ggplot(aes(publication_year, share, fill = verdict)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = cpal, name = NULL,
                    labels = function(x) str_wrap(x, 24)) +
  scale_x_continuous(breaks = seq(2012, 2024, 3), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Verdicts have not shifted much",
    subtitle = "Share of each year's studies reaching each conclusion",
    x = NULL, y = "Share of studies", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: the countries studied most ------------------------------------------------
p5_dat <- att |>
  filter(!is.na(iso_country_code)) |>
  count(iso_country_code, verdict) |>
  mutate(total = sum(n), .by = iso_country_code) |>
  filter(iso_country_code %in% head(unique(iso_country_code[order(-total)]), 22)) |>
  mutate(iso_country_code = fct_reorder(iso_country_code, total))

p5 <- ggplot(p5_dat, aes(n, iso_country_code, fill = verdict)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = cpal, name = NULL,
                    labels = function(x) str_wrap(x, 24)) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The most-studied countries",
    subtitle = "Attribution studies by ISO country code",
    x = "Studies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 6.4, dpi = 300, bg = "white")
