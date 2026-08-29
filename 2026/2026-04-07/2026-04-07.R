# TidyTuesday 2026-04-07 -- Repair Cafe Records
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-04-07
# 178,749 repair attempts logged by volunteer repair cafes worldwide.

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

src  <- "Source: TidyTuesday 2026-04-07 - Repair Cafe International / Open Repair Alliance"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-07/"
fix <- "#4F772D"; part <- "#E9A03C"; fail <- "#A4243B"; steel <- "#4A5759"
rpal <- c(Repaired = fix, `Partly repaired` = part, `Not repaired` = fail)

rep <- read_csv(paste0(base, "repairs.csv"), show_col_types = FALSE) |>
  mutate(outcome = case_when(repaired %in% c("yes", "ja") ~ "Repaired",
                             repaired == "half" ~ "Partly repaired",
                             repaired == "no" ~ "Not repaired",
                             TRUE ~ NA_character_),
         outcome = factor(outcome, names(rpal)),
         year = year(repair_date))

# ---- Plot 1: the movement grows -----------------------------------------------------
p1 <- rep |>
  filter(!is.na(outcome), year >= 2010, year <= 2025) |>
  count(year, outcome) |>
  ggplot(aes(year, n, fill = outcome)) +
  geom_col(width = 0.82) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_x_continuous(breaks = seq(2010, 2025, 3)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Repairs logged each year",
    subtitle = "Outcomes recorded by volunteer repair cafes",
    x = NULL, y = "Repair attempts", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: what gets fixed --------------------------------------------------------
p2_dat <- rep |>
  filter(!is.na(outcome), !is.na(category)) |>
  count(category, outcome) |>
  mutate(total = sum(n), .by = category) |>
  mutate(category = fct_reorder(str_trunc(category, 34),
                                n * (outcome == "Repaired") / total, sum))

p2 <- ggplot(p2_dat, aes(n, category, fill = outcome)) +
  geom_col(position = "fill", width = 0.72) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Which things can be saved",
    subtitle = "Share of repair attempts by outcome and product category",
    x = "Share of attempts", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the most-repaired products -----------------------------------------------
p3_dat <- rep |>
  filter(!is.na(outcome), !is.na(kind_of_product)) |>
  summarise(attempts = n(), fixed = mean(outcome == "Repaired"),
            .by = kind_of_product) |>
  slice_max(attempts, n = 24, with_ties = FALSE) |>
  mutate(kind_of_product = fct_reorder(str_trunc(kind_of_product, 30), attempts))

p3 <- ggplot(p3_dat, aes(attempts, kind_of_product)) +
  geom_segment(aes(x = 0, xend = attempts, yend = kind_of_product),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = fixed), size = 4.6) +
  scale_colour_gradientn(colours = c(fail, part, fix), labels = percent,
                         guide = cbar("Share fully repaired")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "What people bring to a repair cafe",
    subtitle = "Attempts per product type",
    x = "Repair attempts", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 4: repairability against success --------------------------------------------
p4_dat <- rep |>
  filter(!is.na(outcome), !is.na(repairability)) |>
  count(repairability, outcome) |>
  mutate(share = n / sum(n), .by = repairability)

p4 <- ggplot(p4_dat, aes(repairability, share, fill = outcome)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_x_continuous(breaks = 0:10, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The repairability score does what it says",
    subtitle = "Outcome by the volunteer's repairability rating",
    x = "Repairability score assigned by the repairer",
    y = "Share of attempts", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the countries and the brands ---------------------------------------------
p5_dat <- rep |>
  filter(!is.na(outcome), !is.na(brand), brand != "Unknown/n.a.") |>
  count(brand, country) |>
  mutate(total = sum(n), .by = brand) |>
  filter(brand %in% head(unique(brand[order(-total)]), 18)) |>
  mutate(country = fct_lump_n(country, 6, w = n, other_level = "Elsewhere", ties.method = "first"),
         brand = fct_reorder(brand, total)) |>
  summarise(n = sum(n), .by = c(brand, country))

p5 <- ggplot(p5_dat, aes(n, brand, fill = country)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The brands that turn up on the bench",
    subtitle = "Repair attempts by brand and country of the cafe",
    x = "Repair attempts", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.6, height = 6, dpi = 300, bg = "white")
