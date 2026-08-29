# TidyTuesday 2026-04-28 -- US Agricultural Tariffs
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-04-28
# 461,738 agricultural tariff lines under 26 US trade agreements.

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

src  <- "Source: TidyTuesday 2026-04-28 - USITC tariff database"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-28/"
duty <- "#A4243B"; free <- "#4F772D"; mid <- "#E9A03C"; ink <- "#22333B"

tar   <- read_csv(paste0(base, "tariff_agricultural.csv"), show_col_types = FALSE)
codes <- read_csv(paste0(base, "tariff_codes.csv"),        show_col_types = FALSE)
agree <- read_csv(paste0(base, "agreements.csv"),          show_col_types = FALSE)
qty   <- read_csv(paste0(base, "quantity_codes.csv"),      show_col_types = FALSE)

tar <- tar |>
  mutate(hts8 = as.numeric(hts8),
         chapter = hts8 %/% 1000000,
         year = year(begin_effective_date))

chapters <- c(`1` = "Live animals", `2` = "Meat", `3` = "Fish", `4` = "Dairy",
  `5` = "Other animal products", `6` = "Live trees and plants",
  `7` = "Vegetables", `8` = "Fruit and nuts", `9` = "Coffee, tea, spices",
  `10` = "Cereals", `11` = "Milling products", `12` = "Oil seeds",
  `13` = "Gums and resins", `14` = "Vegetable plaiting", `15` = "Fats and oils",
  `16` = "Prepared meat and fish", `17` = "Sugar", `18` = "Cocoa",
  `19` = "Cereal preparations", `20` = "Prepared vegetables and fruit",
  `21` = "Miscellaneous edibles", `22` = "Beverages and spirits",
  `23` = "Animal feed", `24` = "Tobacco")

# ---- Plot 1: how many lines are duty free -------------------------------------------
p1_dat <- tar |>
  filter(!is.na(ad_val_rate), ad_val_rate <= 1) |>
  summarise(lines = n(), free = mean(ad_val_rate == 0),
            median = median(ad_val_rate), .by = agreement) |>
  filter(lines >= 500) |>
  mutate(agreement = fct_reorder(agreement, free))

p1 <- ggplot(p1_dat, aes(free, agreement)) +
  geom_segment(aes(x = 0, xend = free, yend = agreement), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = lines, colour = median)) +
  scale_colour_gradientn(colours = c(free, mid, duty), labels = percent,
                         guide = cbar("Median ad valorem rate")) +
  scale_size_area(max_size = 7, labels = comma, name = "Tariff lines") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "How much of each agreement is duty free",
    subtitle = "Share of agricultural tariff lines with a zero ad valorem rate",
    x = "Share of lines at zero duty", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the tariff by product chapter -------------------------------------------
p2_dat <- tar |>
  filter(agreement == "mfn", !is.na(ad_val_rate), ad_val_rate <= 1,
         chapter %in% as.integer(names(chapters))) |>
  mutate(chapter = fct_reorder(chapters[as.character(chapter)], ad_val_rate,
                               .fun = stats::median))

p2 <- ggplot(p2_dat, aes(ad_val_rate, chapter)) +
  geom_boxplot(aes(fill = after_stat(xmiddle)), width = 0.62,
               outlier.shape = NA, linewidth = 0.35, colour = "grey30",
               alpha = 0.85) +
  scale_fill_gradientn(colours = c(free, mid, duty), labels = percent,
                       guide = cbar("Median ad valorem rate")) +
  scale_x_continuous(labels = percent) +
  labs(
    title    = "Most-favoured-nation duty by product chapter",
    subtitle = "Distribution of ad valorem rates on agricultural lines",
    x = "Ad valorem rate", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: when the rates were set --------------------------------------------------
p3 <- tar |>
  filter(year >= 1990, year <= 2026) |>
  count(year, agreement) |>
  mutate(agreement = fct_lump_n(agreement, 9, w = n, other_level = "Other agreements", ties.method = "first")) |>
  summarise(n = sum(n), .by = c(year, agreement)) |>
  ggplot(aes(year, n, fill = fct_reorder(agreement, n, sum))) +
  geom_col(width = 0.9) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(breaks = seq(1990, 2025, 5)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "When each tariff line took effect",
    subtitle = "Agricultural tariff records by start year and agreement",
    x = NULL, y = "Tariff records", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: ad valorem against specific duty -------------------------------------------
p4_dat <- tar |>
  filter(ad_val_rate > 0, ad_val_rate <= 1, specific_rate > 0,
         specific_rate <= 20)

p4 <- ggplot(p4_dat, aes(ad_val_rate, specific_rate)) +
  geom_hex(bins = 40) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Tariff lines per cell")) +
  scale_x_continuous(labels = percent) +
  labs(
    title    = "Two ways to tax an import",
    subtitle = "Lines carrying both an ad valorem and a specific duty",
    x = "Ad valorem rate", y = "Specific rate", caption = src
  )

ggsave("plot4.png", p4, width = 9.2, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: how the code book measures things -------------------------------------------
p5_dat <- codes |>
  filter(!is.na(quantity_1_code)) |>
  count(quantity_1_code) |>
  left_join(qty, by = c("quantity_1_code" = "code")) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(lab = fct_reorder(paste0(quantity_1_code, " - ",
                                  str_trunc(coalesce(description, "unknown"), 24)), n))

p5 <- ggplot(p5_dat, aes(n, lab, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#C6D8E4", "#2A6F97", "#0F3550"),
                       guide = "none") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.05))) +
  labs(
    title    = "How the tariff schedule counts things",
    subtitle = "Primary quantity unit across all 27,360 tariff codes, log scale",
    x = "Tariff codes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 6, dpi = 300, bg = "white")
