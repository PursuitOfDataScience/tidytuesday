# TidyTuesday 2026-04-21 -- WHO Global Health Expenditure
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-04-21
# Health spending, financing schemes and spending purposes for 195 countries.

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

src  <- "Source: TidyTuesday 2026-04-21 - WHO Global Health Expenditure Database"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-04-21/"
gov <- "#2A6F97"; oop <- "#A4243B"; vol <- "#E9A03C"; ext <- "#4F772D"

spend   <- read_csv(paste0(base, "health_spending.csv"),   show_col_types = FALSE)
schemes <- read_csv(paste0(base, "financing_schemes.csv"), show_col_types = FALSE)
purpose <- read_csv(paste0(base, "spending_purpose.csv"),  show_col_types = FALSE)

# ---- Plot 1: who pays for health care ------------------------------------------
p1 <- schemes |>
  filter(unit == "% of current health expenditure") |>
  summarise(value = median(value), n = n(), .by = c(year, financing_scheme)) |>
  filter(n >= 20) |>
  mutate(financing_scheme = fct_reorder(str_trunc(financing_scheme, 40), value,
                                        .fun = max)) |>
  ggplot(aes(year, value, colour = financing_scheme)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.5) +
  scale_colour_viridis_d(option = "mako", direction = -1, end = 0.9, name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2023, 4)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(
    title    = "Who pays for health care",
    subtitle = "Median share of current health spending by financing scheme",
    x = NULL, y = "Share of health spending", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: out-of-pocket burden ---------------------------------------------------
p2_dat <- schemes |>
  filter(unit == "% of current health expenditure",
         str_starts(financing_scheme, "Household out-of-pocket"),
         year == 2022) |>
  slice_max(value, n = 26, with_ties = FALSE) |>
  mutate(country_name = fct_reorder(str_trunc(country_name, 30), value))

p2 <- ggplot(p2_dat, aes(value, country_name, fill = value)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#F0C3AF", oop, "#5C1218"), guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Where patients pay out of pocket",
    subtitle = "Household out-of-pocket share of health spending, 2022",
    x = "Share of current health expenditure", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: spending per head against out-of-pocket -------------------------------
per_head <- spend |>
  filter(indicator_code == "che_usd2023", year == 2022) |>
  select(iso3_code, country_name, total = value)

oop_share <- schemes |>
  filter(unit == "% of current health expenditure",
         str_starts(financing_scheme, "Household out-of-pocket"),
         year == 2022) |>
  select(iso3_code, oop = value)

p3_dat <- inner_join(per_head, oop_share, by = "iso3_code")
p3_lab <- bind_rows(slice_max(p3_dat, total, n = 8, with_ties = FALSE),
                    slice_max(p3_dat, oop, n = 6, with_ties = FALSE))

p3 <- ggplot(p3_dat, aes(total, oop)) +
  geom_smooth(method = "loess", formula = y ~ x, colour = "grey35",
              fill = "grey88", linewidth = 0.9) +
  geom_point(aes(colour = oop), size = 2.6, alpha = 0.85) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(country_name, 26)),
                  size = 2.9, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_gradientn(colours = c(gov, vol, oop), guide = "none") +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Total health spending against the out-of-pocket share",
    subtitle = "Total health spending against the out-of-pocket share, 2022",
    x = "Current health expenditure, constant 2023 US$ (log scale)",
    y = "Out-of-pocket share", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: what the money buys ------------------------------------------------------
p4 <- purpose |>
  filter(unit == "% of current health expenditure") |>
  summarise(value = median(value), .by = c(year, spending_purpose)) |>
  mutate(spending_purpose = fct_reorder(str_trunc(spending_purpose, 38), value,
                                        .fun = max)) |>
  ggplot(aes(year, value, fill = spending_purpose)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_x_continuous(breaks = 2016:2023, expand = c(0, 0)) +
  scale_y_continuous(labels = label_percent(scale = 1),
                     expand = expansion(c(0, 0.04))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "What health budgets are spent on",
    subtitle = "Median country share by purpose of spending",
    x = NULL, y = "Share of current health expenditure", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: government against private ---------------------------------------------------
p5_dat <- spend |>
  filter(unit == "% of current health expenditure",
         indicator_code %in% c("gghed_che", "pvtd_che", "ext_che")) |>
  summarise(value = median(value), .by = c(year, expenditure_type)) |>
  mutate(expenditure_type = str_trunc(expenditure_type, 44))

p5 <- ggplot(p5_dat, aes(year, value, colour = expenditure_type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c(gov, oop, ext) |>
                        setNames(sort(unique(p5_dat$expenditure_type))),
                      name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2023, 4)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 3)) +
  labs(
    title    = "Government, private and external funding",
    subtitle = "Median country share of current health expenditure",
    x = NULL, y = "Share of health spending", caption = src
  )

ggsave("plot5.png", p5, width = 9.6, height = 6, dpi = 300, bg = "white")
