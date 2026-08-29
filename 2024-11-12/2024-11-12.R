# TidyTuesday 2024-11-12 -- ISO Country Codes
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-11-12
# ISO 3166: 249 countries, 5,046 subdivisions and 31 withdrawn codes.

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

src  <- "Source: TidyTuesday 2024-11-12 - ISO 3166 country codes ({ISOcodes})"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-11-12/"
ink <- "#1D3557"; jade <- "#2A9D8F"; amber <- "#E9A03C"; rust <- "#A4243B"

countries <- read_csv(paste0(base, "countries.csv"),            show_col_types = FALSE)
subdiv    <- read_csv(paste0(base, "country_subdivisions.csv"), show_col_types = FALSE)
former    <- read_csv(paste0(base, "former_countries.csv"),     show_col_types = FALSE)

# ---- Plot 1: the 26 x 26 grid of two-letter codes ----------------------------
grid <- expand_grid(first = LETTERS, second = LETTERS) |>
  mutate(code = paste0(first, second)) |>
  left_join(transmute(countries, code = alpha_2, name), by = "code") |>
  mutate(state = case_when(
    !is.na(name)                       ~ "In use",
    code %in% substr(former$alpha_4, 1, 2) ~ "Withdrawn prefix",
    TRUE                               ~ "Unassigned"))

p1 <- ggplot(grid, aes(second, fct_rev(factor(first)), fill = state)) +
  geom_tile(colour = "white", linewidth = 1) +
  scale_fill_manual(values = c(`In use` = ink, `Withdrawn prefix` = amber,
                               Unassigned = "grey92"), name = NULL) +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  coord_equal() +
  labs(
    title    = "Which two-letter codes exist",
    subtitle = "All 676 combinations; 249 are assigned to a country or territory",
    x = "Second letter", y = "First letter", caption = src
  ) +
  theme_tt(grid = "none") +
  theme(panel.grid = element_blank())

ggsave("plot1.png", p1, width = 8.4, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 2: the most subdivided countries -----------------------------------
p2_dat <- subdiv |>
  filter(!is.na(alpha_2)) |>
  count(alpha_2) |>
  left_join(transmute(countries, alpha_2, name), by = "alpha_2") |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(name = fct_reorder(coalesce(name, alpha_2), n))

p2 <- ggplot(p2_dat, aes(n, name)) +
  geom_segment(aes(x = 0, xend = n, yend = name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradient(low = "#A8C6E8", high = ink, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Countries with the most ISO subdivisions",
    subtitle = "Entries in ISO 3166-2",
    x = "Subdivisions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: what a subdivision is called -------------------------------------
p3_dat <- subdiv |>
  count(type) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(type = fct_reorder(type, n))

p3 <- ggplot(p3_dat, aes(n, type, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#BFE3DE", jade, "#14524C"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Province, district, municipality",
    subtitle = "The 22 most common ISO subdivision types",
    x = "Subdivisions", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the codes that were withdrawn -----------------------------------
p4_dat <- former |>
  mutate(year = as.integer(str_extract(date_withdrawn, "^\\d{4}")),
         name = str_trunc(name, 44)) |>
  filter(!is.na(year)) |>
  arrange(year) |>
  mutate(name = fct_rev(fct_inorder(name)))

p4 <- ggplot(p4_dat, aes(year, name)) +
  geom_segment(aes(x = 1974, xend = year, yend = name), colour = "grey87",
               linewidth = 0.5) +
  geom_point(aes(colour = year), size = 3.4) +
  geom_text(aes(label = alpha_3), hjust = -0.5, size = 2.9, colour = "grey35") +
  scale_colour_viridis_c(option = "magma", direction = -1, end = 0.9,
                         guide = "none") +
  scale_x_continuous(limits = c(1974, 2020), breaks = seq(1975, 2015, 10)) +
  labs(
    title    = "Country codes that no longer exist",
    subtitle = "Year each code was withdrawn from ISO 3166",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.72)))

ggsave("plot4.png", p4, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: how many pieces a country is cut into ---------------------------
p5_dat <- subdiv |>
  filter(!is.na(alpha_2)) |>
  count(alpha_2)

p5 <- ggplot(p5_dat, aes(n)) +
  geom_histogram(bins = 30, fill = rust, colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = median(p5_dat$n), colour = ink, linewidth = 1) +
  annotate("text", x = median(p5_dat$n) * 1.2, y = Inf, vjust = 1.8, hjust = 0,
           size = 3.4, colour = ink,
           label = paste0("median ", median(p5_dat$n), " subdivisions")) +
  scale_x_log10() +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Most countries have a couple of dozen subdivisions",
    subtitle = "Subdivisions per country, log scale",
    x = "Subdivisions", y = "Countries", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.8, height = 5, dpi = 300, bg = "white")
