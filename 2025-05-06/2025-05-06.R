# TidyTuesday 2025-05-06 -- NSF Grant Terminations
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-05-06
# 1,041 National Science Foundation grants terminated in April 2025.

library(tidyverse)
library(scales)
library(maps)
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

src <- "Source: TidyTuesday 2025-05-06 - Grant Watch NSF terminations"
ink <- "#22333B"; cut <- "#A4243B"; keep <- "#2A6F97"; sand <- "#E9A03C"

nsf <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-05-06/nsf_terminations.csv",
  show_col_types = FALSE
)

# ---- Plot 1: which directorates lost grants -----------------------------------
p1_dat <- nsf |>
  filter(!is.na(directorate)) |>
  mutate(directorate = str_remove_all(directorate, '"')) |>
  summarise(grants = n(), dollars = sum(usaspending_obligated, na.rm = TRUE),
            .by = directorate) |>
  mutate(directorate = fct_reorder(str_trunc(directorate, 44), grants))

p1 <- ggplot(p1_dat, aes(grants, directorate)) +
  geom_segment(aes(x = 0, xend = grants, yend = directorate), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = dollars, colour = dollars)) +
  scale_colour_viridis_c(option = "rocket", direction = -1, trans = "log10",
                         labels = label_dollar(scale_cut = cut_short_scale()),
                         guide = cbar("Obligated funding terminated")) +
  scale_size_area(max_size = 9, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Where the terminated grants sat",
    subtitle = "Grants cancelled in April 2025 by NSF directorate",
    x = "Grants terminated", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: how big were the grants -------------------------------------------
p2_dat <- nsf |> filter(!is.na(usaspending_obligated), usaspending_obligated > 0)

p2 <- ggplot(p2_dat, aes(usaspending_obligated, fill = in_cruz_list)) +
  geom_histogram(bins = 34, colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = c(`TRUE` = cut, `FALSE` = keep), name = NULL,
                    labels = c(`TRUE` = "On the Cruz list",
                               `FALSE` = "Not on the Cruz list")) +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The size of a terminated grant",
    subtitle = "Obligated funding, log scale",
    x = "Obligated funding", y = "Grants", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the institutions hit hardest ---------------------------------------
p3_dat <- nsf |>
  summarise(grants = n(), dollars = sum(usaspending_obligated, na.rm = TRUE),
            .by = org_name) |>
  slice_max(dollars, n = 22, with_ties = FALSE) |>
  mutate(org_name = fct_reorder(str_trunc(org_name, 40), dollars))

p3 <- ggplot(p3_dat, aes(dollars, org_name, fill = grants)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_c(option = "mako", direction = -1,
                       guide = cbar("Grants terminated")) +
  scale_x_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The institutions that lost the most money",
    subtitle = "Obligated funding on terminated grants",
    x = "Obligated funding terminated", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 4: the map of the cuts -------------------------------------------------
st <- tibble(abb = state.abb, region = str_to_lower(state.name))

p4_dat <- nsf |>
  summarise(dollars = sum(usaspending_obligated, na.rm = TRUE), grants = n(),
            .by = org_state) |>
  inner_join(st, by = c("org_state" = "abb"))

p4 <- map_data("state") |>
  left_join(p4_dat, by = "region") |>
  ggplot(aes(long, lat, group = group, fill = dollars)) +
  geom_polygon(colour = "white", linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = label_dollar(scale_cut = cut_short_scale()),
                       na.value = "grey93",
                       guide = cbar("Obligated funding terminated (log scale)")) +
  labs(
    title    = "Terminated NSF funding by state",
    subtitle = "Total obligated funding on grants cancelled in April 2025",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: how much time was left --------------------------------------------
p5_dat <- nsf |>
  mutate(remaining = as.numeric(nsf_expected_end_date - termination_letter_date) / 365.25,
         directorate_abbrev = fct_lump_n(directorate_abbrev, 6,
                                         other_level = "Other", ties.method = "first")) |>
  filter(!is.na(remaining), remaining > -0.2, remaining < 6)

p5 <- ggplot(p5_dat, aes(remaining, fct_reorder(directorate_abbrev, remaining,
                                                median))) +
  geom_vline(xintercept = 0, colour = "grey70", linetype = "22") +
  geom_boxplot(aes(fill = directorate_abbrev), width = 0.58, outlier.shape = NA,
               alpha = 0.55, linewidth = 0.4, colour = "grey30") +
  geom_jitter(height = 0.15, size = 1.1, alpha = 0.35, colour = "grey25") +
  scale_fill_viridis_d(option = "turbo", end = 0.9, guide = "none") +
  labs(
    title    = "Years of funding cut short",
    subtitle = "Time between the termination letter and the grant's expected end date",
    x = "Years remaining when terminated", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 5.4, dpi = 300, bg = "white")
