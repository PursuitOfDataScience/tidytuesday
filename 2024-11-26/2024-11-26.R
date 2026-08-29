# TidyTuesday 2024-11-26 -- US Customs and Border Protection Encounters
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-11-26
# Monthly CBP encounter counts, fiscal years 2020-2024.

library(tidyverse)
library(scales)
library(maps)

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

src  <- "Source: TidyTuesday 2024-11-26 - US Customs and Border Protection"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-11-26/"
navy <- "#1D3557"; rust <- "#A4243B"; sand <- "#E9A03C"; sage <- "#4F772D"

resp  <- read_csv(paste0(base, "cbp_resp.csv"),  show_col_types = FALSE)
state <- read_csv(paste0(base, "cbp_state.csv"), show_col_types = FALSE)

# Fiscal years run October to September.
add_date <- function(d) d |>
  mutate(mo = match(str_to_title(month_abbv), month.abb),
         cal_year = if_else(mo >= 10, fiscal_year - 1L, as.integer(fiscal_year)),
         date = make_date(cal_year, mo, 1))

resp  <- add_date(resp)
state <- add_date(state)

# ---- Plot 1: five years of monthly encounters --------------------------------
p1 <- resp |>
  summarise(n = sum(encounter_count), .by = c(date, component)) |>
  ggplot(aes(date, n, colour = component)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.4) +
  scale_colour_manual(values = c(`U.S. Border Patrol` = rust,
                                 `Office of Field Operations` = navy), name = NULL) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  scale_y_continuous(labels = comma) +
  labs(
    title    = "Monthly CBP encounters, 2019-2024",
    subtitle = "Encounters recorded by each part of the agency",
    x = NULL, y = "Encounters", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave("plot1.png", p1, width = 9.8, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: who is being encountered ----------------------------------------
p2 <- resp |>
  summarise(n = sum(encounter_count), .by = c(date, demographic)) |>
  mutate(share = n / sum(n), .by = date) |>
  mutate(demographic = fct_reorder(demographic, n, sum)) |>
  ggplot(aes(date, share, fill = demographic)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c(`Single Adults` = navy, FMUA = rust,
                               `UC / Single Minors` = sand,
                               `Accompanied Minors` = sage), name = NULL) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The make-up of monthly encounters",
    subtitle = "FMUA is a family-member unit adult; UC is an unaccompanied child",
    x = NULL, y = "Share of encounters", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: where people come from -------------------------------------------
p3_dat <- resp |>
  summarise(n = sum(encounter_count), .by = c(citizenship, fiscal_year)) |>
  mutate(total = sum(n), .by = citizenship) |>
  filter(citizenship %in% head(unique(citizenship[order(-total)]), 16)) |>
  mutate(citizenship = fct_reorder(str_to_title(citizenship), total))

p3 <- ggplot(p3_dat, aes(n, citizenship, fill = factor(fiscal_year))) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9,
                       name = "Fiscal year") +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Citizenship of people encountered",
    subtitle = "Encounters by fiscal year for the sixteen largest groups",
    x = "Encounters", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: sector by sector -------------------------------------------------
p4_dat <- resp |>
  filter(component == "U.S. Border Patrol") |>
  summarise(n = sum(encounter_count), .by = c(area_of_responsibility, fiscal_year)) |>
  mutate(total = sum(n), .by = area_of_responsibility) |>
  mutate(area = fct_reorder(str_remove(area_of_responsibility, " Sector$"), total))

p4 <- ggplot(p4_dat, aes(factor(fiscal_year), area, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       labels = label_number(scale_cut = cut_short_scale()),
                       guide = cbar("Encounters in the fiscal year")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Border Patrol sectors, year by year",
    subtitle = "Encounters per sector and fiscal year, log colour scale",
    x = "Fiscal year", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: the map of encounters --------------------------------------------
st <- tibble(abb = state.abb, region = str_to_lower(state.name))

p5_dat <- state |>
  summarise(n = sum(encounter_count), .by = state) |>
  inner_join(st, by = c("state" = "abb"))

p5 <- map_data("state") |>
  left_join(p5_dat, by = "region") |>
  ggplot(aes(long, lat, group = group, fill = n)) +
  geom_polygon(colour = "white", linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_viridis_c(option = "inferno", direction = -1, trans = "log10",
                       labels = label_number(scale_cut = cut_short_scale()),
                       na.value = "grey93",
                       guide = cbar("Encounters, FY2020-2024 (log scale)")) +
  labs(
    title    = "Encounters by state of entry",
    subtitle = "Total across fiscal years 2020 to 2024",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = "white")
