# TidyTuesday 2024-11-05 -- Democracy and Dictatorship
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-11-05
# 208 countries classified year by year from 1950 to 2020.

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

src <- "Source: TidyTuesday 2024-11-05 - Democracy and Dictatorship dataset (Bjornskov & Rode)"
dem <- "#2A6F97"; dic <- "#A4243B"; col <- "#B08968"; grey <- "grey72"

dd <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-11-05/democracy_data.csv",
  show_col_types = FALSE
)

state_of <- function(is_dem, is_col) case_when(
  is_col            ~ "Colony",
  is_dem            ~ "Democracy",
  !is_dem           ~ "Dictatorship",
  TRUE              ~ "Unclassified")
spal <- c(Democracy = dem, Dictatorship = dic, Colony = col, Unclassified = grey)

# ---- Plot 1: the long march away from empire ---------------------------------
p1 <- dd |>
  mutate(state = factor(state_of(is_democracy, is_colony), names(spal))) |>
  count(year, state) |>
  ggplot(aes(year, n, fill = state)) +
  geom_area(colour = "white", linewidth = 0.25) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(c(0, 0.04))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Seventy years of regimes",
    subtitle = "Number of countries in each category each year",
    x = NULL, y = "Countries", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: which flavour of regime -----------------------------------------
p2_dat <- dd |>
  filter(!is.na(regime_category), regime_category != "NA") |>
  mutate(cat = fct_lump_n(regime_category, 9, other_level = "Other categories", ties.method = "first")) |>
  count(year, cat) |>
  mutate(share = n / sum(n), .by = year)

p2 <- ggplot(p2_dat, aes(year, share, fill = fct_reorder(cat, share, sum))) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_viridis_d(option = "turbo", end = 0.93, name = NULL) +
  scale_x_continuous(breaks = seq(1950, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "The regimes of the world, in detail",
    subtitle = "Share of classified countries in each regime category",
    x = NULL, y = "Share of countries", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: how the vote is counted -----------------------------------------
p3 <- dd |>
  filter(!is.na(electoral_category)) |>
  count(year, electoral_category) |>
  mutate(share = n / sum(n), .by = year) |>
  mutate(electoral_category = factor(electoral_category,
           c("democratic elections", "non-democratic multi-party elections",
             "single-party elections", "no elections"))) |>
  ggplot(aes(year, share, colour = electoral_category)) +
  geom_line(linewidth = 1.1) +
  scale_colour_manual(values = c(dem, "#E9A03C", "#7B4B94", dic), name = NULL,
                      labels = function(x) str_to_sentence(x)) +
  scale_x_continuous(breaks = seq(1950, 2020, 10)) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "What kind of election, if any",
    subtitle = "Share of countries in each electoral category",
    x = NULL, y = "Share of countries", caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: how long has each country been a democracy ----------------------
p4_dat <- dd |>
  filter(!is.na(is_democracy)) |>
  summarise(years_dem = sum(is_democracy), years = n(), .by = country_name) |>
  mutate(share = years_dem / years) |>
  filter(years >= 40)

p4 <- ggplot(p4_dat, aes(share)) +
  geom_histogram(binwidth = 0.05, boundary = 0, fill = dem, colour = "white",
                 linewidth = 0.3) +
  scale_x_continuous(labels = percent) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Countries are mostly one thing or the other",
    subtitle = "Share of observed years each country spent classified as a democracy",
    x = "Share of years classified as a democracy", y = "Countries", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 8.8, height = 5, dpi = 300, bg = "white")

# ---- Plot 5: the world in 2020 -------------------------------------------------
world <- map_data("world") |> filter(region != "Antarctica")

name_fix <- c("United States of America" = "USA", "United Kingdom" = "UK",
              "Congo, Democratic Republic of" = "Democratic Republic of the Congo",
              "Congo, Republic of" = "Republic of Congo",
              "Russian Federation" = "Russia", "Korea, South" = "South Korea",
              "Korea, North" = "North Korea", "Myanmar (Burma)" = "Myanmar",
              "Cote d'Ivoire" = "Ivory Coast", "Czech Republic" = "Czech Republic")

p5_dat <- dd |>
  filter(year == 2020, !is.na(is_democracy)) |>
  mutate(region = coalesce(name_fix[country_name], country_name),
         state = factor(state_of(is_democracy, is_colony), names(spal)))

p5 <- world |>
  left_join(select(p5_dat, region, state), by = "region") |>
  ggplot(aes(long, lat, group = group, fill = state)) +
  geom_polygon(colour = "white", linewidth = 0.12) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-58, 84)) +
  scale_fill_manual(values = spal, na.value = "grey92", name = NULL,
                    na.translate = FALSE) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The world in 2020",
    subtitle = "Countries classified as democracies or dictatorships; grey is unmatched",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 10.4, height = 6.2, dpi = 300, bg = "white")
