# TidyTuesday 2026-01-13 -- Languages of Africa
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-01-13
# 796 language-country pairs with native speaker counts and language families.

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

src <- "Source: TidyTuesday 2026-01-13 - Wikipedia, languages of Africa"
sand <- "#C8963E"; savanna <- "#4F772D"; clay <- "#A4243B"; ink <- "#22333B"

af <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-01-13/africa.csv",
  show_col_types = FALSE
) |>
  mutate(family = fct_lump_n(family, 7, w = native_speakers,
                             other_level = "Other families", ties.method = "first"))

# ---- Plot 1: the biggest languages ------------------------------------------------
p1_dat <- af |>
  summarise(speakers = sum(native_speakers), countries = n_distinct(country),
            family = family[which.max(native_speakers)], .by = language) |>
  slice_max(speakers, n = 26, with_ties = FALSE) |>
  mutate(language = fct_reorder(str_trunc(language, 28), speakers))

p1 <- ggplot(p1_dat, aes(speakers, language, fill = family)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The most-spoken languages of Africa",
    subtitle = "Native speakers summed across countries",
    x = "Native speakers", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 2: the language families ------------------------------------------------
p2 <- af |>
  summarise(languages = n_distinct(language), speakers = sum(native_speakers),
            .by = family) |>
  mutate(family = fct_reorder(family, speakers)) |>
  ggplot(aes(speakers, family)) +
  geom_segment(aes(x = 0, xend = speakers, yend = family), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = languages, colour = languages)) +
  scale_colour_viridis_c(option = "viridis", direction = -1, trans = "log10",
                         guide = cbar("Distinct languages")) +
  scale_size_area(max_size = 10, guide = "none") +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Speakers and languages by family",
    subtitle = "Point size and colour show how many distinct languages the family holds",
    x = "Native speakers", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the map of linguistic diversity ----------------------------------------
name_fix <- c("Congo" = "Democratic Republic of the Congo",
              "Ivory Coast" = "Ivory Coast", "Tanzania" = "Tanzania",
              "Cape Verde" = "Cape Verde")

p3_dat <- af |>
  summarise(languages = n_distinct(language), speakers = sum(native_speakers),
            .by = country) |>
  mutate(region = coalesce(name_fix[country], country))

africa_map <- map_data("world") |>
  filter(long > -20, long < 55, lat > -37, lat < 38)

p3 <- africa_map |>
  left_join(select(p3_dat, region, languages), by = "region") |>
  ggplot(aes(long, lat, group = group, fill = languages)) +
  geom_polygon(colour = "white", linewidth = 0.2) +
  coord_map("albers", lat0 = -20, lat1 = 20, xlim = c(-19, 52),
            ylim = c(-36, 38)) +
  scale_fill_viridis_c(option = "viridis", direction = -1, na.value = "grey93",
                       guide = cbar("Languages listed for the country")) +
  labs(
    title    = "Languages listed per country",
    subtitle = "Grey countries have no entry in this table",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 8.4, height = 9, dpi = 300, bg = "white")

# ---- Plot 4: how big is a language? ---------------------------------------------------
p4 <- ggplot(af, aes(native_speakers, fill = family)) +
  geom_histogram(bins = 34, colour = "white", linewidth = 0.2) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Most African languages have few speakers",
    subtitle = "Native speakers per language-country entry, log scale",
    x = "Native speakers", y = "Entries", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: languages that cross borders ---------------------------------------------
p5_dat <- af |>
  summarise(countries = n_distinct(country), speakers = sum(native_speakers),
            family = family[which.max(native_speakers)], .by = language) |>
  filter(countries >= 3) |>
  arrange(desc(countries), desc(speakers)) |>
  slice_head(n = 24) |>
  mutate(language = fct_reorder(str_trunc(language, 26), countries))

p5 <- ggplot(p5_dat, aes(countries, language)) +
  geom_segment(aes(x = 0, xend = countries, yend = language), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = speakers, colour = family)) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_size_area(max_size = 7, labels = label_number(scale_cut = cut_short_scale()),
                  name = "Native speakers") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The languages that travel furthest",
    subtitle = "The 24 languages listed in the most countries",
    x = "Countries", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(legend.box = "horizontal")

ggsave("plot5.png", p5, width = 10.2, height = 7.4, dpi = 300, bg = "white")
