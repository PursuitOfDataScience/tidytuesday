# TidyTuesday 2025-09-09 -- Henley Passport Index
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-09-09
# Twenty years of passport rankings for 199 countries, plus 2025 visa lists.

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

src  <- "Source: TidyTuesday 2025-09-09 - Henley Passport Index"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-09/"
rpal <- c(AFRICA = "#E76F51", AMERICAS = "#2A9D8F", ASIA = "#E9C46A",
          EUROPE = "#264653", `MIDDLE EAST` = "#8367C7", OCEANIA = "#3E7CB1",
          `NORTH AMERICA` = "#A4243B")

ranks <- read_csv(paste0(base, "rank_by_year.csv"),   show_col_types = FALSE)
lists <- read_csv(paste0(base, "country_lists.csv"),  show_col_types = FALSE)

# The visa columns hold JSON arrays; each destination appears once as "code".
count_codes <- function(x) str_count(replace_na(x, ""), '"code"')

visa <- lists |>
  transmute(country,
            `Visa free` = count_codes(visa_free_access),
            `Visa on arrival` = count_codes(visa_on_arrival),
            `Visa online` = count_codes(visa_online),
            `Travel authorisation` = count_codes(electronic_travel_authorisation),
            `Visa required` = count_codes(visa_required))

# ---- Plot 1: twenty years of passport power ------------------------------------
p1_dat <- ranks |>
  mutate(region = factor(region, names(rpal)))

p1_lab <- p1_dat |>
  filter(year == 2025) |>
  filter(rank <= 3 | rank >= max(rank) - 2)

p1 <- ggplot(p1_dat, aes(year, visa_free_count, group = country)) +
  geom_line(aes(colour = region), linewidth = 0.35, alpha = 0.35) +
  geom_line(data = summarise(p1_dat, visa_free_count = median(visa_free_count),
                             .by = c(year, region)),
            aes(colour = region, group = region), linewidth = 1.4) +
  scale_colour_manual(values = rpal, name = NULL,
                      labels = function(x) str_to_title(x)) +
  scale_x_continuous(breaks = seq(2006, 2024, 4)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "How many countries a passport opens",
    subtitle = "Thin lines are countries; thick lines are the regional median",
    x = NULL, y = "Destinations without a prior visa", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the 2025 leaderboard --------------------------------------------------
p2_dat <- ranks |>
  filter(year == 2025) |>
  slice_max(visa_free_count, n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, visa_free_count),
         region = factor(region, names(rpal)))

p2 <- ggplot(p2_dat, aes(visa_free_count, country, fill = region)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = rpal, name = NULL,
                    labels = function(x) str_to_title(x)) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The strongest passports of 2025",
    subtitle = "Destinations reachable without a prior visa",
    x = "Destinations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: who gained and who lost ------------------------------------------------
p3_dat <- ranks |>
  filter(year %in% c(2006, 2025)) |>
  select(country, region, year, visa_free_count) |>
  pivot_wider(names_from = year, values_from = visa_free_count,
              names_prefix = "y") |>
  drop_na() |>
  mutate(change = y2025 - y2006) |>
  slice_max(abs(change), n = 26, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, change))

p3 <- ggplot(p3_dat, aes(y = country)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = change, yend = country, colour = change > 0),
               linewidth = 1.1) +
  geom_point(aes(x = change, colour = change > 0), size = 3.2) +
  scale_colour_manual(values = c(`TRUE` = "#2A9D8F", `FALSE` = "#A4243B"),
                      name = NULL, labels = c(`TRUE` = "Gained access",
                                              `FALSE` = "Lost access")) +
  labs(
    title    = "The biggest movers since 2006",
    subtitle = "Change in the number of visa-free destinations",
    x = "Change in destinations", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 4: what kind of entry ------------------------------------------------------
p4_dat <- visa |>
  pivot_longer(-country, names_to = "kind", values_to = "n") |>
  left_join(distinct(ranks, country, region), by = "country") |>
  filter(!is.na(region)) |>
  summarise(n = mean(n), .by = c(region, kind)) |>
  mutate(share = n / sum(n), .by = region,
         kind = factor(kind, c("Visa free", "Visa on arrival", "Visa online",
                               "Travel authorisation", "Visa required")),
         region = factor(region, names(rpal)))

p4 <- ggplot(p4_dat, aes(share, fct_rev(region), fill = kind)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.94, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_y_discrete(labels = function(x) str_to_title(x)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "How the world's borders treat each region",
    subtitle = "Mean share of destinations in each entry category, 2025",
    x = "Share of destinations", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 5: the 2025 map -------------------------------------------------------------
name_fix <- c("United States" = "USA", "United Kingdom" = "UK",
              "Russian Federation" = "Russia", "Korea (South)" = "South Korea",
              "Korea (North)" = "North Korea", "Czech Republic" = "Czech Republic",
              "Cote d'Ivoire (Ivory Coast)" = "Ivory Coast",
              "Congo (Dem. Rep.)" = "Democratic Republic of the Congo",
              "Congo (Rep.)" = "Republic of Congo",
              "Myanmar (Burma)" = "Myanmar")

p5_dat <- ranks |>
  filter(year == 2025) |>
  mutate(region_map = coalesce(name_fix[country], country))

p5 <- map_data("world") |>
  filter(region != "Antarctica") |>
  left_join(select(p5_dat, region_map, visa_free_count),
            by = c("region" = "region_map")) |>
  ggplot(aes(long, lat, group = group, fill = visa_free_count)) +
  geom_polygon(colour = "white", linewidth = 0.12) +
  coord_map("mollweide", xlim = c(-180, 180), ylim = c(-58, 84)) +
  scale_fill_viridis_c(option = "viridis", direction = -1, na.value = "grey92",
                       guide = cbar("Visa-free destinations, 2025")) +
  labs(
    title    = "Passport power around the world",
    subtitle = "Destinations reachable without a prior visa; grey is unmatched",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 10.4, height = 6.2, dpi = 300, bg = "white")
