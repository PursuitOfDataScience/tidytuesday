# TidyTuesday 2025-06-24 -- Measles and Rubella Cases
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-06-24
# WHO provisional measles and rubella surveillance, 2012-2025.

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

src  <- "Source: TidyTuesday 2025-06-24 - World Health Organization measles surveillance"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-06-24/"
rpal <- c(AFR = "#E76F51", AMR = "#2A9D8F", EMR = "#E9C46A", EUR = "#264653",
          SEAR = "#8367C7", WPR = "#3E7CB1")
rlab <- c(AFR = "Africa", AMR = "Americas", EMR = "Eastern Mediterranean",
          EUR = "Europe", SEAR = "South-East Asia", WPR = "Western Pacific")

month_dat <- read_csv(paste0(base, "cases_month.csv"), show_col_types = FALSE)
year_dat  <- read_csv(paste0(base, "cases_year.csv"),  show_col_types = FALSE) |>
  rename(measles_incidence_rate_per_1000000 =
           measles_incidence_rate_per_1000000_total_population,
         rubella_incidence_rate_per_1000000 =
           rubella_incidence_rate_per_1000000_total_population)

# ---- Plot 1: the monthly measles curve -----------------------------------------
p1 <- month_dat |>
  filter(!is.na(measles_total)) |>
  mutate(date = make_date(year, month, 1)) |>
  summarise(cases = sum(pmax(measles_total, 0)), .by = c(date, region)) |>
  mutate(region = factor(region, names(rpal))) |>
  ggplot(aes(date, cases, fill = region)) +
  geom_area(colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = rpal, labels = rlab, name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = c(0, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Measles cases reported to the WHO each month",
    subtitle = "2025 is a partial year",
    x = NULL, y = "Reported cases", caption = src
  )

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the seasonal signature ---------------------------------------------
p2_dat <- month_dat |>
  filter(!is.na(measles_total), year < 2025) |>
  summarise(cases = sum(pmax(measles_total, 0)), .by = c(region, month)) |>
  mutate(share = cases / sum(cases), .by = region) |>
  mutate(mlab = month(month, label = TRUE), region = factor(region, names(rpal)))

p2 <- ggplot(p2_dat, aes(mlab, share, colour = region, group = region)) +
  geom_hline(yintercept = 1 / 12, colour = "grey78", linetype = "22") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = rpal, labels = rlab, name = NULL) +
  scale_y_continuous(labels = percent) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Measles has a season, and it differs by region",
    subtitle = "Share of each region's 2012-2024 cases falling in each month",
    x = NULL, y = "Share of the region's cases", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: the countries with the highest incidence ---------------------------
p3_dat <- year_dat |>
  filter(year == 2024, measles_incidence_rate_per_1000000 > 0) |>
  slice_max(measles_incidence_rate_per_1000000, n = 24, with_ties = FALSE) |>
  mutate(country = fct_reorder(str_trunc(country, 32),
                               measles_incidence_rate_per_1000000))

p3 <- ggplot(p3_dat, aes(measles_incidence_rate_per_1000000, country)) +
  geom_segment(aes(x = 0, xend = measles_incidence_rate_per_1000000, yend = country),
               colour = "grey85", linewidth = 0.9) +
  geom_point(aes(size = measles_total, colour = region)) +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_size_area(max_size = 7, labels = comma, name = "Reported cases") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Measles incidence in 2024",
    subtitle = "Reported cases per million people",
    x = "Cases per million", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 4: how a case is confirmed ---------------------------------------------
p4_dat <- year_dat |>
  filter(year >= 2012, year <= 2024) |>
  summarise(across(c(measles_lab_confirmed, measles_epi_linked, measles_clinical),
                   sum), .by = year) |>
  pivot_longer(-year, names_to = "how", values_to = "cases") |>
  mutate(how = factor(how,
    c("measles_lab_confirmed", "measles_epi_linked", "measles_clinical"),
    c("Laboratory confirmed", "Epidemiologically linked", "Clinically compatible"))) |>
  mutate(share = cases / sum(cases), .by = year)

p4 <- ggplot(p4_dat, aes(year, share, fill = how)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c(`Laboratory confirmed` = "#264653",
                               `Epidemiologically linked` = "#2A9D8F",
                               `Clinically compatible` = "#E9C46A"), name = NULL) +
  scale_x_continuous(breaks = seq(2012, 2024, 2), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "How measles cases are confirmed",
    subtitle = "Share of reported cases by confirmation method",
    x = NULL, y = "Share of reported cases", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: measles against rubella ---------------------------------------------
p5_dat <- year_dat |>
  filter(year >= 2015, measles_incidence_rate_per_1000000 > 0,
         rubella_incidence_rate_per_1000000 > 0)

p5_lab <- slice_max(p5_dat, measles_incidence_rate_per_1000000 +
                      rubella_incidence_rate_per_1000000, n = 10,
                    with_ties = FALSE)

p5 <- ggplot(p5_dat, aes(measles_incidence_rate_per_1000000,
                         rubella_incidence_rate_per_1000000)) +
  geom_abline(slope = 1, colour = "grey78", linetype = "22") +
  geom_point(aes(colour = region), size = 2, alpha = 0.7) +
  geom_text_repel(data = p5_lab, aes(label = paste0(country, " ", year)),
                  size = 2.8, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 6, seed = 4, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = comma) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Measles and rubella travel together",
    subtitle = "Country-years since 2015 with both diseases reported; log scales",
    x = "Measles cases per million", y = "Rubella cases per million", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.4, dpi = 300, bg = "white")
