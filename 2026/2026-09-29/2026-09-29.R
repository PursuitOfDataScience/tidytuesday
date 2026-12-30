# TidyTuesday 2026-09-29: Hospitals and Pharmacies in Urban Centres
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-09-29
# 11,422 urban centres with counts of hospitals and pharmacies, and who lives within 1 km of one.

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

src  <- "Source: TidyTuesday 2026-09-29, GHS Urban Centre Database 2025 (European Commission, JRC)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-29/"

cross <- "#D2413A"
pharm <- "#2A9076"

centres <- read_csv(paste0(base, "health.csv"), show_col_types = FALSE) |>
  select(city = GC_UCN_MAI_2025, country = GC_CNT_GAD_2025, pop = GC_POP_TOT_2025, income = GC_DEV_WIG_2025,
         region = GC_DEV_USR_2025, hospitals = HL_FCL_HOS_2024, pharmacies = HL_FCL_PHA_2024,
         near_hosp = HL_POP_HOS_2025, near_pharm = HL_POP_PHA_2025,
         share_hosp = HL_SHP_HOS_2025, share_pharm = HL_SHP_PHA_2025) |>
  mutate(country = recode(country, "México" = "Mexico"))

nations <- centres |>
  summarise(n = n(), pop = sum(pop), has_h = mean(!is.na(hospitals)), has_p = mean(!is.na(pharmacies)),
            near = sum(near_hosp, na.rm = TRUE) / sum(pop), .by = country)

# ---- Plot 1: a hundred city dwellers in a line, country by country ------------------------------
crowd <- nations |>
  filter(has_h >= 0.75) |>
  slice_max(pop, n = 26) |>
  mutate(country = fct_reorder(country, near), k = round(100 * near)) |>
  expand_grid(i = 1:100) |>
  mutate(y = as.integer(country), close = i <= k)

p1 <- ggplot(crowd, aes(i, y, colour = close)) +
  geom_segment(aes(y = y - 0.2, xend = i, yend = y + 0.02), linewidth = 1.35, lineend = "round") +
  geom_point(aes(y = y + 0.27), size = 1.05) +
  geom_text(data = distinct(crowd, y, k), aes(x = 102.5, y = y, label = paste0(k, "%")), inherit.aes = FALSE,
            hjust = 0, size = 3.7, colour = "grey25") +
  scale_colour_manual(values = c(`TRUE` = cross, `FALSE` = "grey84"), breaks = c(TRUE, FALSE), name = NULL,
                      labels = c("Lives within 1 km of a hospital", "Lives further away")) +
  scale_x_continuous(breaks = NULL, expand = expansion(add = c(1, 7))) +
  scale_y_continuous(breaks = seq_along(levels(crowd$country)), labels = levels(crowd$country),
                     expand = expansion(add = c(0.6, 0.6))) +
  guides(colour = guide_legend(override.aes = list(size = 3, linewidth = 0))) +
  labs(
    title    = "How many city dwellers can walk to a hospital?",
    subtitle = paste0("One hundred people for each country. The 26 largest urban populations among countries where\n",
                      "at least three quarters of urban centres have a hospital on record."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 10.2, height = 9.4, dpi = 300, bg = "white")

# ---- Plot 2: hospitals do not keep up with cities --------------------------------------------
inc_lv <- c("Low income", "Lower Middle", "Upper Middle", "High income")
scaled <- centres |>
  filter(!is.na(hospitals), !is.na(income)) |>
  mutate(income = factor(income, inc_lv, c("Low income", "Lower middle income", "Upper middle income", "High income")))
fits <- scaled |>
  summarise(b = coef(lm(log10(hospitals) ~ log10(pop)))[2], a = coef(lm(log10(hospitals) ~ log10(pop)))[1],
            .by = income) |>
  mutate(at50k = 10^(a + b * log10(5e4)), lab = paste0("10x the people,\n", number(10^b, 0.1), "x the hospitals"))
even <- fits |> expand_grid(pop = c(5e4, 4.2e7)) |> mutate(hospitals = at50k * pop / 5e4)

p2 <- ggplot(scaled, aes(pop, hospitals)) +
  geom_point(colour = "grey62", size = 1, alpha = 0.3, position = position_jitter(0, 0.03, seed = 1)) +
  geom_line(data = even, colour = "grey30", linewidth = 0.5, linetype = "42") +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = cross, linewidth = 1.2) +
  geom_text(data = fits, aes(x = 5.4e4, y = 900, label = lab), hjust = 0, vjust = 1, size = 3.7, colour = "grey20",
            lineheight = 1) +
  facet_wrap(~income, nrow = 1) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale()), breaks = c(1e5, 1e6, 1e7)) +
  scale_y_log10(breaks = c(2, 10, 100, 1000)) +
  coord_cartesian(ylim = c(1, 1300)) +
  labs(
    title    = "Ten times the people, four to seven times the hospitals",
    subtitle = "Urban centres with at least one hospital on record. The dashed line would keep pace with population.",
    x = "Population of the urban centre", y = "Hospitals", caption = src
  )

ggsave("plot2.png", p2, width = 10.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the counts come in pairs -----------------------------------------------------------
comb <- centres |>
  select(Hospitals = hospitals, Pharmacies = pharmacies) |>
  pivot_longer(everything(), values_drop_na = TRUE) |>
  mutate(even = value %% 2 == 0)
odds <- comb |> summarise(p = mean(even), .by = name) |> deframe()

p3 <- comb |>
  filter(value <= 40) |>
  count(name, value, even) |>
  ggplot(aes(value, n, fill = even)) +
  geom_col(width = 0.72) +
  facet_wrap(~name, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(`TRUE` = "#2F5FA8", `FALSE` = "#E0702B"), breaks = c(TRUE, FALSE), name = NULL,
                    labels = c("Even count", "Odd count")) +
  scale_x_continuous(breaks = seq(2, 40, 2), expand = c(0.01, 0)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Hospitals do not really come in pairs",
    subtitle = paste0(percent(odds["Hospitals"], 1), " of hospital counts and ", percent(odds["Pharmacies"], 1),
                      " of pharmacy counts are even numbers.\nThe likeliest reading is that most facilities were counted twice."),
    x = "Facilities on record in the urban centre", y = "Urban centres", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot3.png", p3, width = 9.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: which is closer, the ward or the counter? ---------------------------------------------
mapped <- nations |> filter(has_p >= 0.5, pop > 5e6) |> pull(country)
reg_pal <- c("Latin America" = "#D99B1C", "Europe" = "#2F5FA8", "Northern America" = "#B5342A", "East Asia" = "#3E9C78")
large <- centres |>
  filter(pop > 1e6, country %in% mapped, !is.na(share_hosp), !is.na(share_pharm)) |>
  mutate(region = recode(region, "Latin America and the Caribbean" = "Latin America",
                         "Eastern and South-Eastern Asia" = "East Asia") |> factor(names(reg_pal)))
typical <- large |> summarise(h = median(share_hosp), p = median(share_pharm), .by = region)
pick    <- function(r, v) round(typical[[v]][typical$region == r])
tag4 <- large |>
  filter(city %in% c("Lima", "Paris", "London", "Tokyo", "Buenos Aires", "São Paulo", "Santiago", "Moscow", "Berlin",
                     "New York", "Los Angeles", "Toronto", "Osaka", "Taipei", "Kyiv", "Houston", "Atlanta", "Quito",
                     "Lyon", "Trujillo", "Warsaw", "Rio de Janeiro", "Montreal", "Montréal", "Vancouver", "Seoul"))

p4 <- ggplot(large, aes(share_hosp, share_pharm)) +
  geom_abline(colour = "grey50", linewidth = 0.4) +
  geom_point(aes(size = pop, colour = region), alpha = 0.75) +
  geom_text_repel(data = tag4, aes(label = city), size = 3.2, colour = "grey15", bg.color = "white", bg.r = 0.15,
                  box.padding = 0.45, min.segment.length = 0, segment.size = 0.25, segment.colour = "grey50",
                  max.overlaps = Inf, seed = 4) +
  annotate("text", x = 57, y = 61, label = "more people near a pharmacy", hjust = 1, size = 3.3, colour = "grey40") +
  annotate("text", x = 61, y = 57, label = "more near\na hospital", hjust = 0, vjust = 1, size = 3.3, colour = "grey40", lineheight = 0.95) +
  scale_colour_manual(values = reg_pal, name = NULL) +
  scale_size_area(max_size = 11, guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1), limits = c(0, 68), expand = c(0.01, 0)) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, 68), expand = c(0.01, 0)) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = "North America's big cities keep both at a distance",
    subtitle = paste0("Residents within 1 km of each, in cities over a million people. In the median North American\ncity ",
                      pick("Northern America", "h"), "% live near a hospital, against ", pick("Europe", "h"), "% in Europe and ",
                      pick("Latin America", "h"), "% in Latin America."),
    x = "Within 1 km of a hospital", y = "Within 1 km of a pharmacy",
    caption = paste0(src, "\nOnly countries where at least half of the urban centres have a pharmacy on record.")
  )

ggsave("plot4.png", p4, width = 9.2, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 5: where the map is blank -------------------------------------------------------------------
gaps <- nations |>
  slice_max(n, n = 40) |>
  mutate(country = fct_reorder(recode(country, "Democratic Republic of the Congo" = "DR Congo"), has_h))
china <- centres |> filter(country == "China")

p5 <- ggplot(gaps, aes(y = country)) +
  geom_segment(aes(x = has_p, xend = has_h, yend = country), colour = "grey82", linewidth = 1.1) +
  geom_point(aes(has_p, colour = "At least one pharmacy"), size = 2.8) +
  geom_point(aes(has_h, colour = "At least one hospital"), size = 2.8) +
  scale_colour_manual(values = c("At least one hospital" = cross, "At least one pharmacy" = pharm), name = NULL) +
  scale_x_continuous(labels = percent, limits = c(0, 1), expand = c(0.015, 0)) +
  labs(
    title    = "Much of the map is simply blank",
    subtitle = paste0("Share of urban centres with anything on record, 40 countries with the most centres.\nChina has ",
                      comma(nrow(china)), " urban centres and pharmacies recorded in ", sum(!is.na(china$pharmacies)), " of them."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 9.4, dpi = 300, bg = "white")
