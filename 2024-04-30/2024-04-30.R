# TidyTuesday 2024-04-30 -- Worldwide Bureaucracy Indicators
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-04-30
# World Bank WWBI: 302 indicators of public-sector employment and pay, 2000-2020.

library(tidyverse)
library(scales)
library(ggridges)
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

src  <- "Source: TidyTuesday 2024-04-30 - World Bank Worldwide Bureaucracy Indicators"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-04-30/"
rpal <- c(`East Asia & Pacific` = "#E76F51", `Europe & Central Asia` = "#2A9D8F",
          `Latin America & Caribbean` = "#E9C46A", `Middle East & North Africa` = "#8367C7",
          `North America` = "#264653", `South Asia` = "#F4A261",
          `Sub-Saharan Africa` = "#457B9D")

country <- read_csv(paste0(base, "wwbi_country.csv"), show_col_types = FALSE)
dat     <- read_csv(paste0(base, "wwbi_data.csv"),    show_col_types = FALSE)
series  <- read_csv(paste0(base, "wwbi_series.csv"),  show_col_types = FALSE)

meta <- country |> select(country_code, short_name, region, income_group)

pull_ind <- function(code) {
  dat |> filter(indicator_code == code) |> left_join(meta, by = "country_code")
}

# ---- Plot 1: how much a state pays its staff ---------------------------------
wage <- pull_ind("BI.WAG.TOTL.GD.ZS") |> filter(!is.na(region))

p1_dat <- wage |>
  slice_max(year, n = 1, by = country_code) |>
  mutate(region = fct_reorder(region, value, median))

p1 <- ggplot(p1_dat, aes(value, region, fill = region)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, alpha = 0.55, linewidth = 0.4,
               colour = "grey30") +
  geom_jitter(aes(colour = region), height = 0.14, size = 1.6, alpha = 0.75,
              show.legend = FALSE) +
  scale_fill_manual(values = rpal, guide = "none") +
  scale_colour_manual(values = rpal, guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "What governments spend on their own payroll",
    subtitle = "Public wage bill as a share of GDP, most recent year for each country",
    x = "Wage bill (% of GDP)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: two decades of the public wage bill -----------------------------
p2_dat <- wage |>
  filter(!is.na(income_group)) |>
  summarise(med = median(value), n = n(), .by = c(year, income_group)) |>
  filter(n >= 5) |>
  mutate(income_group = factor(income_group,
           c("High income", "Upper middle income", "Lower middle income", "Low income")))

p2 <- ggplot(p2_dat, aes(year, med, colour = income_group)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = c(`High income` = "#264653",
                                 `Upper middle income` = "#2A9D8F",
                                 `Lower middle income` = "#E9C46A",
                                 `Low income` = "#E76F51"), name = NULL) +
  scale_x_continuous(breaks = seq(2000, 2020, 5)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "The public payroll holds steady",
    subtitle = "Median wage bill as a share of GDP, by World Bank income group",
    x = NULL, y = "Wage bill (% of GDP)", caption = src
  )

ggsave("plot2.png", p2, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: how big is the public workforce ---------------------------------
emp <- pull_ind("BI.EMP.TOTL.PB.ZS") |>
  slice_max(year, n = 1, by = country_code) |>
  select(country_code, short_name, region, pub_emp = value)

p3_dat <- p1_dat |>
  select(country_code, wage = value) |>
  inner_join(emp, by = "country_code") |>
  filter(!is.na(region))

p3_lab <- bind_rows(slice_max(p3_dat, wage, n = 6, with_ties = FALSE),
                    slice_max(p3_dat, pub_emp, n = 6, with_ties = FALSE)) |>
  distinct(country_code, .keep_all = TRUE)

p3 <- ggplot(p3_dat, aes(pub_emp, wage)) +
  geom_point(aes(colour = region), size = 2.6, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey30", fill = "grey88",
              linewidth = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = short_name), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.55, force = 5, max.overlaps = Inf, seed = 2,
                  segment.colour = "grey65") +
  scale_colour_manual(values = rpal, name = NULL) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Bigger public workforce, bigger wage bill",
    subtitle = "Latest observation per country",
    x = "Public sector share of total employment", y = "Wage bill (% of GDP)",
    caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: women in the public workforce -----------------------------------
fem <- pull_ind("BI.EMP.PWRK.PB.FE.ZS") |>
  filter(!is.na(region)) |>
  slice_max(year, n = 1, by = country_code)

p4 <- fem |>
  mutate(region = fct_reorder(region, value, median)) |>
  ggplot(aes(value, region, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.5, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = label_percent(scale = 1),
                       guide = cbar("Female share of public paid employment")) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "How female is the public payroll?",
    subtitle = "Women as a share of public paid employment, latest year per country",
    x = "Female share of public paid employees", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: what the database actually measures -----------------------------
p5_dat <- dat |>
  summarise(countries = n_distinct(country_code), .by = indicator_code) |>
  left_join(series, by = "indicator_code") |>
  slice_max(countries, n = 18, with_ties = FALSE) |>
  mutate(indicator_name = fct_reorder(str_trunc(indicator_name, 58), countries))

p5 <- ggplot(p5_dat, aes(countries, indicator_name, fill = countries)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = "#A8D5D0", high = "#264653", guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The best-covered bureaucracy indicators",
    subtitle = "Number of countries with at least one observation",
    x = "Countries covered", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.8, height = 6.4, dpi = 300, bg = "white")
