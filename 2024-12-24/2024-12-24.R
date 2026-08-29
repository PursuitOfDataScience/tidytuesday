# TidyTuesday 2024-12-24 -- Global Holidays and Air Travel
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-12-24
# 44,393 public holidays in 232 countries, plus monthly air passenger counts.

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

src  <- "Source: TidyTuesday 2024-12-24 - WorldPop global holidays + UN Tourism passengers"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-12-24/"
pine <- "#2D6A4F"; berry <- "#A4243B"; gold <- "#E9A03C"; sky <- "#3E7CB1"

hol  <- read_csv(paste0(base, "global_holidays.csv"),     show_col_types = FALSE)
pass <- read_csv(paste0(base, "monthly_passengers.csv"),  show_col_types = FALSE)

# ---- Plot 1: the holiday calendar of the world -------------------------------
p1_dat <- hol |>
  filter(Type == "Public holiday") |>
  mutate(doy = yday(Date)) |>
  count(doy) |>
  mutate(date = as_date(doy - 1, origin = "2015-01-01"))

p1_lab <- p1_dat |> slice_max(n, n = 6, with_ties = FALSE)

p1 <- ggplot(p1_dat, aes(date, n)) +
  geom_col(aes(fill = n), width = 1) +
  geom_text_repel(data = p1_lab, aes(label = format(date, "%d %b")), size = 3,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 6, seed = 3, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_fill_gradientn(colours = c("#CBE4D4", pine, "#123B26"), guide = "none") +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_y_continuous(expand = expansion(c(0, 0.08))) +
  labs(
    title    = "Which days of the year are public holidays",
    subtitle = "Public holidays recorded worldwide on each calendar day, 2010-2019",
    x = NULL, y = "Country-holidays on that day", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: which countries take the most days off --------------------------
p2_dat <- hol |>
  filter(Type == "Public holiday", year(Date) %in% 2010:2019) |>
  count(ADM_name) |>
  mutate(per_year = n / 10) |>
  slice_max(per_year, n = 24, with_ties = FALSE) |>
  mutate(ADM_name = fct_reorder(ADM_name, per_year))

p2 <- ggplot(p2_dat, aes(per_year, ADM_name)) +
  geom_segment(aes(x = 0, xend = per_year, yend = ADM_name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = per_year), size = 4.6) +
  scale_colour_gradient(low = "#CBE4D4", high = pine, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Public holidays per year",
    subtitle = "Average number of public holidays recorded per year, 2010-2019",
    x = "Public holidays per year", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 3: the names holidays share ------------------------------------------
p3_dat <- hol |>
  count(Name) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(Name = fct_reorder(str_trunc(Name, 34), n))

p3 <- ggplot(p3_dat, aes(n, Name, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#F4CBC6", berry, "#5A1017"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The holidays the world has in common",
    subtitle = "Country-years carrying each holiday name",
    x = "Country-years", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: the shape of the flying year ------------------------------------
p4_dat <- pass |>
  filter(!is.na(Total)) |>
  mutate(idx = Total / mean(Total), .by = c(ISO3, Year)) |>
  summarise(idx = median(idx), .by = Month)

p4_country <- pass |>
  filter(!is.na(Total)) |>
  mutate(idx = Total / mean(Total), .by = c(ISO3, Year)) |>
  summarise(idx = median(idx), .by = c(ISO3, Month))

p4 <- ggplot(p4_country, aes(Month, idx, group = ISO3)) +
  geom_line(colour = "grey86", linewidth = 0.4) +
  geom_line(data = p4_dat, aes(group = 1), colour = sky, linewidth = 1.6) +
  geom_hline(yintercept = 1, colour = "grey55", linetype = "22") +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(
    title    = "Air travel has a summer",
    subtitle = "Monthly passengers relative to the country's own yearly average; blue is the median country",
    x = NULL, y = "Passengers relative to the annual mean", caption = src
  )

ggsave("plot4.png", p4, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: do holidays move planes? ------------------------------------------
p5_dat <- hol |>
  filter(Type == "Public holiday") |>
  mutate(Year = year(Date), Month = month(Date)) |>
  count(ISO3, Year, Month, name = "holidays") |>
  inner_join(filter(pass, !is.na(Total)), by = c("ISO3", "Year", "Month")) |>
  mutate(idx = Total / mean(Total), .by = c(ISO3, Year)) |>
  filter(holidays <= 6)

p5 <- ggplot(p5_dat, aes(factor(holidays), idx)) +
  geom_hline(yintercept = 1, colour = "grey70", linetype = "22") +
  geom_violin(aes(fill = holidays), colour = NA, alpha = 0.55, scale = "width") +
  geom_boxplot(width = 0.14, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  scale_fill_gradient(low = gold, high = berry, guide = "none") +
  scale_y_continuous(limits = c(0.4, 1.8)) +
  labs(
    title    = "Holidays barely move the passenger count",
    subtitle = "Monthly passengers relative to the country's yearly average",
    x = "Public holidays in the month", y = "Passengers relative to the annual mean",
    caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 9, height = 5.6, dpi = 300, bg = "white")
