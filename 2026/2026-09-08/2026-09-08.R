# TidyTuesday 2026-09-08: The Cappuccino Index
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-09-08
# Cappuccino prices and barista wages reported by 2,594 cafés in 87 countries.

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

src  <- "Source: TidyTuesday 2026-09-08, The Cappuccino Index"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-08/"

milk <- c("#E8D2AE", "#C79A63", "#8C5A33", "#4A2B17")   # milk to espresso
teal <- "#2F7F8C"

cafes <- read_csv(paste0(base, "cafe.csv"), show_col_types = FALSE) |>
  mutate(minutes = price_gbp / hourly_wage_gbp * 60)
index <- read_csv(paste0(base, "cappuccino_index.csv"), show_col_types = FALSE)

hm <- function(m) {
  m <- round(m)
  if_else(m < 60, paste(m, "min"), paste0(m %/% 60, " h ", str_pad(m %% 60, 2, pad = "0")))
}

# ---- Plot 1: a clock for every country ----------------------------------------------
clocks <- index |>
  filter(n >= 10) |>
  arrange(index) |>
  mutate(slot = row_number() - 1, cx = (slot %% 9) * 2.95, cy = -(slot %/% 9) * 3.5)

sector <- function(r0, r1, to) {
  a <- seq(0, to, length.out = 100) * 2 * pi
  tibble(x = c(r1 * sin(a), r0 * sin(rev(a))), y = c(r1 * cos(a), r0 * cos(rev(a))))
}

rings <- clocks |>
  expand_grid(hour = 1:3) |>
  mutate(part = pmin(1, index / 60 - (hour - 1))) |>
  filter(part > 0) |>
  mutate(poly = pmap(list(hour, part), \(h, p) sector(1 - 0.3 * h + 0.02, 1.28 - 0.3 * h, p))) |>
  unnest(poly) |>
  mutate(hour = factor(hour, 1:3, c("First hour", "Second hour", "Third hour")))

face  <- clocks |> cross_join(sector(0.72, 0.98, 1))
ticks <- clocks |>
  cross_join(tibble(k = 0:11, a = k / 12 * 2 * pi, r = if_else(k %% 3 == 0, 1.2, 1.13)))

p1 <- ggplot(clocks) +
  geom_segment(data = ticks, aes(cx + 1.05 * sin(a), cy + 1.05 * cos(a),
                                 xend = cx + r * sin(a), yend = cy + r * cos(a)),
               colour = "grey65", linewidth = 0.35) +
  geom_polygon(data = face, aes(cx + x, cy + y, group = country), fill = "#F5EFE5") +
  geom_polygon(data = rings, aes(cx + x, cy + y, group = interaction(country, hour), fill = hour)) +
  geom_text(aes(cx, cy - 1.52, label = country), size = 3.2, fontface = "bold", colour = "grey15") +
  geom_text(aes(cx, cy - 1.9, label = hm(index)), size = 3.2, colour = "grey35") +
  scale_fill_manual(values = milk[2:4], name = NULL) +
  coord_equal(clip = "off") +
  labs(
    title    = "How long does a barista work to buy a cappuccino?",
    subtitle = "Each clock runs until the coffee is paid for, one ring per hour. Countries with at least 10 cafés.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: every café, priced in minutes ---------------------------------------------
diag <- tibble(m = c(5, 10, 20, 40, 60, 120, 240, 480)) |>
  mutate(x = pmin(38, 11.5 / (m / 60)), y = x * m / 60,
         lab = if_else(m < 60, paste(m, "min"), paste(m / 60, if_else(m == 60, "hour", "hours"))))

famous <- bind_rows(slice_max(cafes, minutes, n = 3), slice_min(cafes, minutes, n = 2),
                    slice_max(cafes, price_gbp, n = 1), slice_max(cafes, hourly_wage_gbp, n = 1),
                    filter(cafes, city == "Córdoba", country == "Argentina") |> slice_max(minutes, n = 1)) |>
  distinct() |>
  mutate(lab = paste0(city, ", ", hm(minutes)))

p2 <- ggplot(cafes, aes(hourly_wage_gbp, price_gbp)) +
  geom_abline(data = diag, aes(slope = 1, intercept = log10(m / 60)), colour = "grey80", linewidth = 0.35) +
  geom_point(aes(colour = pmin(minutes, 120)), size = 1.5, alpha = 0.65,
             position = position_jitter(width = 0.008, height = 0.008, seed = 1)) +
  geom_text(data = diag, aes(x, y, label = lab), size = 3, colour = "grey40",
            hjust = if_else(diag$x == 38, -0.12, 0.5), vjust = if_else(diag$x == 38, 0.4, -0.6)) +
  geom_point(data = famous, shape = 21, size = 3, stroke = 0.7, colour = "grey15", fill = NA) +
  geom_text_repel(data = famous, aes(label = lab), size = 3.2, colour = "grey15", bg.color = "white",
                  bg.r = 0.15, box.padding = 0.6, min.segment.length = 0, segment.size = 0.25,
                  segment.colour = "grey50", seed = 5, max.overlaps = Inf) +
  scale_colour_gradientn(colours = c("#D9B07A", milk[3:4]), trans = "log10",
                         breaks = c(5, 15, 30, 60, 120), labels = c("5", "15", "30", "60", "120+"),
                         guide = cbar("Minutes of work per cappuccino")) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 5, 10, 20), labels = label_dollar(prefix = "£", accuracy = 0.01)) +
  scale_y_log10(breaks = c(1, 2, 3, 5, 10), labels = label_dollar(prefix = "£", accuracy = 1)) +
  coord_cartesian(xlim = c(0.14, 38), ylim = c(0.85, 11.5), expand = FALSE, clip = "off") +
  labs(
    title    = "One cappuccino, from five minutes to ten hours",
    subtitle = "Every café in the survey. Along each diagonal the coffee costs the same amount of work.",
    x = "Barista's hourly wage", y = "Price of a cappuccino", caption = src
  ) +
  theme(plot.margin = margin(20, 56, 16, 20), axis.text.x = element_text(size = rel(0.9)))

ggsave("plot2.png", p2, width = 9.6, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: how firm is each number? ---------------------------------------------------
set.seed(2026)
boot <- cafes |>
  filter(n() >= 6, .by = country) |>
  summarise(n = n(), index = sum(price_gbp) / sum(hourly_wage_gbp) * 60,
            draws = list(replicate(4000, {
              i <- sample.int(n(), replace = TRUE)
              sum(price_gbp[i]) / sum(hourly_wage_gbp[i]) * 60
            })), .by = country) |>
  mutate(lo = map_dbl(draws, quantile, 0.025), hi = map_dbl(draws, quantile, 0.975),
         country = fct_reorder(country, -index))
ci <- function(who) with(filter(boot, country == who), paste(round(lo), "to", round(hi)))

p3 <- ggplot(boot, aes(index, country)) +
  geom_linerange(aes(xmin = lo, xmax = hi), colour = milk[2], linewidth = 1.5) +
  geom_point(aes(size = n), colour = milk[4]) +
  geom_text(aes(x = hi, label = paste0("  ", n)), hjust = 0, size = 2.9, colour = "grey45") +
  scale_x_log10(breaks = c(10, 15, 30, 60, 120, 240), labels = hm(c(10, 15, 30, 60, 120, 240))) +
  scale_size_area(max_size = 5, guide = "none") +
  labs(
    title    = "Some of these averages rest on a handful of cafés",
    subtitle = paste0("Work needed per cappuccino with a 95% bootstrap interval; the grey number counts cafés.\n",
                      "The UK is pinned down at ", ci("UK"), " minutes. China could be anywhere from ",
                      ci("China"), "."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 4: which cents do cafés like? ---------------------------------------------------
coins <- tribble(
  ~code, ~name,                ~symbol, ~cx,  ~cy,
  "USD", "US dollar",          "$",     0,    0,
  "GBP", "British pound",      "£",     4.2,  0,
  "EUR", "Euro",               "€",     8.4,  0,
  "AUD", "Australian dollar",  "A$",    2.1, -5,
  "CAD", "Canadian dollar",    "C$",    6.3, -5
)

cents <- cafes |>
  mutate(code = str_sub(original_currency, 1, 3), cents = round(price * 100) %% 100) |>
  inner_join(coins, by = "code") |>
  mutate(total = n(), .by = code) |>
  count(code, name, symbol, cx, cy, total, cents) |>
  mutate(share = n / total, a = cents / 100 * 2 * pi, len = share * 3.2)

disc <- coins |> cross_join(tibble(t = seq(0, 2 * pi, length.out = 200)))
top  <- cents |> slice_max(share, n = 3, by = code, with_ties = FALSE)

p4 <- ggplot(cents) +
  geom_polygon(data = disc, aes(cx + sin(t), cy + cos(t), group = code), fill = "#D9A531") +
  geom_path(data = disc, aes(cx + 0.88 * sin(t), cy + 0.88 * cos(t), group = code),
            colour = "#A87716", linewidth = 0.6) +
  geom_segment(aes(cx + 1.04 * sin(a), cy + 1.04 * cos(a),
                   xend = cx + (1.04 + len) * sin(a), yend = cy + (1.04 + len) * cos(a)),
               colour = milk[3], linewidth = 1.3) +
  geom_text(data = top, aes(cx + (1.24 + len) * sin(a), cy + (1.2 + len) * cos(a),
                            label = paste0(".", str_pad(cents, 2, pad = "0"), "  ", percent(share, 1))),
            size = 3.1, colour = "grey20",
            hjust = case_when(sin(top$a) > 0.3 ~ 0, sin(top$a) < -0.3 ~ 1, TRUE ~ 0.5)) +
  geom_text(data = coins, aes(cx, cy + 0.12, label = symbol), size = 11, fontface = "bold", colour = "#6E4A0B") +
  geom_text(data = distinct(cents, code, name, total, cx, cy),
            aes(cx, cy - 0.5, label = paste(total, "cafés")), size = 2.9, colour = "#6E4A0B") +
  coord_equal(clip = "off") +
  labs(
    title    = "Australia prices in halves, Britain in tens",
    subtitle = "How often a price ends in each number of cents or pence, around a dial from .00 to .99",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 9.6, height = 8.8, dpi = 300, bg = "white")

# ---- Plot 5: price against pay, both relative to the UK ---------------------------------------
gap <- cafes |>
  filter(n() >= 10, .by = country) |>
  summarise(price = mean(price_gbp), wage = mean(hourly_wage_gbp), .by = country) |>
  mutate(across(c(price, wage), \(x) x / x[country == "UK"]),
         country = fct_reorder(country, wage))
spread <- function(x) round(max(x) / min(x))

p5 <- gap |>
  pivot_longer(c(price, wage)) |>
  mutate(name = factor(name, c("wage", "price"), c("Barista's hourly wage", "Price of a cappuccino"))) |>
  ggplot(aes(value, country)) +
  geom_vline(xintercept = 1, colour = "grey40", linewidth = 0.4) +
  geom_segment(data = gap, aes(x = wage, xend = price, yend = country), colour = "grey80", linewidth = 1.1) +
  geom_point(aes(colour = name), size = 2.8) +
  scale_colour_manual(values = c("Price of a cappuccino" = milk[3], "Barista's hourly wage" = teal), name = NULL) +
  scale_x_continuous(trans = "log2", breaks = 2^(-4:1),
                     labels = c("1/16", "1/8", "1/4", "half", "same as UK", "double")) +
  labs(
    title    = paste0("Prices vary ", spread(gap$price), "-fold, the pay behind them ", spread(gap$wage), "-fold"),
    subtitle = "Average cappuccino price and barista wage, both as a multiple of the UK's",
    x = NULL, y = NULL, caption = paste0(src, ". Countries with at least 10 cafés.")
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 9, dpi = 300, bg = "white")
