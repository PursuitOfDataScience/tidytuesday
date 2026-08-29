# TidyTuesday 2026-08-04 -- Basotho Wool Exports
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-08-04
# 293 monthly records of wool imported from Lesotho, 2010-2024.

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

src <- "Source: TidyTuesday 2026-08-04 - UN Comtrade wool trade records"
wool <- "#C8963E"; hill <- "#4F772D"; sky <- "#2A6F97"; earth <- "#7F5539"
rpal <- c(`South Africa` = "#4F772D", China = "#A4243B", India = "#E9A03C",
          Uruguay = "#2A6F97")

w <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-08-04/basotho_wool.csv",
  show_col_types = FALSE
) |>
  mutate(date = make_date(ref_year, ref_month, 1),
         reporter_desc = factor(reporter_desc, names(rpal)),
         price = primary_value / pmax(net_wgt, 1))

# ---- Plot 1: fifteen years of shipments ---------------------------------------
p1 <- w |>
  ggplot(aes(date, net_wgt / 1000, fill = reporter_desc)) +
  geom_col(width = 26) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_number(suffix = " t"),
                     expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Monthly wool imported from Lesotho",
    subtitle = "Net weight recorded by each importing country",
    x = NULL, y = "Net weight", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.6, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 2: the price of a kilo -----------------------------------------------
p2_dat <- w |> filter(net_wgt > 1000, primary_value > 0)

p2 <- ggplot(p2_dat, aes(date, price, colour = reporter_desc)) +
  geom_point(aes(size = net_wgt), alpha = 0.8) +
  geom_smooth(aes(group = 1), method = "loess", formula = y ~ x, span = 0.4,
              se = FALSE, colour = "grey25", linewidth = 1) +
  scale_colour_manual(values = rpal, name = NULL) +
  scale_size_area(max_size = 7, labels = label_number(scale_cut = cut_short_scale(),
                                                      suffix = " kg"),
                  name = "Net weight") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = label_dollar()) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(
    title    = "What a kilo of Basotho wool fetches",
    subtitle = "Declared trade value divided by net weight",
    x = NULL, y = "US dollars per kilogram", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the shearing season -----------------------------------------------
p3_dat <- w |>
  summarise(wgt = sum(net_wgt), n = n(), .by = c(ref_month, reporter_desc)) |>
  mutate(share = wgt / sum(wgt), .by = reporter_desc)

p3 <- ggplot(p3_dat, aes(month(ref_month, label = TRUE), share,
                         fill = reporter_desc)) +
  geom_col(width = 1, colour = "white", linewidth = 0.4) +
  coord_polar(start = -pi / 12) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_y_continuous(labels = percent) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Wool leaves Lesotho in the southern spring",
    subtitle = "Share of each importer's tonnage arriving in each month",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt() +
  theme(axis.text.y = element_text(size = rel(0.7), colour = "grey55"))

ggsave("plot3.png", p3, width = 7.8, height = 7.8, dpi = 300, bg = "white")

# ---- Plot 4: who buys, year by year --------------------------------------------
p4 <- w |>
  summarise(wgt = sum(net_wgt), value = sum(primary_value),
            .by = c(ref_year, reporter_desc)) |>
  mutate(share = wgt / sum(wgt), .by = ref_year) |>
  ggplot(aes(ref_year, share, fill = reporter_desc)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = rpal, name = NULL) +
  scale_x_continuous(breaks = seq(2010, 2024, 2), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "China joins South Africa at the buying end",
    subtitle = "Share of each year's recorded tonnage by importing country",
    x = NULL, y = "Share of tonnage", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: weight against value ------------------------------------------------
p5_dat <- w |> filter(net_wgt > 0, primary_value > 0)

p5 <- ggplot(p5_dat, aes(net_wgt, primary_value)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = ref_year, shape = reporter_desc), size = 2.6,
             alpha = 0.85) +
  scale_colour_viridis_c(option = "inferno", direction = -1, end = 0.9,
                         guide = cbar("Year")) +
  scale_shape_manual(values = c(16, 17, 15, 4), name = NULL) +
  scale_x_log10(labels = label_number(scale_cut = cut_short_scale(),
                                      suffix = " kg")) +
  scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  guides(shape = guide_legend(nrow = 1)) +
  labs(
    title    = "Shipment size against shipment value",
    subtitle = "Every monthly record, both axes log",
    x = "Net weight", y = "Declared value", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.2, dpi = 300, bg = "white")
