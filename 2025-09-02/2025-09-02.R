# TidyTuesday 2025-09-02 -- FrogID Records
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-09-02
# 136,621 citizen-science frog call records from across Australia.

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

src  <- "Source: TidyTuesday 2025-09-02 - FrogID, Australian Museum"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-09-02/"
pond <- "#2A6F97"; reed <- "#4F772D"; clay <- "#BC6C25"; dusk <- "#7B4B94"

frogs <- read_csv(paste0(base, "frogID_data.csv"), show_col_types = FALSE)
names_ <- read_csv(paste0(base, "frog_names.csv"), show_col_types = FALSE)

frogs <- frogs |>
  left_join(distinct(names_, scientificName, .keep_all = TRUE),
            by = "scientificName") |>
  mutate(hour = as.integer(str_sub(eventTime, 1, 2)),
         month = month(eventDate, label = TRUE))

# ---- Plot 1: the map of a listening year ----------------------------------------
aus <- map_data("world", region = "Australia") |>
  filter(long > 110, long < 156, lat > -45, lat < -9)

p1 <- ggplot() +
  geom_polygon(data = aus, aes(long, lat, group = group), fill = "grey94",
               colour = "white", linewidth = 0.3) +
  geom_point(data = frogs, aes(decimalLongitude, decimalLatitude,
                               colour = subfamily), size = 0.28, alpha = 0.35) +
  coord_map("albers", lat0 = -18, lat1 = -36, xlim = c(112, 155),
            ylim = c(-44, -9.5)) +
  scale_colour_manual(values = c(Myobatrachid = reed, Hylid = pond,
                                 Microhylidae = clay, Ranid = dusk,
                                 Toad = "#A4243B"), name = NULL,
                      na.value = "grey70") +
  guides(colour = guide_legend(nrow = 2, override.aes = list(size = 4, alpha = 1))) +
  labs(
    title    = "Every frog heard by FrogID",
    subtitle = "136,621 verified call records, coloured by frog family",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 9, height = 8.2, dpi = 300, bg = "white")

# ---- Plot 2: the chorus has a clock -----------------------------------------------
p2_dat <- frogs |>
  filter(!is.na(hour)) |>
  count(hour, month) |>
  mutate(share = n / sum(n), .by = month)

p2 <- ggplot(p2_dat, aes(hour, fct_rev(month), fill = share)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_viridis_c(option = "mako", direction = -1, labels = percent,
                       guide = cbar("Share of the month's records")) +
  scale_x_continuous(breaks = seq(0, 23, 3), labels = function(x) sprintf("%02d:00", x),
                     expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Frogs call after dark, mostly in spring",
    subtitle = "Share of each month's records by hour of the recording",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: the species most often heard -----------------------------------------
p3_dat <- frogs |>
  count(scientificName, commonName, subfamily) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(lab = fct_reorder(coalesce(commonName, scientificName), n))

p3 <- ggplot(p3_dat, aes(n, lab, fill = subfamily)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Myobatrachid = reed, Hylid = pond,
                               Microhylidae = clay, Ranid = dusk,
                               Toad = "#A4243B"), name = NULL,
                    na.value = "grey70") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The frogs Australians hear most",
    subtitle = "Verified records per species",
    x = "Records", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 4: state by state ----------------------------------------------------------
p4_dat <- frogs |>
  count(stateProvince, subfamily) |>
  mutate(total = sum(n), .by = stateProvince) |>
  mutate(stateProvince = fct_reorder(str_trunc(stateProvince, 30), total))

p4 <- ggplot(p4_dat, aes(n, stateProvince, fill = subfamily)) +
  geom_col(position = "fill", width = 0.72) +
  scale_fill_manual(values = c(Myobatrachid = reed, Hylid = pond,
                               Microhylidae = clay, Ranid = dusk,
                               Toad = "#A4243B"), name = NULL,
                    na.value = "grey70") +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Different frogs in different states",
    subtitle = "Share of each state's records by frog family",
    x = "Share of the state's records", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: the recorders --------------------------------------------------------
p5_dat <- frogs |>
  count(recordedBy, name = "records") |>
  count(records, name = "people")

p5 <- ggplot(p5_dat, aes(records, people)) +
  geom_point(aes(colour = people), size = 2, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, colour = pond, se = FALSE,
              linewidth = 0.9) +
  scale_colour_viridis_c(option = "mako", direction = -1, trans = "log10",
                         guide = "none") +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = comma) +
  labs(
    title    = "A few people record an enormous number of frogs",
    subtitle = "How many contributors submitted each number of records; both axes log",
    x = "Records submitted", y = "Contributors", caption = src
  )

ggsave("plot5.png", p5, width = 9, height = 5.6, dpi = 300, bg = "white")
