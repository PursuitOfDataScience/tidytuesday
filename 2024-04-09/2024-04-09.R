# TidyTuesday 2024-04-09 -- Solar Eclipses
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-04-09
# NASA's Scientific Visualization Studio: every US settlement that saw the
# 2023 annular and 2024 total eclipses, with contact times in UTC.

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

theme_set(theme_tt(dark = TRUE))
src  <- "Source: TidyTuesday 2024-04-09 - NASA Scientific Visualization Studio"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-04-09/"
night <- "#14161C"; corona <- "#FFD166"; ring <- "#EF476F"; sky <- "#118AB2"

total_24   <- read_csv(paste0(base, "eclipse_total_2024.csv"),   show_col_types = FALSE)
annular_23 <- read_csv(paste0(base, "eclipse_annular_2023.csv"), show_col_types = FALSE)
partial_24 <- read_csv(paste0(base, "eclipse_partial_2024.csv"), show_col_types = FALSE)

secs <- function(x) as.numeric(hms(x))

usa <- map_data("state")

# ---- Plot 1: two shadows across one country ----------------------------------
paths <- bind_rows(
  total_24   |> transmute(lat, lon, event = "Total, 8 April 2024"),
  annular_23 |> transmute(lat, lon, event = "Annular, 14 October 2023")
)

p1 <- ggplot() +
  geom_polygon(data = usa, aes(long, lat, group = group),
               fill = "#1F2430", colour = "#2E3644", linewidth = 0.25) +
  geom_point(data = paths, aes(lon, lat, colour = event), size = 0.55, alpha = 0.75) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5, xlim = c(-125, -66), ylim = c(24, 50)) +
  scale_colour_manual(values = c(`Total, 8 April 2024` = corona,
                                 `Annular, 14 October 2023` = ring), name = NULL) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = "Where the shadow fell",
    subtitle = "Every settlement inside the two eclipse paths",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 9.6, height = 6.4, dpi = 300, bg = night)

# ---- Plot 2: how long totality lasted ----------------------------------------
tot <- total_24 |>
  mutate(dur = (secs(eclipse_4) - secs(eclipse_3)) / 60) |>
  filter(dur > 0, dur < 6)

p2 <- ggplot(tot, aes(lon, dur)) +
  geom_point(aes(colour = dur), size = 0.7, alpha = 0.7) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), colour = "white",
              linewidth = 0.8, se = FALSE) +
  scale_colour_gradientn(colours = c("#6A2C70", ring, corona),
                         guide = cbar("Minutes of totality")) +
  scale_x_continuous(labels = function(x) paste0(abs(x), "°W")) +
  labs(
    title    = "Totality ran longest at the Texas end of the path",
    subtitle = "Duration of totality for each settlement, against its longitude",
    x = "Longitude", y = "Minutes of totality", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot2.png", p2, width = 9.4, height = 5.6, dpi = 300, bg = night)

# ---- Plot 3: the shadow's timetable ------------------------------------------
p3_dat <- tot |>
  mutate(t = as_datetime("2024-04-08") + secs(eclipse_3),
         state = fct_reorder(state, secs(eclipse_3)))

p3 <- ggplot(p3_dat, aes(t, state, fill = after_stat(x))) +
  geom_violin(aes(group = state), colour = NA, fill = corona, alpha = 0.55,
              width = 1.4, scale = "width") +
  stat_summary(aes(group = state), fun = median, geom = "point", colour = "white",
               size = 1.6) +
  scale_x_datetime(date_labels = "%H:%M", date_breaks = "20 min") +
  labs(
    title    = "Totality swept west to east in 67 minutes",
    subtitle = "When totality began (UTC) in each state; dots mark the state median",
    x = "Start of totality (UTC)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot3.png", p3, width = 9.4, height = 6, dpi = 300, bg = night)

# ---- Plot 4: which states got the best view ----------------------------------
p4_dat <- tot |>
  summarise(places = n(), best = max(dur), med = median(dur), .by = state) |>
  mutate(state = fct_reorder(state, med))

p4 <- ggplot(p4_dat, aes(y = state)) +
  geom_segment(aes(x = med, xend = best, yend = state), colour = "grey35",
               linewidth = 1) +
  geom_point(aes(x = med, size = places), colour = sky) +
  geom_point(aes(x = best), colour = corona, size = 2.6) +
  scale_size_area(max_size = 7, name = "Settlements in the path") +
  labs(
    title    = "Median and best totality, state by state",
    subtitle = "Blue marks the median settlement, gold the longest totality in the state",
    x = "Minutes of totality", y = NULL, caption = src
  ) +
  theme_tt(grid = "x", dark = TRUE)

ggsave("plot4.png", p4, width = 9, height = 6, dpi = 300, bg = night)

# ---- Plot 5: how deep the partial eclipse went -------------------------------
p5_dat <- partial_24 |>
  filter(eclipse_1 != "0:00:00") |>
  mutate(span = (secs(eclipse_5) - secs(eclipse_1)) / 60) |>
  filter(span > 0, span < 400)

p5 <- ggplot(p5_dat, aes(lat, span)) +
  geom_hex(bins = 45) +
  scale_fill_gradientn(colours = c("#22252E", "#6A2C70", ring, corona),
                       trans = "log10", labels = comma,
                       guide = cbar("Settlements per cell")) +
  scale_x_continuous(labels = function(x) paste0(x, "°N")) +
  labs(
    title    = "The partial eclipse lasted longest in the south",
    subtitle = "Minutes between first and last contact in 2024, by latitude",
    x = "Latitude", y = "Minutes of partial eclipse", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot5.png", p5, width = 9.4, height = 5.8, dpi = 300, bg = night)
