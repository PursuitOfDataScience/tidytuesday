# TidyTuesday 2025-05-13 -- Seismic Events at Mount Vesuvius
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-05-13
# 12,027 earthquakes recorded at Mount Vesuvius, 2011-2024.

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

theme_set(theme_tt(dark = TRUE))
src   <- "Source: TidyTuesday 2025-05-13 - Osservatorio Vesuviano (INGV)"
night <- "#14161C"
lava  <- c("#FFE082", "#FFB300", "#E4572E", "#8E1B1B")

ves <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-05-13/vesuvius.csv",
  show_col_types = FALSE
) |>
  mutate(stamp = as_datetime(time), date = as_date(stamp),
         hour = hour(stamp))

# ---- Plot 1: fourteen years of tremors ----------------------------------------
p1 <- ves |>
  count(month = floor_date(date, "month")) |>
  ggplot(aes(month, n)) +
  geom_col(aes(fill = n), width = 28) +
  scale_fill_gradientn(colours = lava, guide = "none") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Earthquakes under Vesuvius, month by month",
    subtitle = "Events recorded by the Osservatorio Vesuviano",
    x = NULL, y = "Events recorded", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = night)

# ---- Plot 2: the shape of the swarm --------------------------------------------
p2_dat <- ves |> filter(!is.na(latitude), !is.na(longitude), !is.na(depth_km))

p2 <- ggplot(p2_dat, aes(longitude, latitude)) +
  geom_point(aes(colour = depth_km, size = duration_magnitude_md), alpha = 0.55) +
  scale_colour_gradientn(colours = rev(lava),
                         guide = cbar("Depth below the surface (km)")) +
  scale_size_area(max_size = 5, name = "Duration magnitude") +
  coord_quickmap() +
  labs(
    title    = "Where the earthquakes happen",
    subtitle = "Every located event, coloured by depth",
    x = "Longitude", y = "Latitude", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot2.png", p2, width = 8.6, height = 8, dpi = 300, bg = night)

# ---- Plot 3: how deep and how strong -------------------------------------------
p3 <- ves |>
  filter(!is.na(depth_km), !is.na(duration_magnitude_md)) |>
  ggplot(aes(duration_magnitude_md, depth_km)) +
  geom_hex(bins = 40) +
  scale_fill_gradientn(colours = c("#22252E", "#5C3D7A", "#E4572E", "#FFE082"),
                       trans = "log10", guide = cbar("Events per cell")) +
  scale_y_reverse() +
  labs(
    title    = "Magnitude against depth",
    subtitle = "Depth increases downward",
    x = "Duration magnitude", y = "Depth (km)", caption = src
  ) +
  theme_tt(dark = TRUE)

ggsave("plot3.png", p3, width = 9, height = 5.8, dpi = 300, bg = night)

# ---- Plot 4: the clock and the calendar ----------------------------------------
p4_dat <- ves |>
  count(year, hour) |>
  mutate(share = n / sum(n), .by = year)

p4 <- ggplot(p4_dat, aes(hour, factor(year), fill = share)) +
  geom_tile(colour = night, linewidth = 0.5) +
  scale_fill_gradientn(colours = c("#22252E", "#5C3D7A", "#E4572E", "#FFE082"),
                       labels = percent, guide = cbar("Share of the year's events")) +
  scale_x_continuous(breaks = seq(0, 23, 3), labels = function(x) sprintf("%02d:00", x),
                     expand = c(0, 0)) +
  scale_y_discrete(limits = rev, expand = c(0, 0)) +
  labs(
    title    = "The hour of the tremor",
    subtitle = "Share of each year's events recorded in each hour (UTC)",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE)

ggsave("plot4.png", p4, width = 9.4, height = 5.2, dpi = 300, bg = night)

# ---- Plot 5: the biggest events -------------------------------------------------
p5_dat <- ves |>
  filter(!is.na(duration_magnitude_md)) |>
  mutate(strong = duration_magnitude_md >= 2)

p5 <- ggplot(p5_dat, aes(stamp, duration_magnitude_md)) +
  geom_point(aes(colour = strong, size = strong), alpha = 0.55) +
  geom_smooth(method = "loess", formula = y ~ x, span = 0.2, se = FALSE,
              colour = "#FFE082", linewidth = 0.9) +
  scale_colour_manual(values = c(`TRUE` = "#E4572E", `FALSE` = "grey45"),
                      guide = "none") +
  scale_size_manual(values = c(`TRUE` = 2.4, `FALSE` = 0.7), guide = "none") +
  scale_x_datetime(date_breaks = "2 years", date_labels = "%Y") +
  labs(
    title    = "Every recorded magnitude, 2011 to 2024",
    subtitle = "Events of magnitude 2 and above are highlighted",
    x = NULL, y = "Duration magnitude", caption = src
  ) +
  theme_tt(grid = "y", dark = TRUE)

ggsave("plot5.png", p5, width = 9.6, height = 5.4, dpi = 300, bg = night)
