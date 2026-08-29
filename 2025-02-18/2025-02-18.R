# TidyTuesday 2025-02-18 -- Agencies from the FBI Crime Data API
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-02-18
# 19,166 US law-enforcement agencies and their NIBRS reporting status.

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

src <- "Source: TidyTuesday 2025-02-18 - FBI Crime Data API (via {cde})"
navy <- "#1D3557"; brick <- "#A4243B"; sage <- "#4F772D"; sand <- "#E9A03C"

ag <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-02-18/agencies.csv",
  show_col_types = FALSE
)

# ---- Plot 1: where the agencies are ------------------------------------------
p1_dat <- ag |>
  filter(!is.na(latitude), !is.na(longitude),
         longitude > -130, longitude < -65, latitude > 24, latitude < 50)

p1 <- ggplot() +
  geom_polygon(data = map_data("state"), aes(long, lat, group = group),
               fill = "grey94", colour = "white", linewidth = 0.3) +
  geom_point(data = p1_dat, aes(longitude, latitude, colour = is_nibrs),
             size = 0.35, alpha = 0.55) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_colour_manual(values = c(`TRUE` = sage, `FALSE` = brick), name = NULL,
                      labels = c(`TRUE` = "Reports to NIBRS",
                                 `FALSE` = "Does not report")) +
  guides(colour = guide_legend(override.aes = list(size = 4, alpha = 1))) +
  labs(
    title    = "Every US law-enforcement agency with a location",
    subtitle = "Coloured by whether it reports to the National Incident-Based Reporting System",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 9.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: the long road to NIBRS -------------------------------------------
p2_dat <- ag |>
  filter(!is.na(nibrs_start_date)) |>
  count(year = year(nibrs_start_date)) |>
  arrange(year) |>
  mutate(cum = cumsum(n))

p2 <- ggplot(p2_dat, aes(year, n)) +
  geom_col(aes(fill = n), width = 0.85) +
  scale_fill_gradientn(colours = c("#CBE0CB", sage, "#20401F"), guide = "none") +
  scale_x_continuous(breaks = seq(1985, 2025, 5)) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "When agencies joined NIBRS",
    subtitle = "Agencies starting to report in each year",
    x = NULL, y = "Agencies", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 3: what kind of agency ----------------------------------------------
p3 <- ag |>
  filter(!is.na(agency_type)) |>
  count(agency_type, is_nibrs) |>
  mutate(total = sum(n), .by = agency_type) |>
  mutate(agency_type = fct_reorder(agency_type, total)) |>
  ggplot(aes(n, agency_type, fill = is_nibrs)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(`TRUE` = sage, `FALSE` = brick), name = NULL,
                    labels = c(`TRUE` = "Reports to NIBRS",
                               `FALSE` = "Does not report")) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "The kinds of agency in the database",
    subtitle = "Agencies by type and NIBRS status",
    x = "Agencies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.2, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: state by state ----------------------------------------------------
p4_dat <- ag |>
  summarise(agencies = n(), nibrs = mean(is_nibrs), .by = state) |>
  mutate(state = fct_reorder(state, nibrs))

p4 <- ggplot(p4_dat, aes(nibrs, state)) +
  geom_segment(aes(x = 0, xend = nibrs, yend = state), colour = "grey87",
               linewidth = 0.7) +
  geom_point(aes(size = agencies, colour = nibrs)) +
  scale_colour_gradient(low = brick, high = sage, labels = percent,
                        guide = cbar("Share reporting to NIBRS")) +
  scale_size_area(max_size = 6, labels = comma, name = "Agencies in the state") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "NIBRS coverage varies enormously by state",
    subtitle = "Share of each state's agencies reporting to NIBRS",
    x = "Share reporting", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.7)))

ggsave("plot4.png", p4, width = 9, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 5: the counties with the most agencies -------------------------------
p5_dat <- ag |>
  filter(county != "NOT SPECIFIED") |>
  count(state_abbr, county) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(lab = fct_reorder(paste0(str_to_title(county), ", ", state_abbr), n))

p5 <- ggplot(p5_dat, aes(n, lab, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#BFC9DB", navy, "#0B1B2E"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The counties with the most agencies",
    subtitle = "Law-enforcement agencies registered in each county",
    x = "Agencies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.8, height = 6.4, dpi = 300, bg = "white")
