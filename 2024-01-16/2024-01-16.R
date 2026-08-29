# TidyTuesday 2024-01-16 -- US Polling Places, 2012-2020
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-01-16
# 461,445 polling-place records collected by The Center for Public Integrity.

library(tidyverse)
library(scales)
library(ggridges)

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

src <- "Source: TidyTuesday 2024-01-16 - Center for Public Integrity polling places"
navy <- "#22223B"; rose <- "#C9184A"; sage <- "#4F772D"

pp <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-01-16/polling_places.csv",
  show_col_types = FALSE
)

general <- pp |>
  filter(month(election_date) == 11) |>
  mutate(cycle = year(election_date))

# ---- Plot 1: coverage, state by state and cycle by cycle ---------------------
p1_dat <- general |> count(state, cycle)

p1 <- p1_dat |>
  mutate(state = fct_reorder(state, n, sum)) |>
  ggplot(aes(factor(cycle), state, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, breaks = c(10, 100, 1000, 10000),
                       guide = cbar("Polling places recorded (log scale)")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Which states are covered, and when",
    subtitle = "Records for each November general election; blanks mean no data for that state and year",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot1.png", p1, width = 8.6, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 2: what happened between 2012 and 2020 -----------------------------
p2_dat <- p1_dat |>
  filter(cycle %in% c(2012, 2020)) |>
  pivot_wider(names_from = cycle, values_from = n, names_prefix = "y") |>
  drop_na() |>
  mutate(change = y2020 / y2012 - 1,
         state  = fct_reorder(state, change),
         dir    = if_else(change >= 0, "More places in 2020", "Fewer places in 2020"))

p2 <- ggplot(p2_dat, aes(change, state, fill = dir)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_fill_manual(values = c(`More places in 2020` = sage,
                               `Fewer places in 2020` = rose), name = NULL) +
  scale_x_continuous(labels = label_percent()) +
  labs(
    title    = "Eight years of consolidation - and expansion",
    subtitle = "Change in recorded polling places between the 2012 and 2020 general elections",
    x = "Change, 2012 to 2020", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.6, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: America votes in churches, schools and halls --------------------
venues <- tribble(
  ~venue,              ~pattern,
  "School",            "SCHOOL|ELEMENTARY|HIGH SCH|MIDDLE SCH|ACADEMY",
  "Church",            "CHURCH|CHAPEL|PARISH|TEMPLE|SYNAGOGUE|MOSQUE|CATHEDRAL",
  "Community centre",  "COMMUNITY|REC CENTER|RECREATION|SENIOR CENTER|YMCA",
  "Town or city hall", "TOWN HALL|CITY HALL|VILLAGE HALL|TOWNSHIP HALL|MUNICIPAL",
  "Fire station",      "FIRE (STATION|HALL|DEPT|DEPARTMENT|CO)|FIREHOUSE",
  "Library",           "LIBRARY",
  "Courthouse",        "COURTHOUSE|COURT HOUSE",
  "Club or lodge",     "AMERICAN LEGION|VFW|ELKS|MASONIC|LODGE|GRANGE|COUNTRY CLUB",
  "Park building",     "PARK |PARK$|FIELD HOUSE|FIELDHOUSE",
  "Apartments",        "APARTMENT|TOWERS|CONDOMINIUM|MOBILE HOME"
)

nm <- str_to_upper(coalesce(general$name, ""))
p3_dat <- venues |>
  mutate(n = map_int(pattern, ~ sum(str_detect(nm, .x)))) |>
  mutate(share = n / length(nm), venue = fct_reorder(venue, n))

p3 <- ggplot(p3_dat, aes(share, venue)) +
  geom_segment(aes(x = 0, xend = share, yend = venue), colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = share), size = 5) +
  scale_colour_gradient(low = "#8FB8DE", high = navy, guide = "none") +
  scale_x_continuous(labels = label_percent(accuracy = 1),
                     expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where Americans actually cast a ballot",
    subtitle = "Share of general-election polling places whose name matches each kind of building",
    x = "Share of all recorded polling places", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: who keeps the register ------------------------------------------
p4 <- general |>
  count(cycle, jurisdiction_type) |>
  mutate(jurisdiction_type = fct_na_value_to_level(jurisdiction_type, "unknown"),
         jurisdiction_type = fct_reorder(str_replace_all(jurisdiction_type, "_", " "), n, sum)) |>
  ggplot(aes(factor(cycle), n, fill = jurisdiction_type)) +
  geom_col(position = "fill", width = 0.72) +
  scale_fill_brewer(palette = "BrBG", direction = -1, name = NULL) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "The administrative unit behind each polling place",
    subtitle = "Composition of records by jurisdiction type in each general election",
    x = NULL, y = "Share of records", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 8.8, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: how big is a county's polling operation? ------------------------
p5_dat <- general |>
  filter(!is.na(county_name)) |>
  count(cycle, state, county_name) |>
  mutate(cycle = factor(cycle, levels = rev(sort(unique(cycle)))))

p5 <- ggplot(p5_dat, aes(n, cycle, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.9, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.004) +
  scale_x_log10(labels = comma, breaks = c(1, 10, 100, 1000, 5000)) +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Polling places in the county")) +
  labs(
    title    = "Most counties run a few dozen polling places",
    subtitle = "Distribution of polling places per county in each general election, log scale",
    x = "Polling places in the county", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 5.8, dpi = 300, bg = "white")
