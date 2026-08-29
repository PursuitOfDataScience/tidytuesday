# TidyTuesday 2024-02-27 -- Leap Day
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-02-27
# Wikipedia's February 29 page: notable births, deaths and events.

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

src  <- "Source: TidyTuesday 2024-02-27 - Wikipedia, February 29"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-02-27/"

births <- read_csv(paste0(base, "births.csv"), show_col_types = FALSE)
deaths <- read_csv(paste0(base, "deaths.csv"), show_col_types = FALSE)
events <- read_csv(paste0(base, "events.csv"), show_col_types = FALSE)

plum <- "#5F0F40"; teal <- "#0F4C5C"; amber <- "#E36414"; sage <- "#588157"

# ---- Plot 1: lifelines of the leap-day born ----------------------------------
p1_dat <- births |>
  filter(!is.na(year_death), year_death > year_birth) |>
  mutate(age = year_death - year_birth,
         person = fct_reorder(person, year_birth))

p1 <- ggplot(p1_dat, aes(y = person)) +
  geom_segment(aes(x = year_birth, xend = year_death, yend = person, colour = age),
               linewidth = 1.5, lineend = "round") +
  geom_point(aes(x = year_birth), colour = "grey45", size = 1.2) +
  scale_colour_viridis_c(option = "magma", end = 0.88, direction = -1,
                         guide = cbar("Age at death (years)")) +
  scale_x_continuous(breaks = seq(1500, 2000, 100)) +
  labs(
    title    = "Lifelines of people born on 29 February",
    subtitle = "Each bar runs from birth year to death year, oldest birth at the bottom",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.5)))

ggsave("plot1.png", p1, width = 9, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 2: births and deaths across the centuries --------------------------
p2_dat <- bind_rows(
  births |> transmute(year = year_birth, kind = "Born on 29 February"),
  deaths |> transmute(year = year_death, kind = "Died on 29 February")
) |>
  mutate(century = 100 * (year %/% 100) + 1) |>
  count(century, kind)

p2 <- ggplot(p2_dat, aes(century, n, fill = kind)) +
  geom_col(position = position_dodge(width = 78), width = 72) +
  scale_fill_manual(values = c(`Born on 29 February` = teal,
                               `Died on 29 February` = plum), name = NULL) +
  scale_x_continuous(breaks = seq(500, 2000, 200),
                     labels = function(x) paste0(x %/% 100 + 1, "th c.")) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "Wikipedia remembers the recent leap days best",
    subtitle = "Notable people born or dying on 29 February, by century",
    x = NULL, y = "People listed", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: the events of 29 February ---------------------------------------
p3_dat <- events |>
  arrange(year) |>
  mutate(lab = make.unique(str_trunc(event, 64)),
         lab = fct_rev(fct_inorder(lab)))

p3 <- ggplot(p3_dat, aes(year, lab)) +
  geom_segment(aes(x = 860, xend = year, yend = lab), colour = "grey89",
               linewidth = 0.5) +
  geom_point(colour = amber, size = 2.8) +
  geom_text(aes(label = year), hjust = -0.4, size = 2.9, colour = "grey35") +
  scale_x_continuous(limits = c(860, 2130), breaks = seq(900, 2000, 100),
                     expand = c(0, 0)) +
  labs(
    title    = "Eleven centuries of leap-day history",
    subtitle = "Every event Wikipedia records for 29 February, oldest at the top",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.62), hjust = 0),
        panel.grid.major.x = element_line(colour = "grey93", linewidth = 0.3))

ggsave("plot3.png", p3, width = 11, height = 9, dpi = 300, bg = "white")

# ---- Plot 4: what leap-day people did for a living ---------------------------
kw <- c("actor", "actress", "singer", "musician", "composer", "footballer",
        "baseball player", "ice hockey player", "cricketer", "politician",
        "lawyer", "writer", "poet", "painter", "physician", "bishop", "pope",
        "general", "engineer", "mathematician", "rapper", "director",
        "journalist", "chess", "golfer", "basketball player")

desc <- c(births$description, deaths$description) |> str_to_lower() |> replace_na("")
p4_dat <- tibble(role = kw) |>
  mutate(n = map_int(role, ~ sum(str_detect(desc, fixed(.x))))) |>
  filter(n > 0) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(role = fct_reorder(str_to_sentence(role), n))

p4 <- ggplot(p4_dat, aes(n, role)) +
  geom_segment(aes(x = 0, xend = n, yend = role), colour = "grey85", linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradient(low = "#A8C6A1", high = sage, guide = "none") +
  scale_x_continuous(breaks = pretty_breaks(6), expand = expansion(c(0, 0.07))) +
  labs(
    title    = "How the leap-day notables are described",
    subtitle = "Occupation words in the Wikipedia one-line descriptions of births and deaths",
    x = "People described that way", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 5: how long a leap-day life lasted ---------------------------------
p5_dat <- bind_rows(
  births |> filter(!is.na(year_death)) |>
    transmute(age = year_death - year_birth, kind = "Born on 29 February"),
  deaths |> filter(!is.na(year_birth)) |>
    transmute(age = year_death - year_birth, kind = "Died on 29 February")
) |> filter(age > 0, age < 110)

p5 <- ggplot(p5_dat, aes(age, fill = kind, colour = kind)) +
  geom_density(alpha = 0.35, linewidth = 0.9, adjust = 0.9) +
  geom_rug(alpha = 0.5, linewidth = 0.4) +
  scale_fill_manual(values = c(`Born on 29 February` = teal,
                               `Died on 29 February` = plum), name = NULL) +
  scale_colour_manual(values = c(`Born on 29 February` = teal,
                                 `Died on 29 February` = plum), name = NULL) +
  scale_x_continuous(breaks = seq(0, 110, 20)) +
  labs(
    title    = "Age at death, for the two leap-day lists",
    subtitle = "Density of lifespans where both years are recorded",
    x = "Age at death (years)", y = "Density", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.8, height = 5.2, dpi = 300, bg = "white")
