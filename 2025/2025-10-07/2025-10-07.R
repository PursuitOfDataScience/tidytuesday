# TidyTuesday 2025-10-07 -- EuroLeague Basketball
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-10-07
# The twenty clubs of the 2025-26 EuroLeague season and their honours.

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

src <- "Source: TidyTuesday 2025-10-07 - Wikipedia, EuroLeague Basketball"
court <- "#C87137"; net <- "#22333B"; hoop <- "#E4572E"; line <- "#2A6F97"

el <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-07/euroleague_basketball.csv",
  show_col_types = FALSE
) |>
  rename(city = `Home city`, capacity = Capacity, last = `Last season`,
         f4 = FinalFour_Appearances, titles = Titles_Won,
         f4_years = Years_of_FinalFour_Appearances,
         title_years = Years_of_Titles_Won) |>
  mutate(capacity = parse_number(capacity))

# ---- Plot 1: honours and arenas ---------------------------------------------------
p1_dat <- el |> mutate(Team = fct_reorder(Team, titles + f4 / 20))

p1 <- ggplot(p1_dat, aes(y = Team)) +
  geom_segment(aes(x = 0, xend = f4, yend = Team), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(x = f4, colour = "Final Four appearances"), size = 3.6) +
  geom_point(aes(x = titles, colour = "Titles won"), size = 3.6) +
  scale_colour_manual(values = c(`Final Four appearances` = line,
                                 `Titles won` = hoop), name = NULL) +
  scale_x_continuous(breaks = pretty_breaks(7), expand = expansion(c(0, 0.05))) +
  labs(
    title    = "EuroLeague honours by club",
    subtitle = "Final Four appearances and titles won",
    x = "Count", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.8, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 2: arena size against success ---------------------------------------------
p2 <- ggplot(el, aes(capacity, f4)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = Country, size = titles + 1)) +
  geom_text_repel(aes(label = Team), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.55, force = 6,
                  seed = 3, max.overlaps = Inf, segment.colour = "grey65") +
  scale_colour_viridis_d(option = "turbo", end = 0.94, name = NULL) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_continuous(labels = comma) +
  guides(colour = guide_legend(nrow = 2)) +
  labs(
    title    = "Arena capacity against Final Four appearances",
    subtitle = "Point size shows titles won",
    x = "Arena capacity", y = "Final Four appearances", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: the countries of the league ---------------------------------------------
p3_dat <- el |>
  summarise(clubs = n(), titles = sum(titles), f4 = sum(f4),
            seats = sum(capacity), .by = Country) |>
  mutate(Country = fct_reorder(Country, clubs))

p3 <- ggplot(p3_dat, aes(clubs, Country)) +
  geom_col(aes(fill = titles), width = 0.72) +
  geom_text(aes(label = paste0(comma(seats), " seats")), hjust = -0.1,
            size = 3, colour = "grey40") +
  scale_fill_viridis_c(option = "inferno", direction = -1, end = 0.9,
                       guide = cbar("Titles won by the country's clubs")) +
  scale_x_continuous(breaks = 1:4, expand = expansion(c(0, 0.45))) +
  labs(
    title    = "Where the EuroLeague clubs are",
    subtitle = "Clubs per country in the 2025-26 season",
    x = "Clubs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 4: a timeline of Final Fours ------------------------------------------------
p4_dat <- el |>
  filter(!is.na(f4_years)) |>
  separate_longer_delim(f4_years, ", ") |>
  mutate(year = suppressWarnings(as.integer(str_extract(f4_years, "\\d{4}")))) |>
  filter(!is.na(year)) |>
  left_join(el |> filter(!is.na(title_years)) |>
              separate_longer_delim(title_years, ", ") |>
              transmute(Team, year = suppressWarnings(
                          as.integer(str_extract(title_years, "\\d{4}"))),
                        won = TRUE) |>
              filter(!is.na(year)),
            by = c("Team", "year")) |>
  mutate(won = replace_na(won, FALSE),
         Team = fct_reorder(Team, year, min))

p4 <- ggplot(p4_dat, aes(year, Team)) +
  geom_line(aes(group = Team), colour = "grey88", linewidth = 0.4) +
  geom_point(aes(colour = won, size = won)) +
  scale_colour_manual(values = c(`TRUE` = hoop, `FALSE` = line), name = NULL,
                      labels = c(`TRUE` = "Won the title",
                                 `FALSE` = "Reached the Final Four")) +
  scale_size_manual(values = c(`TRUE` = 3.4, `FALSE` = 2), guide = "none") +
  scale_x_continuous(breaks = seq(1990, 2025, 5)) +
  labs(
    title    = "Thirty years of Final Fours",
    subtitle = "Every Final Four appearance by a current EuroLeague club",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the arenas ------------------------------------------------------------
p5_dat <- el |>
  distinct(Arena, city, capacity) |>
  mutate(Arena = fct_reorder(paste0(Arena, " (", city, ")"), capacity))

p5 <- ggplot(p5_dat, aes(capacity, Arena, fill = capacity)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = comma(capacity)), hjust = -0.15, size = 3,
            colour = "grey35") +
  scale_fill_gradientn(colours = c("#F0D6BE", court, "#5C3413"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.14))) +
  labs(
    title    = "Where EuroLeague basketball is played",
    subtitle = "Arena capacity for the 2025-26 season",
    x = "Capacity", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 6.4, dpi = 300, bg = "white")
