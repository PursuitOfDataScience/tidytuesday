# TidyTuesday 2024-06-11 -- Campus Pride Index
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-06-11
# 238 US campuses rated 1 to 5 stars for LGBTQ friendliness, plus campus tags.

library(tidyverse)
library(scales)
library(ggrepel)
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

src  <- "Source: TidyTuesday 2024-06-11 - Campus Pride Index"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-06-11/"
rain <- c("#E40303", "#FF8C00", "#FFED00", "#008026", "#24408E", "#732982")

pride <- read_csv(paste0(base, "pride_index.csv"),      show_col_types = FALSE)
tags  <- read_csv(paste0(base, "pride_index_tags.csv"), show_col_types = FALSE)

pride <- pride |> mutate(state = str_extract(campus_location, "[A-Z]{2}$"))

# ---- Plot 1: the star ratings -------------------------------------------------
p1_dat <- pride |>
  count(rating) |>
  mutate(share = n / sum(n))

p1 <- ggplot(p1_dat, aes(factor(rating), n, fill = rating)) +
  geom_col(width = 0.72) +
  geom_text(aes(label = n), vjust = -0.5, size = 3.6, colour = "grey30") +
  scale_fill_gradientn(colours = rev(rain), guide = "none") +
  scale_y_continuous(expand = expansion(c(0, 0.1))) +
  labs(
    title    = "How the 238 rated campuses score",
    subtitle = "Campus Pride Index star rating, in half-star steps",
    x = "Star rating", y = "Campuses", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 8.4, height = 5, dpi = 300, bg = "white")

# ---- Plot 2: town and gown ----------------------------------------------------
p2_dat <- pride |>
  mutate(community_type = fct_reorder(community_type, rating, median))

p2 <- ggplot(p2_dat, aes(rating, community_type, fill = community_type)) +
  geom_boxplot(width = 0.5, outlier.shape = NA, alpha = 0.55, linewidth = 0.4,
               colour = "grey30") +
  geom_jitter(height = 0.15, size = 1.6, alpha = 0.55, colour = "grey25") +
  scale_fill_manual(values = colorRampPalette(rain)(6), guide = "none") +
  labs(
    title    = "Rating by the kind of place the campus sits in",
    subtitle = "Each dot is one campus",
    x = "Star rating", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 3: size against score ----------------------------------------------
p3_lab <- bind_rows(slice_max(pride, students, n = 6, with_ties = FALSE),
                    filter(pride, rating == 5) |> slice_max(students, n = 6,
                                                            with_ties = FALSE))

p3 <- ggplot(pride, aes(students, rating)) +
  geom_jitter(aes(colour = rating), height = 0.06, size = 2.4, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey30", fill = "grey88",
              linewidth = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = str_trunc(campus_name, 34)), size = 2.9,
                  colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 5, max.overlaps = Inf, seed = 8,
                  segment.colour = "grey65") +
  scale_colour_gradientn(colours = rev(rain), guide = "none") +
  scale_x_log10(labels = comma) +
  labs(
    title    = "Bigger campuses, better ratings",
    subtitle = "Star rating against enrolment, log scale",
    x = "Students enrolled", y = "Star rating", caption = src
  )

ggsave("plot3.png", p3, width = 9.2, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: what kind of institution ----------------------------------------
p4_dat <- tags |>
  select(-campus_location) |>
  pivot_longer(-campus_name, names_to = "tag", values_to = "flag") |>
  filter(flag) |>
  left_join(select(pride, campus_name, rating), by = "campus_name") |>
  summarise(campuses = n(), rating = mean(rating), .by = tag) |>
  filter(campuses >= 3) |>
  mutate(tag = fct_reorder(str_to_sentence(str_replace_all(tag, "_", " ")), campuses))

p4 <- ggplot(p4_dat, aes(campuses, tag)) +
  geom_segment(aes(x = 0, xend = campuses, yend = tag), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = rating), size = 5) +
  scale_colour_gradientn(colours = c("#24408E", "#008026", "#FFED00", "#FF8C00"),
                         guide = cbar("Mean star rating")) +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Which kinds of campus are in the index",
    subtitle = "Campuses carrying each tag, coloured by their mean rating",
    x = "Campuses", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: the map ----------------------------------------------------------
st <- tibble(abb = state.abb, region = str_to_lower(state.name))

p5_dat <- pride |>
  summarise(campuses = n(), rating = mean(rating), .by = state) |>
  inner_join(st, by = c("state" = "abb"))

p5 <- map_data("state") |>
  left_join(p5_dat, by = "region") |>
  ggplot(aes(long, lat, group = group, fill = campuses)) +
  geom_polygon(colour = "white", linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_gradientn(colours = c("#F2F0EC", "#FFED00", "#FF8C00", "#732982"),
                       na.value = "grey93", guide = cbar("Rated campuses in the state")) +
  labs(
    title    = "Where the rated campuses are",
    subtitle = "Number of campuses in the index by state; grey states have none",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 9.2, height = 6, dpi = 300, bg = "white")
