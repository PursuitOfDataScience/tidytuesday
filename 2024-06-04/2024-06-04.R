# TidyTuesday 2024-06-04 -- Cheeses
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-06-04
# 1,187 cheeses scraped from cheese.com, with milk, texture, flavour and origin.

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

src <- "Source: TidyTuesday 2024-06-04 - cheese.com"
curd <- "#F2E8CF"; rind <- "#BC6C25"; mould <- "#606C38"; wine <- "#A63446"
mpal <- c(cow = "#DDA15E", goat = "#606C38", sheep = "#A63446", buffalo = "#283618",
          `several milks` = "#BC6C25", other = "grey65")

cheeses <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-06-04/cheeses.csv",
  show_col_types = FALSE
) |>
  mutate(
    milk_group = case_when(
      is.na(milk)                 ~ NA_character_,
      str_detect(milk, ",")       ~ "several milks",
      milk %in% c("cow", "goat", "sheep", "buffalo") ~ milk,
      TRUE                        ~ "other"),
    milk_group = factor(milk_group, names(mpal)),
    hardness = case_when(
      str_detect(type, "hard") & str_detect(type, "semi-hard") ~ "semi-hard",
      str_detect(type, "semi-soft") ~ "semi-soft",
      str_detect(type, "\\bhard")   ~ "hard",
      str_detect(type, "\\bsoft")   ~ "soft",
      str_detect(type, "fresh")     ~ "fresh",
      TRUE ~ NA_character_),
    fat = parse_number(fat_content)
  )

# ---- Plot 1: the cheese-making nations ---------------------------------------
p1_dat <- cheeses |>
  filter(!is.na(country)) |>
  separate_longer_delim(country, ", ") |>
  count(country) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(country = fct_reorder(country, n))

p1 <- ggplot(p1_dat, aes(n, country)) +
  geom_segment(aes(x = 0, xend = n, yend = country), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradient(low = "#E9C46A", high = rind, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Where the cheeses come from",
    subtitle = "Entries on cheese.com by country of origin",
    x = "Cheeses listed", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 2: which animal, in which country ----------------------------------
top_c <- as.character(p1_dat$country)[1:14]

p2 <- cheeses |>
  filter(country %in% top_c, !is.na(milk_group)) |>
  count(country, milk_group) |>
  mutate(total = sum(n), .by = country) |>
  ggplot(aes(n, fct_reorder(country, total), fill = milk_group)) +
  geom_col(position = "fill", width = 0.72) +
  scale_fill_manual(values = mpal, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Cow country, goat country",
    subtitle = "Milk used, as a share of each country's listed cheeses",
    x = "Share of the country's cheeses", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: how a cheese is described ---------------------------------------
p3_dat <- cheeses |>
  filter(!is.na(flavor)) |>
  separate_longer_delim(flavor, ", ") |>
  mutate(flavor = str_squish(flavor)) |>
  count(flavor) |>
  slice_max(n, n = 24, with_ties = FALSE) |>
  mutate(flavor = fct_reorder(flavor, n))

p3 <- ggplot(p3_dat, aes(n, flavor, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#E9EDC9", "#DDA15E", wine), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The vocabulary of cheese",
    subtitle = "Most common flavour words across 1,089 described cheeses",
    x = "Cheeses described that way", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 4: fat content by milk ---------------------------------------------
p4_dat <- cheeses |>
  filter(!is.na(fat), fat > 5, fat < 90, !is.na(milk_group)) |>
  add_count(milk_group) |>
  filter(n >= 12) |>
  mutate(milk_group = fct_reorder(milk_group, fat, median))

p4 <- ggplot(p4_dat, aes(fat, milk_group, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.4, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01, bandwidth = 3) +
  scale_fill_gradientn(colours = c("#E9EDC9", "#DDA15E", rind),
                       guide = cbar("Fat content (%)")) +
  scale_x_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "How rich is the cheese?",
    subtitle = "Declared fat content by kind of milk, where cheese.com records it",
    x = "Fat content", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: texture against rind --------------------------------------------
p5_dat <- cheeses |>
  filter(!is.na(hardness), !is.na(rind)) |>
  count(hardness, rind) |>
  mutate(hardness = factor(hardness, c("fresh", "soft", "semi-soft",
                                       "semi-hard", "hard")),
         rind = fct_reorder(rind, n, sum))

p5 <- ggplot(p5_dat, aes(hardness, rind, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = n, colour = n > 90), size = 3.2, show.legend = FALSE) +
  scale_fill_gradientn(colours = c("#FAF3DD", "#DDA15E", "#5C3B12"),
                       guide = cbar("Cheeses")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey25")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Body and rind",
    subtitle = "How many cheeses combine each texture class with each kind of rind",
    x = "Texture", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 8.6, height = 6, dpi = 300, bg = "white")
