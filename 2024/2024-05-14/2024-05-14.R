# TidyTuesday 2024-05-14 -- The Great American Coffee Taste Test
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-05-14
# 4,042 people tasted four coffees blind and answered a long survey.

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

src <- "Source: TidyTuesday 2024-05-14 - James Hoffmann & Cometeer, Great American Coffee Taste Test"
bean <- "#4B3621"; crema <- "#C68B59"; leaf <- "#5B8266"; berry <- "#9E2B25"
cpal <- c(`Coffee A` = "#E4B363", `Coffee B` = "#9E2B25",
          `Coffee C` = "#5B8266", `Coffee D` = "#3D5A80")

cof <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-05-14/coffee_survey.csv",
  show_col_types = FALSE
)

# ---- Plot 1: the drink of choice ----------------------------------------------
p1_dat <- cof |>
  filter(!is.na(favorite)) |>
  count(favorite) |>
  mutate(share = n / sum(n), favorite = fct_reorder(favorite, n))

p1 <- ggplot(p1_dat, aes(share, favorite, fill = share)) +
  geom_col(width = 0.72) +
  scale_fill_gradient(low = crema, high = bean, guide = "none") +
  scale_x_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What this crowd actually drinks",
    subtitle = "Favourite coffee drink among 3,980 respondents who answered",
    x = "Share of respondents", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the four cups, rated ---------------------------------------------
p2_dat <- cof |>
  select(submission_id, matches("^coffee_[a-d]_(bitterness|acidity|personal_preference)$")) |>
  pivot_longer(-submission_id, names_to = "key", values_to = "score") |>
  filter(!is.na(score)) |>
  separate_wider_regex(key, c("coffee_", cup = "[a-d]", "_", trait = ".*")) |>
  mutate(cup = paste("Coffee", str_to_upper(cup)),
         trait = factor(trait, c("bitterness", "acidity", "personal_preference"),
                        c("Bitterness", "Acidity", "Personal preference"))) |>
  count(cup, trait, score) |>
  mutate(share = n / sum(n), .by = c(cup, trait))

p2 <- ggplot(p2_dat, aes(score, share, fill = cup)) +
  geom_col(width = 0.78) +
  facet_grid(rows = vars(cup), cols = vars(trait)) +
  scale_fill_manual(values = cpal, guide = "none") +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(labels = percent, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "How the four blind cups scored",
    subtitle = "Share of tasters giving each 1-to-5 score",
    x = "Score given", y = "Share of tasters", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: expertise changes the verdict ------------------------------------
p3_dat <- cof |>
  filter(!is.na(prefer_overall), !is.na(expertise)) |>
  count(expertise, prefer_overall) |>
  mutate(share = n / sum(n), .by = expertise)

p3 <- ggplot(p3_dat, aes(expertise, share, fill = prefer_overall)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = cpal, name = NULL) +
  scale_x_continuous(breaks = 1:10, expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "Self-rated experts converge on Coffee D",
    subtitle = "Favourite of the four blind cups, by self-rated coffee expertise",
    x = "Self-rated expertise (1 = novice, 10 = expert)",
    y = "Share of tasters", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: what people pay, and what they would pay -------------------------
lv <- c("<$2", "$2-$4", "$4-$6", "$6-$8", "$8-$10", "$10-$15", "$15-$20",
        "More than $20")

p4_dat <- cof |>
  select(most_paid, most_willing) |>
  pivot_longer(everything(), names_to = "q", values_to = "band") |>
  filter(!is.na(band)) |>
  mutate(band = factor(band, lv),
         q = factor(q, c("most_paid", "most_willing"),
                    c("Most ever paid for a cup", "Most willing to pay"))) |>
  count(q, band) |>
  mutate(share = n / sum(n), .by = q) |>
  mutate(signed = if_else(q == "Most ever paid for a cup", -share, share))

p4 <- ggplot(p4_dat, aes(signed, band, fill = q)) +
  geom_col(width = 0.74) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  scale_x_continuous(labels = function(x) percent(abs(x))) +
  scale_fill_manual(values = c(`Most ever paid for a cup` = bean,
                               `Most willing to pay` = leaf), name = NULL) +
  labs(
    title    = "What a cup costs, and what it is worth",
    subtitle = "Left: the most respondents have ever paid. Right: the most they would pay",
    x = "Share of respondents", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 5: expertise by preferred roast -------------------------------------
p5_dat <- cof |>
  filter(!is.na(roast_level), !is.na(expertise)) |>
  mutate(roast_level = fct_reorder(roast_level, expertise, median)) |>
  add_count(roast_level) |>
  filter(n >= 40)

p5 <- ggplot(p5_dat, aes(expertise, roast_level, fill = after_stat(x))) +
  geom_density_ridges_gradient(scale = 1.45, colour = "white", linewidth = 0.4,
                               rel_min_height = 0.01, bandwidth = 0.7) +
  scale_fill_gradientn(colours = c("#E8D5B7", crema, bean),
                       guide = cbar("Self-rated expertise")) +
  scale_x_continuous(breaks = 1:10, limits = c(0, 11)) +
  labs(
    title    = "Who says they know coffee",
    subtitle = "Distribution of self-rated expertise by preferred roast level",
    x = "Self-rated expertise (1-10)", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 5.8, dpi = 300, bg = "white")
