# TidyTuesday 2024-02-13 -- Valentine's Day Consumer Data
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-02-13
# US National Retail Federation surveys: spending 2010-2022, plus who buys what.

library(tidyverse)
library(scales)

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

src  <- "Source: TidyTuesday 2024-02-13 - US National Retail Federation via Suraj Das"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-02-13/"

drop_bom <- function(d) { names(d) <- sub("^﻿", "", names(d)); d }

spending <- read_csv(paste0(base, "historical_spending.csv"), show_col_types = FALSE) |> drop_bom()
by_age   <- read_csv(paste0(base, "gifts_age.csv"),           show_col_types = FALSE) |> drop_bom()
by_gender<- read_csv(paste0(base, "gifts_gender.csv"),        show_col_types = FALSE) |> drop_bom()

gifts <- c("Candy", "Flowers", "Jewelry", "GreetingCards", "EveningOut",
           "Clothing", "GiftCards")
nice  <- c(Candy = "Candy", Flowers = "Flowers", Jewelry = "Jewellery",
           GreetingCards = "Greeting cards", EveningOut = "An evening out",
           Clothing = "Clothing", GiftCards = "Gift cards")
gpal  <- c(Candy = "#E5989B", Flowers = "#B5179E", Jewelry = "#7209B7",
           `Greeting cards` = "#F4A261", `An evening out` = "#E63946",
           Clothing = "#4CC9F0", `Gift cards` = "#43AA8B")
names(gpal)[1:3] <- c("Candy", "Flowers", "Jewellery")

# ---- Plot 1: where the Valentine's dollar goes -------------------------------
p1_dat <- spending |>
  select(Year, all_of(gifts)) |>
  pivot_longer(-Year, names_to = "gift", values_to = "usd") |>
  mutate(gift = factor(nice[gift], names(gpal)))

p1 <- ggplot(p1_dat, aes(Year, usd, fill = gift)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = gpal, name = NULL) +
  scale_x_continuous(breaks = seq(2010, 2022, 3), expand = c(0, 0)) +
  scale_y_continuous(labels = label_dollar(), expand = expansion(c(0, 0.04))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The anatomy of a Valentine's budget",
    subtitle = "Average planned spend per person, by category",
    x = NULL, y = "Planned spend per person", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: fewer people, spending more -------------------------------------
p2_dat <- spending |>
  select(Year, PercentCelebrating, PerPerson) |>
  pivot_longer(-Year) |>
  mutate(name = factor(name, c("PercentCelebrating", "PerPerson"),
                       c("Share of adults celebrating (%)",
                         "Average spend per person (US$)")))

p2 <- ggplot(p2_dat, aes(Year, value, colour = name)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.2) +
  facet_wrap(~name, scales = "free_y", ncol = 1) +
  scale_colour_manual(values = c("#B5179E", "#43AA8B"), guide = "none") +
  scale_x_continuous(breaks = seq(2010, 2022, 2)) +
  labs(
    title    = "Fewer celebrants, deeper pockets",
    subtitle = "US National Retail Federation survey, 2010-2022",
    x = NULL, y = NULL, caption = src
  )

ggsave("plot2.png", p2, width = 8.6, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: who buys what ----------------------------------------------------
p3_dat <- by_age |>
  select(Age, all_of(gifts)) |>
  pivot_longer(-Age, names_to = "gift", values_to = "pct") |>
  mutate(gift = fct_reorder(nice[gift], pct, mean),
         Age  = factor(Age, by_age$Age))

p3 <- ggplot(p3_dat, aes(Age, gift, fill = pct)) +
  geom_tile(colour = "white", linewidth = 0.9) +
  geom_text(aes(label = pct, colour = pct > 45), size = 3.4, show.legend = FALSE) +
  scale_fill_gradientn(colours = c("#FFF1F3", "#E5989B", "#B5179E", "#3A0CA3"),
                       guide = cbar("Share planning to buy it (%)")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey25")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Romance by age band",
    subtitle = "Percentage of each age group planning to buy each gift",
    x = "Age group", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 8.8, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: the gender gap in gifts -----------------------------------------
p4_dat <- by_gender |>
  select(Gender, all_of(gifts)) |>
  pivot_longer(-Gender, names_to = "gift", values_to = "pct") |>
  pivot_wider(names_from = Gender, values_from = pct) |>
  mutate(gift = nice[gift], gap = Men - Women,
         gift = fct_reorder(gift, gap))

p4 <- ggplot(p4_dat, aes(y = gift)) +
  geom_vline(xintercept = 0, colour = "grey35", linewidth = 0.4) +
  geom_col(aes(x = gap, fill = gap > 0), width = 0.62) +
  scale_fill_manual(values = c(`TRUE` = "#3A86FF", `FALSE` = "#B5179E"), name = NULL,
                    labels = c(`TRUE` = "Men more likely", `FALSE` = "Women more likely")) +
  scale_x_continuous(labels = function(x) paste0(x, " pts")) +
  labs(
    title    = "Men buy flowers, women buy cards",
    subtitle = "Difference in the share of men and women planning each gift",
    x = "Men minus women, percentage points", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.6, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 5: each gift's age curve -------------------------------------------
p5 <- p3_dat |>
  mutate(age_i = as.integer(Age)) |>
  ggplot(aes(age_i, pct, colour = gift)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.9) +
  facet_wrap(~fct_reorder(gift, -pct, mean), nrow = 2) +
  scale_colour_manual(values = gpal, guide = "none") +
  scale_x_continuous(breaks = seq_along(by_age$Age), labels = by_age$Age) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(
    title    = "Not every gift ages the same way",
    subtitle = "Share of each age group planning to buy the gift: cards hold up, jewellery does not",
    x = NULL, y = "Share planning to buy (%)", caption = src
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.75)))

ggsave("plot5.png", p5, width = 10, height = 6, dpi = 300, bg = "white")
