# TidyTuesday 2024-10-08 -- National Park Species
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-10-08
# 61,119 species records from the 15 most-visited US national parks.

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

src <- "Source: TidyTuesday 2024-10-08 - NPSpecies, US National Park Service"
pine <- "#2D6A4F"; rock <- "#8D6A4F"; sky <- "#3E7CB1"; bloom <- "#C1436A"

nps <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-10-08/most_visited_nps_species_data.csv",
  show_col_types = FALSE
) |>
  mutate(park = str_remove(ParkName, " National Park.*$"))

# ---- Plot 1: how many species each park records ------------------------------
p1_dat <- nps |>
  count(park, CategoryName) |>
  mutate(total = sum(n), .by = park) |>
  mutate(cat = fct_lump_n(CategoryName, 8, w = n, other_level = "Other groups", ties.method = "first"),
         park = fct_reorder(park, total)) |>
  summarise(n = sum(n), .by = c(park, cat))

p1 <- ggplot(p1_dat, aes(n, park, fill = cat)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.92, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 3)) +
  labs(
    title    = "Species recorded in the fifteen busiest national parks",
    subtitle = "Records by taxonomic group",
    x = "Species records", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: native, non-native, unknown --------------------------------------
p2 <- nps |>
  filter(!is.na(Nativeness)) |>
  count(park, Nativeness) |>
  mutate(share = n / sum(n), .by = park) |>
  mutate(park = fct_reorder(park, share * (Nativeness == "Non-native"), sum),
         Nativeness = factor(Nativeness, c("Native", "Unknown", "Non-native"))) |>
  ggplot(aes(share, park, fill = Nativeness)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c(Native = pine, Unknown = "grey72",
                               `Non-native` = bloom), name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  labs(
    title    = "How much of each park's list is not native",
    subtitle = "Share of records by nativeness, where recorded",
    x = "Share of records", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot2.png", p2, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: abundance, group by group ----------------------------------------
p3_dat <- nps |>
  filter(!is.na(Abundance), Abundance != "Unknown") |>
  mutate(cat = fct_lump_n(CategoryName, 10, other_level = "Other groups", ties.method = "first"),
         Abundance = factor(Abundance, c("Abundant", "Common", "Occasional",
                                         "Uncommon", "Rare"))) |>
  count(cat, Abundance) |>
  mutate(share = n / sum(n), total = sum(n), .by = cat) |>
  mutate(cat = fct_reorder(cat, total))

p3 <- ggplot(p3_dat, aes(share, cat, fill = Abundance)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "viridis", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "How common is a recorded species?",
    subtitle = "Abundance class by taxonomic group, excluding unknowns",
    x = "Share of records with an abundance class", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 4: evidence behind a record -----------------------------------------
p4_dat <- nps |>
  filter(Observations > 0 | Vouchers > 0) |>
  mutate(cat = fct_lump_n(CategoryName, 8, other_level = "Other groups", ties.method = "first"))

p4 <- ggplot(p4_dat, aes(Observations + 1, Vouchers + 1)) +
  geom_hex(bins = 40) +
  geom_abline(slope = 1, colour = "grey45", linetype = "22") +
  scale_fill_viridis_c(option = "mako", direction = -1, trans = "log10",
                       labels = comma, guide = cbar("Records per cell")) +
  scale_x_log10(labels = comma) +
  scale_y_log10(labels = comma) +
  labs(
    title    = "Seen in the field, or held in a collection?",
    subtitle = "Observations against museum vouchers per record; both axes log(x+1)",
    x = "Observations", y = "Vouchers", caption = src
  )

ggsave("plot4.png", p4, width = 9, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: the biggest families ----------------------------------------------
p5_dat <- nps |>
  filter(!is.na(Family)) |>
  count(Family, CategoryName) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(Family = fct_reorder(Family, n))

p5 <- ggplot(p5_dat, aes(n, Family, fill = CategoryName)) +
  geom_col(width = 0.72) +
  scale_fill_viridis_d(option = "turbo", end = 0.9, name = NULL) +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "The families that fill the species lists",
    subtitle = "Records per taxonomic family across all fifteen parks",
    x = "Records", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 6.6, dpi = 300, bg = "white")
