# TidyTuesday 2025-02-11 -- CDC Datasets
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-02-11
# 1,257 CDC datasets archived by archive.org in early 2025, plus federal code lists.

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

src  <- "Source: TidyTuesday 2025-02-11 - archive.org CDC datasets backup"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-02-11/"
teal <- "#00695C"; rust <- "#B04A2A"; slate <- "#37474F"; sun <- "#E8A33D"

cdc <- read_csv(paste0(base, "cdc_datasets.csv"), show_col_types = FALSE)
fpi <- read_csv(paste0(base, "fpi_codes.csv"),    show_col_types = FALSE)
omb <- read_csv(paste0(base, "omb_codes.csv"),    show_col_types = FALSE)

# ---- Plot 1: what the archive holds -------------------------------------------
p1_dat <- cdc |>
  count(category) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(category = fct_reorder(str_trunc(category, 42), n))

p1 <- ggplot(p1_dat, aes(n, category, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#B2DFDB", teal, "#00332C"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What the CDC archive contains",
    subtitle = "Datasets per programme category",
    x = "Datasets", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9.2, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 2: who to contact ----------------------------------------------------
p2_dat <- cdc |>
  filter(!is.na(contact_email)) |>
  count(contact_email) |>
  slice_max(n, n = 18, with_ties = FALSE) |>
  mutate(contact_email = fct_reorder(contact_email, n))

p2 <- ggplot(p2_dat, aes(n, contact_email)) +
  geom_segment(aes(x = 0, xend = n, yend = contact_email), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradient(low = "#F0C3AF", high = rust, guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The inboxes behind the data",
    subtitle = "Datasets listing each contact address",
    x = "Datasets", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 3: how the datasets are licensed ------------------------------------
p3_dat <- cdc |>
  mutate(lic = case_when(
    is.na(license) ~ "Not stated",
    str_detect(license, "Public Domain U.S.") ~ "US Government public domain",
    str_detect(license, "^Public Domain") ~ "Public domain",
    str_detect(license, "Attribution") ~ "Open Data Commons Attribution",
    str_detect(license, "Open Database") ~ "Open Data Commons ODbL",
    TRUE ~ "Other wording")) |>
  count(lic, public_access_level) |>
  mutate(total = sum(n), .by = lic) |>
  mutate(lic = fct_reorder(lic, total),
         public_access_level = fct_na_value_to_level(public_access_level,
                                                     "not stated"))

p3 <- ggplot(p3_dat, aes(n, lic, fill = public_access_level)) +
  geom_col(width = 0.7) +
  scale_fill_manual(values = c(public = teal, `public domain` = "#4DB6AC",
                               `non-public` = rust, `restricted public` = sun,
                               `not stated` = "grey75"), name = NULL) +
  scale_x_continuous(expand = expansion(c(0, 0.05))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Licence and access level",
    subtitle = "Datasets by licence wording, split by declared access level",
    x = "Datasets", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 4: how often the data is refreshed ----------------------------------
p4_dat <- cdc |>
  filter(!is.na(update_frequency)) |>
  mutate(freq = str_to_lower(str_squish(update_frequency))) |>
  count(freq) |>
  slice_max(n, n = 16, with_ties = FALSE) |>
  mutate(freq = fct_reorder(str_trunc(freq, 40), n))

p4 <- ggplot(p4_dat, aes(n, freq)) +
  geom_col(aes(fill = n), width = 0.72) +
  geom_text(aes(label = n), hjust = -0.25, size = 3.2, colour = "grey35") +
  scale_fill_gradientn(colours = c("#F6DFC0", sun, "#8A5A0E"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.12))) +
  labs(
    title    = "How often the datasets are updated",
    subtitle = "Stated update frequency, where recorded",
    x = "Datasets", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.8, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the federal programme catalogue ----------------------------------
p5_dat <- fpi |>
  count(agency_name) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  left_join(count(omb, agency_name, name = "bureaus"), by = "agency_name") |>
  mutate(agency_name = fct_reorder(str_trunc(agency_name, 40), n))

p5 <- ggplot(p5_dat, aes(n, agency_name)) +
  geom_segment(aes(x = 0, xend = n, yend = agency_name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(size = bureaus), colour = slate) +
  scale_size_area(max_size = 8, name = "Bureaus in the OMB list") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "Federal programmes per agency",
    subtitle = "Entries in the Federal Program Inventory",
    x = "Programmes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.2, height = 6.6, dpi = 300, bg = "white")
