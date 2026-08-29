# TidyTuesday 2025-06-17 -- API Specs from APIs.guru
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-06-17
# 2,529 public API specifications catalogued by APIs.guru.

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

src  <- "Source: TidyTuesday 2025-06-17 - APIs.guru OpenAPI directory"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-06-17/"
wire <- "#264653"; jade <- "#2A9D8F"; amber <- "#E9C46A"; coral <- "#E76F51"

apis    <- read_csv(paste0(base, "apisguru_apis.csv"),   show_col_types = FALSE)
info    <- read_csv(paste0(base, "api_info.csv"),        show_col_types = FALSE)
cats    <- read_csv(paste0(base, "api_categories.csv"),  show_col_types = FALSE)
origins <- read_csv(paste0(base, "api_origins.csv"),     show_col_types = FALSE)

apis <- apis |> mutate(added_d = as_date(added), updated_d = as_date(updated))

# ---- Plot 1: the directory fills up ---------------------------------------------
p1_dat <- apis |>
  count(added_d, name = "added") |>
  arrange(added_d) |>
  mutate(n = cumsum(added))

p1 <- ggplot(p1_dat, aes(added_d, n)) +
  geom_area(fill = jade, alpha = 0.16) +
  geom_step(colour = jade, linewidth = 1.1) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "APIs.guru, one specification at a time",
    subtitle = "Cumulative APIs added to the directory",
    x = NULL, y = "APIs in the directory", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.2, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: what the APIs are for ----------------------------------------------
p2_dat <- cats |>
  count(apisguru_category) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(apisguru_category = fct_reorder(
    str_replace_all(apisguru_category, "_", " "), n))

p2 <- ggplot(p2_dat, aes(n, apisguru_category, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#BFE3DE", jade, "#124F49"), guide = "none") +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.06))) +
  labs(
    title    = "What public APIs do",
    subtitle = "APIs per APIs.guru category, log scale",
    x = "APIs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 3: who publishes them ---------------------------------------------------
p3_dat <- info |>
  count(provider_name) |>
  slice_max(n, n = 20, with_ties = FALSE) |>
  mutate(provider_name = fct_reorder(provider_name, n))

p3 <- ggplot(p3_dat, aes(n, provider_name)) +
  geom_segment(aes(x = 0, xend = n, yend = provider_name), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.6) +
  scale_colour_gradientn(colours = c("#F6DCC8", coral, "#8C2F17"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.07))) +
  labs(
    title    = "The providers behind the directory",
    subtitle = "APIs per provider domain",
    x = "APIs", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 4: which spec version -----------------------------------------------------
p4_dat <- apis |>
  mutate(year = year(added_d),
         family = case_when(str_starts(openapi_ver, "2") ~ "Swagger 2.0",
                            str_starts(openapi_ver, "3.0") ~ "OpenAPI 3.0",
                            str_starts(openapi_ver, "3.1") ~ "OpenAPI 3.1",
                            TRUE ~ "Other")) |>
  count(year, family) |>
  mutate(share = n / sum(n), .by = year)

p4 <- ggplot(p4_dat, aes(year, share, fill = family)) +
  geom_area(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c(`Swagger 2.0` = wire, `OpenAPI 3.0` = jade,
                               `OpenAPI 3.1` = amber, Other = "grey72"),
                    name = NULL) +
  scale_x_continuous(breaks = seq(2015, 2024, 2), expand = c(0, 0)) +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Swagger gives way to OpenAPI",
    subtitle = "Spec version of the APIs added each year",
    x = NULL, y = "Share of APIs added", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: how stale is a spec ------------------------------------------------
p5_dat <- apis |>
  mutate(age = as.numeric(updated_d - added_d) / 365.25) |>
  filter(age >= 0) |>
  left_join(distinct(cats, name, .keep_all = TRUE), by = "name") |>
  filter(!is.na(apisguru_category)) |>
  add_count(apisguru_category) |>
  filter(n >= 40) |>
  mutate(apisguru_category = fct_reorder(
    str_replace_all(apisguru_category, "_", " "), age, median))

p5 <- ggplot(p5_dat, aes(age, apisguru_category, fill = apisguru_category)) +
  geom_boxplot(width = 0.58, outlier.shape = NA, alpha = 0.55, linewidth = 0.4,
               colour = "grey30") +
  geom_jitter(height = 0.14, size = 1.1, alpha = 0.35, colour = "grey25") +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.9, guide = "none") +
  labs(
    title    = "Years between a spec being added and last updated",
    subtitle = "Categories with at least 40 APIs",
    x = "Years", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9, height = 6, dpi = 300, bg = "white")
