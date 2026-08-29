# TidyTuesday 2025-04-08 -- Timely and Effective Care by US State
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-04-08
# CMS hospital quality measures for 56 states and territories.

library(tidyverse)
library(scales)
library(maps)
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

src <- "Source: TidyTuesday 2025-04-08 - Centers for Medicare and Medicaid Services"
scrub <- "#2A6F97"; alert <- "#A4243B"; calm <- "#4F772D"; warn <- "#E9A03C"

care <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-08/care_state.csv",
  show_col_types = FALSE
)

# ---- Plot 1: what is measured, and how well covered ---------------------------
p1_dat <- care |>
  summarise(states = sum(!is.na(score)), missing = sum(is.na(score)),
            .by = c(condition, measure_id)) |>
  pivot_longer(c(states, missing), names_to = "kind", values_to = "n") |>
  mutate(kind = factor(kind, c("states", "missing"),
                       c("Score reported", "No score")),
         measure_id = fct_reorder(measure_id, n * (kind == "Score reported"), sum),
         condition = recode(condition,
           "Cataract surgery outcome"            = "Cataract",
           "Colonoscopy care"                    = "Colonoscopy",
           "Electronic Clinical Quality Measure" = "eCQM",
           "Emergency Department"                = "Emergency",
           "Healthcare Personnel Vaccination"    = "Vaccination",
           "Sepsis Care"                         = "Sepsis"))

p1 <- ggplot(p1_dat, aes(n, measure_id, fill = kind)) +
  geom_col(width = 0.7) +
  facet_grid(rows = vars(condition), scales = "free_y", space = "free_y") +
  scale_fill_manual(values = c(`Score reported` = scrub, `No score` = "grey80"),
                    name = NULL) +
  scale_x_continuous(expand = c(0, 0)) +
  labs(
    title    = "Which measures every state reports",
    subtitle = "States and territories with and without a score for each measure",
    x = "States and territories", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(strip.text.y = element_text(angle = 0, hjust = 0, size = rel(0.72)))

ggsave("plot1.png", p1, width = 9.8, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: how long you wait in the emergency department --------------------
ed <- care |>
  filter(measure_id == "OP_18b", !is.na(score)) |>
  mutate(state = fct_reorder(state, score))

p2 <- ggplot(ed, aes(score, state)) +
  geom_segment(aes(x = min(score), xend = score, yend = state), colour = "grey87",
               linewidth = 0.6) +
  geom_point(aes(colour = score), size = 2.8) +
  scale_colour_gradientn(colours = c(calm, warn, alert),
                         guide = cbar("Median minutes in the ED")) +
  scale_x_continuous(labels = label_number(suffix = " min")) +
  labs(
    title    = "Median time spent in the emergency department",
    subtitle = "Before being sent home, by state and territory",
    x = "Median minutes", y = NULL, caption = src
  ) +
  theme_tt(grid = "x") +
  theme(axis.text.y = element_text(size = rel(0.62)))

ggsave("plot2.png", p2, width = 8.6, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 3: the map of the wait ------------------------------------------------
st <- tibble(abb = state.abb, region = str_to_lower(state.name))

p3 <- map_data("state") |>
  left_join(ed |> select(state, score) |> inner_join(st, by = c("state" = "abb")),
            by = "region") |>
  ggplot(aes(long, lat, group = group, fill = score)) +
  geom_polygon(colour = "white", linewidth = 0.25) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  scale_fill_gradientn(colours = c(calm, warn, alert), na.value = "grey93",
                       labels = label_number(suffix = " min"),
                       guide = cbar("Median minutes in the ED")) +
  labs(
    title    = "Where the emergency department is slowest",
    subtitle = "Median time before a patient is sent home",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 9.4, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: waits by triage priority -------------------------------------------
p4_dat <- care |>
  filter(measure_id %in% c("OP_18b_LOW_MIN", "OP_18b_MEDIUM_MIN",
                           "OP_18b_HIGH_MIN", "OP_18b_VERY_HIGH_MIN"),
         !is.na(score)) |>
  mutate(band = factor(measure_id,
    c("OP_18b_LOW_MIN", "OP_18b_MEDIUM_MIN", "OP_18b_HIGH_MIN",
      "OP_18b_VERY_HIGH_MIN"),
    c("Low volume", "Medium volume", "High volume", "Very high volume")))

p4 <- ggplot(p4_dat, aes(band, score, fill = band)) +
  geom_violin(colour = NA, alpha = 0.5, scale = "width") +
  geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white", linewidth = 0.4) +
  geom_jitter(width = 0.1, size = 1.3, alpha = 0.4, colour = "grey25") +
  scale_fill_manual(values = c(calm, "#8CB369", warn, alert), guide = "none") +
  scale_y_continuous(labels = label_number(suffix = " min")) +
  labs(
    title    = "Busier emergency departments make you wait longer",
    subtitle = "Median time in the ED by hospital volume band",
    x = NULL, y = "Median minutes", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot4.png", p4, width = 9, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: two very different measures ----------------------------------------
p5_dat <- care |>
  filter(measure_id %in% c("OP_18b", "SEP_1", "IMM_3", "HCP_COVID_19")) |>
  select(state, measure_id, score) |>
  pivot_wider(names_from = measure_id, values_from = score) |>
  drop_na(OP_18b, SEP_1)
p5_lab <- p5_dat |>
  filter(rank(-OP_18b, ties.method = "first") <= 4 |
         rank( OP_18b, ties.method = "first") <= 4 |
         rank(-SEP_1,  ties.method = "first") <= 4 |
         rank( SEP_1,  ties.method = "first") <= 4)

p5 <- ggplot(p5_dat, aes(OP_18b, SEP_1)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey35", fill = "grey88",
              linewidth = 0.8) +
  geom_point(aes(colour = IMM_3), size = 3.2) +
  geom_text_repel(data = p5_lab, aes(label = state), size = 3.1, colour = "grey20",
                  bg.color = "white", bg.r = 0.14, box.padding = 0.6, force = 12,
                  seed = 3, max.overlaps = Inf, min.segment.length = 0.1,
                  segment.colour = "grey65") +
  scale_colour_viridis_c(option = "viridis", direction = -1,
                         guide = cbar("Healthcare staff flu vaccination (%)")) +
  scale_x_continuous(labels = label_number(suffix = " min")) +
  scale_y_continuous(labels = label_percent(scale = 1)) +
  labs(
    title    = "Waiting time against sepsis-care compliance",
    subtitle = "Each point is a state or territory; only the extremes are named",
    x = "Median minutes in the emergency department",
    y = "Sepsis care bundle completed", caption = src
  )

ggsave("plot5.png", p5, width = 9.4, height = 6.4, dpi = 300, bg = "white")
