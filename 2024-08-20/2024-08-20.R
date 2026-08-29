# TidyTuesday 2024-08-20 -- English Monarchs and their Marriages
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-08-20
# 83 royal marriages from Aethelwulf to the present, ages as recorded.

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

src <- "Source: TidyTuesday 2024-08-20 - English monarchs' marriages (Ian Visits)"
crown <- "#7A5195"; rose <- "#BC5090"; gold <- "#FFA600"; ink <- "#003F5C"

raw <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-20/english_monarchs_marriages_df.csv",
  show_col_types = FALSE
)

# "-", "?" and bracketed uncertainty all mean "not recorded".
num <- function(x) suppressWarnings(as.numeric(str_extract(str_remove_all(x, "[\\(\\)\\?]"),
                                                           "\\d+")))
mar <- raw |>
  mutate(king   = str_squish(str_replace_all(king_name, "\n", " ")),
         consort= str_squish(str_replace_all(consort_name, "\n", " ")),
         k_age  = num(king_age),
         c_age  = num(consort_age),
         year   = num(year_of_marriage),
         gap    = k_age - c_age)

# ---- Plot 1: a thousand years of royal weddings ------------------------------
p1_dat <- mar |> filter(!is.na(year), !is.na(k_age) | !is.na(c_age)) |>
  select(year, king, consort, k_age, c_age) |>
  pivot_longer(c(k_age, c_age), names_to = "who", values_to = "age") |>
  filter(!is.na(age)) |>
  mutate(who = factor(who, c("k_age", "c_age"), c("Monarch", "Consort")))

p1 <- ggplot(p1_dat, aes(year, age, colour = who)) +
  geom_line(aes(group = interaction(year, king)), colour = "grey85",
            linewidth = 0.5) +
  geom_point(size = 2.2, alpha = 0.9) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 1) +
  scale_colour_manual(values = c(Monarch = ink, Consort = rose), name = NULL) +
  scale_x_continuous(breaks = seq(800, 2000, 200)) +
  labs(
    title    = "Ages at the altar, 850 to today",
    subtitle = "Recorded age of the monarch and the consort at each marriage",
    x = "Year of marriage", y = "Age (years)", caption = src
  )

ggsave("plot1.png", p1, width = 9.4, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 2: the age gap ------------------------------------------------------
p2_dat <- mar |> filter(!is.na(gap), !is.na(year))
p2_lab <- bind_rows(slice_max(p2_dat, gap, n = 5, with_ties = FALSE),
                    slice_min(p2_dat, gap, n = 5, with_ties = FALSE))

p2 <- ggplot(p2_dat, aes(year, gap)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "22") +
  geom_segment(aes(xend = year, yend = 0, colour = gap), linewidth = 0.8) +
  geom_point(aes(colour = gap), size = 2.8) +
  geom_text_repel(data = p2_lab, aes(label = paste0(king, " & ", consort)),
                  size = 2.8, colour = "grey20", bg.color = "white", bg.r = 0.12,
                  box.padding = 0.5, force = 7, seed = 5, max.overlaps = Inf,
                  segment.colour = "grey65") +
  scale_colour_gradient2(low = rose, mid = "grey80", high = ink, midpoint = 0,
                         guide = cbar("Monarch's age minus consort's")) +
  scale_x_continuous(breaks = seq(800, 2000, 200)) +
  labs(
    title    = "How much older was the monarch?",
    subtitle = "Monarch's age minus consort's age at marriage",
    x = "Year of marriage", y = "Age difference (years)", caption = src
  )

ggsave("plot2.png", p2, width = 9.6, height = 6, dpi = 300, bg = "white")

# ---- Plot 3: monarch against consort -----------------------------------------
p3_dat <- mar |> filter(!is.na(k_age), !is.na(c_age))
p3_lab <- p3_dat |>
  mutate(gap = k_age - c_age) |>
  filter(rank(-gap,   ties.method = "first") <= 4 |
         rank( gap,   ties.method = "first") <= 3 |
         rank(-k_age, ties.method = "first") <= 3 |
         rank( c_age, ties.method = "first") <= 3)

p3 <- ggplot(p3_dat, aes(c_age, k_age)) +
  geom_abline(slope = 1, colour = "grey75", linetype = "22") +
  geom_point(aes(colour = year), size = 3, alpha = 0.9) +
  geom_text_repel(data = p3_lab, aes(label = king), size = 3, colour = "grey20",
                  bg.color = "white", bg.r = 0.14, box.padding = 0.6, force = 12,
                  seed = 6, max.overlaps = Inf, min.segment.length = 0.1,
                  segment.colour = "grey70") +
  scale_colour_viridis_c(option = "magma", direction = -1, end = 0.9,
                         guide = cbar("Year of marriage")) +
  coord_equal() +
  labs(
    title    = "Almost every point sits above the line",
    subtitle = "Monarch's age against consort's age; the dashed line is equal ages.\nOnly the extreme pairings are named",
    x = "Consort's age", y = "Monarch's age", caption = src
  )

ggsave("plot3.png", p3, width = 8.8, height = 8, dpi = 300, bg = "white")

# ---- Plot 4: the much-married ------------------------------------------------
p4_dat <- mar |>
  count(king, sort = TRUE) |>
  filter(n >= 2) |>
  mutate(king = fct_reorder(king, n))

p4 <- ggplot(p4_dat, aes(n, king, fill = n)) +
  geom_col(width = 0.7) +
  scale_fill_gradientn(colours = c("#C9B3D9", crown, "#3D1A52"), guide = "none") +
  scale_x_continuous(breaks = 1:6, expand = expansion(c(0, 0.05))) +
  labs(
    title    = "Monarchs who married more than once",
    subtitle = "Recorded marriages per monarch",
    x = "Marriages recorded", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 8.4, height = 5.4, dpi = 300, bg = "white")

# ---- Plot 5: what the record does not say ------------------------------------
p5_dat <- tibble(
  field = c("Monarch's age", "Consort's age", "Year of marriage", "Consort named"),
  known = c(sum(!is.na(mar$k_age)), sum(!is.na(mar$c_age)),
            sum(!is.na(mar$year)), sum(mar$consort != "–")),
  total = nrow(mar)
) |>
  mutate(missing = total - known) |>
  pivot_longer(c(known, missing), names_to = "state", values_to = "n") |>
  mutate(state = factor(state, c("known", "missing"),
                        c("Recorded", "Not recorded")),
         field = fct_reorder(field, n * (state == "Recorded"), sum))

p5 <- ggplot(p5_dat, aes(n, field, fill = state)) +
  geom_col(width = 0.66) +
  geom_text(aes(label = n), position = position_stack(vjust = 0.5),
            colour = "white", size = 3.4, fontface = "bold") +
  scale_fill_manual(values = c(Recorded = ink, `Not recorded` = "grey72"),
                    name = NULL) +
  scale_x_continuous(expand = c(0, 0)) +
  labs(
    title    = "What history forgot to write down",
    subtitle = "Of 83 recorded royal marriages, how many have each detail",
    x = "Marriages", y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot5.png", p5, width = 8.8, height = 4.4, dpi = 300, bg = "white")
