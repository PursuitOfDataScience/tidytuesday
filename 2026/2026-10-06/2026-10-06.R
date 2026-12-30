# TidyTuesday 2026-10-06: Is It Really Avocado Oil?
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-10-06
# UC Davis laboratory tests of 22 bottled avocado oils and 74 lots of packaged food.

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

src  <- "Source: TidyTuesday 2026-10-06, UC Davis Department of Food Science and Technology"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-10-06/"

skin  <- "#34491F"
flesh <- "#BFD05A"
rot   <- "#9A8B74"
good  <- "#1F6F43"
bad   <- "#D9762B"
olive <- "#5B57B5"

bottles <- read_csv(paste0(base, "avocado_oil_bottles.csv"), show_col_types = FALSE)
foods   <- read_csv(paste0(base, "avocado_oil_processed_foods.csv"), show_col_types = FALSE)

# ---- Plot 1: cut open every product -------------------------------------------------------
pear  <- function(grow = 0) {   # the hull around a big circle and a small one
  t <- seq(0, 2 * pi, length.out = 200)
  p <- tibble(px = c((0.68 + grow) * cos(t), (0.33 + grow) * cos(t)),
              py = c(-0.32 + (0.68 + grow) * sin(t), 0.67 + (0.33 + grow) * sin(t)))
  p[chull(p$px, p$py), ]
}
oval  <- function(s = 1) { t <- seq(0, 2 * pi, length.out = 80); tibble(px = s * 0.56 * cos(t), py = s * 0.74 * sin(t)) }
disc  <- function(r, y0) { t <- seq(0, 2 * pi, length.out = 60); tibble(px = r * cos(t), py = y0 + r * sin(t)) }

rows <- tribble(
  ~oil_type, ~category,        ~row, ~per,
  "avocado", "chips",          0,    7,
  "avocado", "mayonnaise",     2,    7,
  "avocado", "salad_dressing", 3,    7,
  "olive",   "chips",          4.15, 5,
  "olive",   "mayonnaise",     4.15, 2,
  "olive",   "salad_dressing", 4.15, 3
)
halves <- foods |>
  inner_join(rows, by = c("oil_type", "category")) |>
  mutate(passes = sum(authentic), .by = product_id) |>
  arrange(oil_type, category, desc(passes), product_id, lot) |>
  mutate(slot = as.integer(fct_inorder(factor(product_id))) - 1, .by = c(oil_type, category)) |>
  mutate(start = case_when(oil_type == "olive" & category == "mayonnaise" ~ 5,
                           oil_type == "olive" & category == "salad_dressing" ~ 7, TRUE ~ 0),
         line = row + slot %/% per,
         cx = if_else(oil_type == "avocado", (slot %% per) * 3.5, (start + slot) * 2.55 - 0.3) +
              (lot - 1) * if_else(oil_type == "avocado", 1.5, 1.2),
         cy = -line * 2.55)

shape <- function(d, f, tag) d |> mutate(poly = list(f)) |> unnest(poly) |> mutate(tag = tag)
avo <- filter(halves, oil_type == "avocado"); olv <- filter(halves, oil_type == "olive")
labs1 <- tribble(
  ~x, ~y, ~lab,
  -1.35, -1.27, "Chips", -1.35, -2 * 2.55, "Mayonnaise", -1.35, -3 * 2.55, "Salad\ndressing",
  -1.35, -4.15 * 2.55, "Olive oil,\nfor comparison"
)

p1 <- ggplot() +
  geom_polygon(data = shape(avo, pear(), "skin"), aes(cx + px, cy + py, group = sample_number), fill = skin) +
  geom_polygon(data = shape(avo, pear(-0.075), "flesh"),
               aes(cx + px, cy + py, group = sample_number, fill = authentic)) +
  geom_polygon(data = shape(filter(avo, lot == 1), disc(0.31, -0.34), "pit"),
               aes(cx + px, cy + py, group = sample_number), fill = "#6B4226") +
  geom_polygon(data = shape(filter(avo, lot == 2), disc(0.31, -0.34), "hollow"),
               aes(cx + px, cy + py, group = sample_number), fill = "white", alpha = 0.35) +
  geom_polygon(data = shape(olv, oval(1), "olive"), aes(cx + px, cy + py, group = sample_number, fill = authentic)) +
  geom_polygon(data = shape(olv, disc(0.16, 0.3), "pimento"), aes(cx + px, cy + py, group = sample_number),
               fill = "#C8402F") +
  geom_text(data = labs1, aes(x, y, label = lab), hjust = 1, size = 3.8, fontface = "bold", colour = "grey20",
            lineheight = 0.95) +
  scale_fill_manual(values = c(`TRUE` = flesh, `FALSE` = rot), breaks = c(TRUE, FALSE), name = NULL,
                    labels = c("Matches the oil on the label", "Does not match")) +
  scale_x_continuous(expand = expansion(add = c(4.6, 0.9))) +
  coord_equal() +
  labs(
    title    = "Twenty-seven avocado oil products, and two that hold up",
    subtitle = paste0("Each pair is one product and each half a separately bought lot.\n",
                      sum(!avo$authentic), " of ", nrow(avo), " avocado oil lots failed the test, against ",
                      sum(!olv$authentic), " of ", nrow(olv), " for olive oil."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 10.4, height = 6.8, dpi = 300, bg = "white")

# ---- Plot 2: the markers that give it away -------------------------------------------------------
codex <- tribble(
  ~marker,                  ~name,                  ~lo,  ~hi,
  "c16_1_palmitoleic_pct",  "Palmitoleic acid",     4.0,  17.1,
  "c18_0_stearic_pct",      "Stearic acid",         0.1,  1.3,
  "c16_0_palmitic_pct",     "Palmitic acid",        11.0, 26.0,
  "c18_1_oleic_pct",        "Oleic acid",           42.0, 75.0,
  "c18_2_linoleic_pct",     "Linoleic acid",        7.8,  19.0,
  "campesterol_pct",        "Campesterol",          4.0,  8.3,
  "stigmasterol_pct",       "Stigmasterol",         0.3,  2.0,
  "clerosterol_pct",        "Clerosterol",          1.0,  2.5,
  "beta_sitosterol_pct",    "Beta-sitosterol",      79.0, 93.4,
  "delta7_avenasterol_pct", "Delta-7-avenasterol",  0,    1.5
)
strip <- foods |>
  filter(oil_type == "avocado") |>
  select(sample_number, authentic, all_of(codex$marker)) |>
  pivot_longer(all_of(codex$marker), names_to = "marker") |>
  inner_join(codex, by = "marker") |>
  mutate(pos = (value - lo) / (hi - lo), out = pos < 0 | pos > 1)
fail_rate <- strip |> filter(!authentic) |> summarise(out = mean(out), .by = c(name, lo, hi)) |>
  arrange(out) |>
  mutate(axis = paste0(name, "\n", lo, " to ", hi, "%"))
strip <- strip |> mutate(name = factor(name, fail_rate$name))

p2 <- ggplot(strip, aes(pmin(pos, 5.4), as.integer(name))) +
  annotate("rect", xmin = 0, xmax = 1, ymin = 0.45, ymax = 10.55, fill = "#E6EFCF") +
  annotate("text", x = 0.5, y = 10.8, label = "allowed range", size = 3.4, colour = "grey30") +
  geom_point(aes(colour = authentic), size = 2, alpha = 0.7,
             position = position_jitter(width = 0, height = 0.2, seed = 2)) +
  geom_text(data = fail_rate, aes(x = 6.05, y = seq_along(name), label = percent(out, 1)), size = 3.6, colour = "grey25") +
  annotate("text", x = 6.05, y = 10.95, label = "failing lots\nout of range", size = 3.2, colour = "grey30", lineheight = 0.95) +
  scale_colour_manual(values = c(`TRUE` = good, `FALSE` = bad), breaks = c(TRUE, FALSE), name = NULL,
                      labels = c("Lot consistent with avocado oil", "Lot that failed")) +
  scale_y_continuous(breaks = 1:10, labels = fail_rate$axis, expand = expansion(add = c(0.3, 0.7))) +
  scale_x_continuous(breaks = NULL, limits = c(min(strip$pos) - 0.1, 6.5), expand = c(0.01, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Eight of ten markers expose the swap",
    subtitle = paste0("54 lots of food sold as avocado oil, against the Codex range for each marker. Every range is drawn\n",
                      "at the same width. Oleic acid, the main fatty acid, looks normal in nearly all of them."),
    x = "Position relative to the allowed range", y = NULL, caption = paste0(src, ". Readings beyond 5.4 range widths are drawn at the edge.")
  ) +
  theme_tt(grid = "y")

ggsave("plot2.png", p2, width = 9.8, height = 7.8, dpi = 300, bg = "white")

# ---- Plot 3: all 96 samples in one chemical space -----------------------------------------------------
fats <- c("c16_0_palmitic_pct", "c16_1_palmitoleic_pct", "c18_0_stearic_pct", "c18_1_oleic_pct", "c18_2_linoleic_pct",
          "c18_3_linolenic_pct", "campesterol_pct", "stigmasterol_pct", "clerosterol_pct", "beta_sitosterol_pct",
          "delta5_avenasterol_pct", "delta7_avenasterol_pct")
grp <- c("Real avocado oil", "Sold as avocado oil", "Olive oil")
all <- bind_rows(
  bottles |> transmute(what = "Bottle", group = if_else(purity_result == "pure", grp[1], grp[2]), across(all_of(fats))),
  foods |> transmute(what = "Food", group = case_when(oil_type == "olive" ~ grp[3], authentic ~ grp[1], TRUE ~ grp[2]),
                     across(all_of(fats)))
) |>
  mutate(across(all_of(fats), \(x) replace_na(x, 0)), group = factor(group, grp))
pc   <- prcomp(all[fats], scale. = TRUE)
sdev <- pc$sdev^2 / sum(pc$sdev^2)
all  <- bind_cols(all, as_tibble(pc$x[, 1:2]))
arrows <- as_tibble(pc$rotation[, 1:2], rownames = "marker") |>
  mutate(len = sqrt(PC1^2 + PC2^2), name = str_remove(marker, "_pct$") |> str_remove("^c\\d+_\\d_") |>
           str_replace_all("_", "-") |> str_to_sentence() |> str_replace("Delta(\\d)", "Delta-\\1")) |>
  slice_max(len, n = 9)

p3 <- ggplot(all, aes(PC1, PC2)) +
  geom_segment(data = arrows, aes(0, 0, xend = PC1 * 7, yend = PC2 * 7), colour = "grey60", linewidth = 0.4,
               arrow = arrow(length = unit(5, "pt"))) +
  geom_point(aes(colour = group, shape = what), size = 2.8, alpha = 0.8, stroke = 0.9) +
  geom_text_repel(data = arrows, aes(PC1 * 7.9, PC2 * 7.9, label = name), size = 3.1, colour = "grey35",
                  bg.color = "white", bg.r = 0.15, segment.colour = NA, box.padding = 0.12, seed = 2, max.overlaps = Inf) +
  scale_colour_manual(values = setNames(c(good, bad, olive), grp), name = NULL) +
  scale_shape_manual(values = c(Bottle = 1, Food = 16), name = NULL) +
  labs(
    title    = "The impostors keep their own company",
    subtitle = "Principal components of 12 fatty acids and sterols in 96 samples, with what pulls each way",
    x = paste0("First component (", percent(sdev[1], 1), " of variance)"),
    y = paste0("Second component (", percent(sdev[2], 1), ")"), caption = src
  )

ggsave("plot3.png", p3, width = 9.4, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 4: does a dearer bottle help? ------------------------------------------------------------------
state <- c("Pure and fresh", "Pure but rancid", "Not what the label says")
shelf <- bottles |>
  mutate(state = case_when(purity_result != "pure" ~ state[3], oxidized ~ state[2], TRUE ~ state[1]) |> factor(state))
cheap <- filter(shelf, state == "Pure and fresh")

p4 <- ggplot(shelf, aes(cost_per_fl_oz, c16_1_palmitoleic_pct)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 4, ymax = Inf, fill = "#EEF4DE") +
  annotate("text", x = 2.42, y = 4.2, label = "consistent with avocado oil", hjust = 1, vjust = 0, size = 3.3, colour = "grey35") +
  geom_point(aes(fill = state), shape = 21, size = 4.6, colour = "white", stroke = 0.8) +
  geom_text_repel(aes(label = sample_code), size = 3, colour = "grey30", box.padding = 0.35, segment.colour = "grey60",
                  segment.size = 0.25, seed = 3, max.overlaps = Inf) +
  scale_fill_manual(values = setNames(c("#2F7A2B", "#B7A23A", bad), state), name = NULL) +
  scale_x_continuous(labels = label_dollar(accuracy = 0.1), breaks = seq(0.2, 2.4, 0.4)) +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, 9)) +
  labs(
    title    = "Only two of 22 bottles were both pure and fresh",
    subtitle = paste0("Every bottle above 80 cents an ounce held real avocado oil, though rancid.\nThe two good ones cost ",
                      paste(dollar(sort(cheap$cost_per_fl_oz)), collapse = " and "), " an ounce."),
    x = "Price per fluid ounce", y = "Palmitoleic acid, share of fatty acids",
    caption = paste0(src, ". EV: extra virgin, R: refined, U: grade not stated.")
  )

ggsave("plot4.png", p4, width = 9.6, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: bottles filled with what is in them -----------------------------------------------------------
layer_lv <- c("Oleic", "Linoleic", "Palmitic", "Palmitoleic", "Everything else")
half_w <- function(y) case_when(y < 0.68 ~ 0.36, y < 0.82 ~ 0.36 - (y - 0.68) / 0.14 * 0.24, TRUE ~ 0.12)
yy   <- seq(0, 1, length.out = 1000); cumv <- cumsum(half_w(yy)) / sum(half_w(yy))
glass <- bottles |>
  transmute(sample_code, purity_result, Oleic = c18_1_oleic_pct, Linoleic = c18_2_linoleic_pct, Palmitic = c16_0_palmitic_pct,
            Palmitoleic = c16_1_palmitoleic_pct, "Everything else" = 100 - Oleic - Linoleic - Palmitic - Palmitoleic) |>
  arrange(factor(purity_result, c("pure", "suspected", "adulterated")), desc(Oleic)) |>
  mutate(slot = row_number() - 1, cx = slot %% 11 * 0.98, cy = -(slot %/% 11) * 1.6) |>
  pivot_longer(all_of(layer_lv), names_to = "layer") |>
  mutate(layer = factor(layer, layer_lv)) |>
  arrange(slot, layer) |>
  mutate(top = approx(cumv, yy, pmin(1, cumsum(value) / sum(value)), rule = 2)$y,
         bottom = lag(top, default = 0), .by = sample_code)
liquid <- glass |>
  mutate(poly = map2(bottom, top, \(a, b) { y <- seq(a, b, length.out = 60); tibble(px = c(-half_w(y), rev(half_w(y))), py = c(y, rev(y))) })) |>
  unnest(poly)
outline <- distinct(glass, sample_code, cx, cy) |>
  cross_join(tibble(px = c(-0.36, -0.36, -0.12, -0.12, 0.12, 0.12, 0.36, 0.36), py = c(0, 0.68, 0.82, 1.03, 1.03, 0.82, 0.68, 0)))
capt <- distinct(glass, sample_code, purity_result, cx, cy)

p5 <- ggplot(liquid) +
  geom_polygon(aes(cx + px, cy + py, group = interaction(sample_code, layer), fill = layer), colour = "white", linewidth = 0.3) +
  geom_polygon(data = outline, aes(cx + px, cy + py, group = sample_code), fill = NA, colour = "grey25", linewidth = 0.6) +
  geom_rect(data = capt, aes(xmin = cx - 0.14, xmax = cx + 0.14, ymin = cy + 1.03, ymax = cy + 1.1), fill = "grey25") +
  geom_text(data = capt, aes(cx, cy - 0.09, label = sample_code), size = 3.4, fontface = "bold", colour = "grey15") +
  geom_text(data = capt, aes(cx, cy - 0.24, label = purity_result), size = 3, colour = "grey40") +
  scale_fill_manual(values = setNames(c("#D9A62B", "#B8472C", "#2C6CA8", "#8FB63A", "grey75"), layer_lv), name = NULL) +
  coord_equal(clip = "off") +
  labs(
    title    = "Three of these bottles are soybean oil",
    subtitle = "Each bottle is filled by its fatty acids. Linoleic acid takes over in the three adulterated bottles.",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 10.4, height = 5.5, dpi = 300, bg = "white")
