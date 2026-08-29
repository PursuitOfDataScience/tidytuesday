# TidyTuesday 2025-02-25 -- Racial and Ethnic Disparities in Reproductive Medicine
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-02-25
# A systematic review: 318 articles and 6,804 model estimates.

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

src  <- "Source: TidyTuesday 2025-02-25 - systematic review of reproductive-medicine disparities"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-02-25/"
plum <- "#5F0F40"; teal <- "#0F4C5C"; amber <- "#E36414"; sage <- "#588157"

art <- read_csv(paste0(base, "article_dat.csv"), show_col_types = FALSE)
mod <- read_csv(paste0(base, "model_dat.csv"),   show_col_types = FALSE)

# ---- Plot 1: a literature that grew -------------------------------------------
p1 <- art |>
  count(year, jabbrv) |>
  mutate(jabbrv = fct_reorder(jabbrv, n, sum)) |>
  ggplot(aes(year, n, fill = jabbrv)) +
  geom_col(width = 0.82) +
  scale_fill_viridis_d(option = "mako", direction = -1, end = 0.92, name = NULL) +
  scale_x_continuous(breaks = 2010:2023) +
  scale_y_continuous(expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(
    title    = "Papers published per year",
    subtitle = "Articles in the review, by journal",
    x = NULL, y = "Articles", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 2: what the studies are about ---------------------------------------
topics <- c(cancer_ovarian = "Ovarian cancer", cancer_uterine = "Uterine cancer",
            cancer_cervical = "Cervical cancer", cancer_vulvar = "Vulvar cancer",
            other_gyn_onc = "Other gynaecologic oncology", endo = "Endometriosis",
            fibroids = "Fibroids", other_gyn_surg = "Other gynaecologic surgery",
            fert = "Fertility", matmorbmort = "Maternal morbidity and mortality",
            other_preg = "Other pregnancy", phys_div = "Physician diversity",
            covid = "COVID-19", other = "Other")

p2_dat <- art |>
  select(pmid, all_of(names(topics))) |>
  pivot_longer(-pmid, names_to = "topic", values_to = "flag") |>
  filter(flag == 1) |>
  count(topic) |>
  mutate(topic = fct_reorder(topics[topic], n))

p2 <- ggplot(p2_dat, aes(n, topic, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#E6C6D5", plum, "#2C0620"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What the literature studies",
    subtitle = "Articles tagged with each clinical topic; papers can carry several",
    x = "Articles", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: the study designs -------------------------------------------------
p3 <- art |>
  filter(!is.na(study_type)) |>
  mutate(study_type = str_to_sentence(study_type)) |>
  count(study_type, name = "n") |>
  mutate(study_type = fct_reorder(study_type, n)) |>
  ggplot(aes(n, study_type)) +
  geom_segment(aes(x = 0, xend = n, yend = study_type), colour = "grey85",
               linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.8) +
  scale_colour_gradientn(colours = c("#BFD3C1", sage, "#22402A"), guide = "none") +
  scale_x_continuous(expand = expansion(c(0, 0.07))) +
  labs(
    title    = "How the studies were designed",
    subtitle = "Articles by reported study type",
    x = "Articles", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 8.6, height = 4.8, dpi = 300, bg = "white")

# ---- Plot 4: which comparisons are reported -----------------------------------
p4_dat <- mod |>
  filter(!is.na(compare), !is.na(ref)) |>
  mutate(cmp = str_to_title(str_squish(compare)),
         rf  = str_to_title(str_squish(ref))) |>
  count(cmp, rf) |>
  mutate(ctot = sum(n), .by = cmp) |>
  mutate(rtot = sum(n), .by = rf) |>
  filter(cmp %in% head(unique(cmp[order(-ctot)]), 12),
         rf  %in% head(unique(rf[order(-rtot)]), 8)) |>
  mutate(cmp = fct_reorder(cmp, ctot), rf = fct_reorder(rf, -rtot))

p4 <- ggplot(p4_dat, aes(rf, cmp, fill = n)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = n, colour = n > 700), size = 3, show.legend = FALSE) +
  scale_fill_viridis_c(option = "rocket", direction = -1, trans = "log10",
                       guide = cbar("Model estimates")) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20")) +
  scale_x_discrete(expand = c(0, 0), labels = function(x) str_wrap(x, 12)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Who is compared with whom",
    subtitle = "Model estimates by comparison group and reference group",
    x = "Reference group", y = "Comparison group", caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 9.6, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: the effect sizes reported ----------------------------------------
p5_dat <- mod |>
  filter(measure %in% c("OR", "RR", "HR"), !is.na(point), point > 0.05, point < 20,
         !is.na(compare)) |>
  mutate(cmp = str_to_title(str_squish(compare))) |>
  add_count(cmp) |>
  filter(n >= 100) |>
  mutate(cmp = fct_reorder(cmp, point, median))

p5 <- ggplot(p5_dat, aes(point, cmp, fill = measure)) +
  geom_vline(xintercept = 1, colour = "grey55", linetype = "22") +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30", position = position_dodge(width = 0.7)) +
  scale_fill_manual(values = c(OR = plum, RR = teal, HR = amber), name = NULL) +
  scale_x_log10(breaks = c(0.1, 0.25, 0.5, 1, 2, 4, 10)) +
  labs(
    title    = "Reported effect sizes by comparison group",
    subtitle = "Odds, risk and hazard ratios on a log scale; 1 means no difference",
    x = "Reported ratio", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.4, height = 6, dpi = 300, bg = "white")
