# TidyTuesday 2026-01-27 -- Brazilian Company Registrations
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-01-27
# 141,332 newly registered Brazilian companies with legal form and capital.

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

src  <- "Source: TidyTuesday 2026-01-27 - Brazilian national register of legal entities"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-01-27/"
jade <- "#009B3A"; gold <- "#FFDF00"; navy <- "#002776"; clay <- "#A4243B"
spal <- c(`micro-enterprise` = jade, `small-enterprise` = navy,
          other = "#8A8D91", `not-informed` = "grey72")

co <- read_csv(paste0(base, "companies.csv"), show_col_types = FALSE) |>
  mutate(company_size = factor(company_size, names(spal)))

# ---- Plot 1: how much capital a new company starts with -----------------------------
p1 <- ggplot(co, aes(capital_stock, fill = company_size)) +
  geom_histogram(bins = 44, colour = "white", linewidth = 0.12) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_log10(labels = label_number(prefix = "R$", scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "Capital stock of newly registered companies",
    subtitle = "Declared capital on a log scale",
    x = "Capital stock", y = "Companies", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot1.png", p1, width = 9.4, height = 5.2, dpi = 300, bg = "white")

# ---- Plot 2: the legal forms ----------------------------------------------------------
p2_dat <- co |>
  count(legal_nature, company_size) |>
  mutate(total = sum(n), .by = legal_nature) |>
  filter(legal_nature %in% head(unique(legal_nature[order(-total)]), 14)) |>
  mutate(legal_nature = fct_reorder(str_trunc(legal_nature, 42), total))

p2 <- ggplot(p2_dat, aes(n, legal_nature, fill = company_size)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The legal forms Brazilians choose",
    subtitle = "Registrations per legal nature, log scale",
    x = "Companies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.6, height = 5.8, dpi = 300, bg = "white")

# ---- Plot 3: who signs for the company --------------------------------------------------
p3_dat <- co |>
  count(owner_qualification, company_size) |>
  mutate(total = sum(n), .by = owner_qualification) |>
  mutate(owner_qualification = fct_reorder(str_trunc(owner_qualification, 40),
                                           total))

p3 <- ggplot(p3_dat, aes(n, owner_qualification, fill = company_size)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = spal, name = NULL) +
  scale_x_log10(labels = comma, expand = expansion(c(0.02, 0.05))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title    = "The role of the registered owner",
    subtitle = "Registrations by owner qualification, log scale",
    x = "Companies", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.6, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 4: capital by legal form ---------------------------------------------------
p4_dat <- co |>
  add_count(legal_nature) |>
  filter(n >= 400) |>
  mutate(legal_nature = fct_reorder(str_trunc(legal_nature, 34), capital_stock,
                                    median))

p4 <- ggplot(p4_dat, aes(capital_stock, legal_nature, fill = legal_nature)) +
  geom_boxplot(width = 0.62, outlier.shape = NA, alpha = 0.6, linewidth = 0.35,
               colour = "grey30") +
  scale_fill_viridis_d(option = "viridis", direction = -1, end = 0.9,
                       guide = "none") +
  scale_x_log10(labels = label_number(prefix = "R$", scale_cut = cut_short_scale())) +
  labs(
    title    = "Capital by legal form",
    subtitle = "Legal forms with at least 400 registrations, log scale",
    x = "Capital stock", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 9.4, height = 5.6, dpi = 300, bg = "white")

# ---- Plot 5: the words in a company name ------------------------------------------------
stop_words <- c("ltda", "de", "da", "do", "e", "s", "a", "em", "sa", "eireli",
                "me", "epp", "dos", "das", "para", "com", "por", "no", "na")

p5_dat <- co |>
  slice_sample(n = 40000) |>
  transmute(word = str_split(str_to_lower(company_name), "[^a-zçãõáéíóúâêô]+")) |>
  unnest(word) |>
  filter(nchar(word) > 2, !word %in% stop_words) |>
  count(word, sort = TRUE) |>
  slice_head(n = 24) |>
  mutate(word = fct_reorder(word, n))

p5 <- ggplot(p5_dat, aes(n, word, fill = n)) +
  geom_col(width = 0.72) +
  scale_fill_gradientn(colours = c("#CBE8D3", jade, "#00381A"), guide = "none") +
  scale_x_continuous(labels = comma, expand = expansion(c(0, 0.06))) +
  labs(
    title    = "The words in a Brazilian company name",
    subtitle = "Most frequent words in a random sample of 40,000 registrations",
    x = "Times used", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 8.6, height = 6.8, dpi = 300, bg = "white")
