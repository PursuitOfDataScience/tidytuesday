# TidyTuesday 2024-03-19 -- Mutant Moneyball
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-03-19
# What the comic-book appearances of 26 X-Men are worth, by decade and by market.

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

src <- "Source: TidyTuesday 2024-03-19 - Mutant Moneyball (Anderson Evans)"
xblue <- "#1F4E79"; xgold <- "#F0A202"; xred <- "#C1121F"; xslate <- "#5B6C7A"

mm <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-03-19/mutant_moneyball.csv",
  show_col_types = FALSE
) |>
  mutate(member = str_to_title(str_replace_all(Member, "(?<=[a-z])(?=[A-Z])", " ")))

dpal <- c(`1960s` = "#1F4E79", `1970s` = "#3E8FB0", `1980s` = "#F0A202", `1990s` = "#C1121F")

# ---- Plot 1: the value of a mutant --------------------------------------------
p1_dat <- mm |>
  select(member, TotalValue60s_heritage:TotalValue90s_heritage) |>
  pivot_longer(-member, names_to = "decade", values_to = "usd") |>
  mutate(decade = paste0("19", str_extract(decade, "\\d0"), "s")) |>
  mutate(total = sum(usd), .by = member) |>
  mutate(member = fct_reorder(member, total))

p1 <- ggplot(p1_dat, aes(usd, member, fill = decade)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = dpal, name = NULL) +
  scale_x_continuous(labels = label_dollar(scale_cut = cut_short_scale()),
                     expand = expansion(c(0, 0.05))) +
  labs(
    title    = "What each X-Man's back catalogue is worth",
    subtitle = "Combined Heritage-auction value of every issue the character appeared in",
    x = "Total value of appearances", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 2: two markets, two worlds -----------------------------------------
p2_dat <- mm |>
  select(member, heritage = TotalValue_heritage, ebay = TotalValue_ebay) |>
  filter(heritage > 0, ebay > 0) |>
  mutate(ratio = heritage / ebay, member = fct_reorder(member, heritage))

p2 <- ggplot(p2_dat, aes(y = member)) +
  geom_segment(aes(x = ebay, xend = heritage, yend = member), colour = "grey82",
               linewidth = 1.1) +
  geom_point(aes(x = ebay, colour = "eBay sales"), size = 3) +
  geom_point(aes(x = heritage, colour = "Heritage auctions"), size = 3) +
  scale_colour_manual(values = c(`eBay sales` = xgold, `Heritage auctions` = xblue),
                      name = NULL) +
  scale_x_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  labs(
    title    = "The same comics, valued two ways",
    subtitle = "Total value of a character's appearances, log scale",
    x = "Value of all appearances", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9, height = 7, dpi = 300, bg = "white")

# ---- Plot 3: appearances against value ---------------------------------------
p3_lab <- mm |>
  filter(TotalValue_heritage > 0) |>
  slice_max(TotalValue_heritage, n = 7, with_ties = FALSE) |>
  bind_rows(mm |> slice_max(TotalIssues, n = 4, with_ties = FALSE)) |>
  distinct(member, .keep_all = TRUE)

p3 <- mm |>
  filter(TotalValue_heritage > 0) |>
  ggplot(aes(TotalIssues, TotalValue_heritage)) +
  geom_point(aes(size = TotalIssues60s), colour = xblue, alpha = 0.8) +
  geom_text_repel(data = p3_lab, aes(label = member), size = 3.2, colour = "grey20",
                  bg.color = "white", bg.r = 0.12, box.padding = 0.6, force = 5,
                  max.overlaps = Inf, seed = 4, segment.colour = "grey65") +
  scale_size_area(max_size = 9, name = "Appearances in the 1960s") +
  scale_y_log10(labels = label_dollar(scale_cut = cut_short_scale())) +
  labs(
    title    = "Being on the page early beats being on it often",
    subtitle = "Total Heritage value against number of issues appeared in; log value axis",
    x = "Issues appeared in", y = "Total value of appearances", caption = src
  )

ggsave("plot3.png", p3, width = 9.2, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 4: who was on the roster, decade by decade -------------------------
p4_dat <- mm |>
  select(member, ends_with("_Appearance_Percent")) |>
  pivot_longer(-member, names_to = "decade", values_to = "pct") |>
  mutate(pct = parse_number(pct) / 100,
         decade = paste0("19", str_extract(decade, "^\\d0"), "s")) |>
  mutate(tot = sum(pct), .by = member) |>
  mutate(member = fct_reorder(member, tot))

p4 <- ggplot(p4_dat, aes(decade, member, fill = pct)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  scale_fill_viridis_c(option = "inferno", direction = -1, labels = percent,
                       guide = cbar("Share of the decade's issues appeared in")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Who actually turned up",
    subtitle = "Share of that decade's X-Men issues in which the character appears",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none")

ggsave("plot4.png", p4, width = 8.4, height = 7, dpi = 300, bg = "white")

# ---- Plot 5: price per issue collapses over time ------------------------------
p5_dat <- mm |>
  select(member, PPI60s_heritage, PPI70s_heritage, PPI80s_heritage, PPI90s_heritage) |>
  pivot_longer(-member, names_to = "decade", values_to = "ppi") |>
  mutate(ppi = parse_number(ppi),
         decade = paste0("19", str_extract(decade, "\\d0"), "s")) |>
  filter(ppi > 0)

p5 <- ggplot(p5_dat, aes(decade, ppi, colour = decade)) +
  geom_line(aes(group = member), colour = "grey85", linewidth = 0.5) +
  geom_point(size = 3, alpha = 0.85) +
  scale_colour_manual(values = dpal, guide = "none") +
  scale_y_log10(labels = label_dollar()) +
  labs(
    title    = "The value collapses decade by decade",
    subtitle = "Heritage price per issue by decade of publication; grey lines join one character",
    x = NULL, y = "Price per issue", caption = src
  ) +
  theme_tt(grid = "y")

ggsave("plot5.png", p5, width = 8.6, height = 5.8, dpi = 300, bg = "white")
