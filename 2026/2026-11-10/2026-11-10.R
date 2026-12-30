# TidyTuesday 2026-11-10: Fictional Character Power Rankings
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-11-10
# 547 characters from 21 franchises, the 1,813 citations behind their ranks and 307 recorded deaths.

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

src  <- "Source: TidyTuesday 2026-11-10, Cited Feats"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-10/"

night <- "#14161C"
red   <- "#C8372F"
blue  <- "#2F5FA8"

ranks  <- read_csv(paste0(base, "fiction_rankings.csv"), show_col_types = FALSE)
deaths <- read_csv(paste0(base, "fiction_deaths.csv"), show_col_types = FALSE)
cites  <- read_csv(paste0(base, "fiction_citations.csv"), show_col_types = FALSE)
worlds <- distinct(ranks, franchise_slug, franchise)

# ---- Plot 1: a graveyard with a few empty plots ----------------------------------------------------
big <- deaths |> count(franchise_slug) |> filter(n >= 20) |> pull(franchise_slug)
plots <- deaths |>
  left_join(worlds, by = "franchise_slug") |>
  mutate(yard = if_else(franchise_slug %in% big, franchise, "Eleven others")) |>
  mutate(size = n() - 1000 * (first(yard) == "Eleven others"), .by = yard) |>
  arrange(desc(size), yard, desc(undone)) |>
  mutate(yard = fct_inorder(yard)) |>
  mutate(k = row_number() - 1, col = k %% 25, line = k %/% 25, .by = yard)
depth <- plots |> summarise(lines = max(line) + 1, n = n(), back = sum(undone), .by = yard) |>
  mutate(top = -(cumsum(lag(lines, default = 0)) * 1.28 + (row_number() - 1) * 0.42))
plots <- left_join(plots, depth, by = "yard") |> mutate(y0 = top - line * 1.28, id = row_number())
half   <- seq(0, pi, length.out = 24)
stone  <- tibble(dx = c(0.33 * cos(half), -0.33, 0.33), dy = c(0.55 + 0.33 * sin(half), 0, 0))
hem    <- seq(-0.33, 0.33, length.out = 40)
ghost  <- tibble(dx = c(0.33 * cos(half), hem), dy = c(0.6 + 0.35 * sin(half), 0.12 + 0.07 * cos(hem / 0.66 * 2 * pi * 3)))
carve  <- function(d, shape) cross_join(d, shape) |> mutate(px = col + dx, py = y0 + dy)
key    <- tibble(col = c(0, 7), y0 = 1.75, id = c(-1, -2))

p1 <- ggplot() +
  geom_segment(data = distinct(plots, yard, y0), aes(x = -0.55, xend = 24.55, y = y0 - 0.03, yend = y0 - 0.03), colour = "#2F4A3B", linewidth = 1.6) +
  geom_polygon(data = carve(filter(plots, !undone), stone), aes(px, py, group = id), fill = "#5D6473") +
  geom_polygon(data = carve(filter(plots, undone), ghost), aes(px, py, group = id), fill = "#F4F0DC") +
  geom_point(data = cross_join(filter(plots, undone), tibble(e = c(-0.11, 0.11))), aes(col + e, y0 + 0.62), size = 0.75, colour = night) +
  geom_polygon(data = carve(key[1, ], stone), aes(px, py, group = id), fill = "#5D6473") +
  geom_polygon(data = carve(key[2, ], ghost), aes(px, py, group = id), fill = "#F4F0DC") +
  annotate("point", x = 7 + c(-0.11, 0.11), y = 1.75 + 0.62, size = 0.75, colour = night) +
  annotate("text", x = c(0.6, 7.6), y = 2.2, label = c("Stayed dead", "Came back"), hjust = 0, colour = "grey85", size = 3.7) +
  geom_text(data = depth, aes(x = -1, y = top + 0.76, label = yard), hjust = 1, colour = "white", fontface = "bold", size = 3.9) +
  geom_text(data = depth, aes(x = -1, y = top + 0.12, label = paste(back, "of", n, "undone")), hjust = 1, colour = "grey65", size = 3.1) +
  coord_equal(xlim = c(-7.4, 24.8), clip = "off") +
  labs(
    title    = paste0("In fiction, one death in ", round(nrow(deaths) / sum(deaths$undone)), " does not stick"),
    subtitle = paste0(nrow(deaths), " recorded deaths across ", n_distinct(deaths$franchise_slug), " franchises. Marvel brings back one in four, Westeros almost no one."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 11, height = 9.3, dpi = 300, bg = night)

# ---- Plot 2: kills that went against the ranking ----------------------------------------------------
place <- ranks |> filter(!is.na(rank)) |> select(franchise_slug, entry_id, rank)
duels <- deaths |>
  filter(!is.na(victim_id)) |>
  inner_join(place, by = c("franchise_slug", "killer_id" = "entry_id")) |>
  inner_join(place, by = c("franchise_slug", "victim_id" = "entry_id"), suffix = c("_k", "_v")) |>
  mutate(id = row_number(), upset = rank_k > rank_v, jump = abs(rank_k - rank_v))
arcs <- duels |> cross_join(tibble(t = seq(0, pi, length.out = 80))) |>
  mutate(x = (rank_k + rank_v) / 2 + (rank_k - rank_v) / 2 * cos(t), y = if_else(upset, -1.5, 1) * jump / 2 * sin(t))
fall <- duels |> filter(upset, jump >= 4, !undone) |>
  mutate(x = (rank_k + rank_v) / 2, y = -1.5 * jump / 2, tag = paste0(killer, " kills ", str_remove(victim, " and his entire army")))
fall <- fall |> summarise(tag = paste(tag, collapse = "\n"), .by = c(x, y, jump))
rise <- duels |> filter(!upset, victim %in% c("Hwang Dongsuk", "Naobito Zenin"), !undone) |>
  mutate(x = (rank_k + rank_v) / 2, y = jump / 2, tag = paste0(killer, " kills ", victim))

p2 <- ggplot(arcs, aes(x, y)) +
  geom_path(aes(group = id, colour = upset, linewidth = upset, alpha = undone)) +
  annotate("segment", x = 0.4, xend = 36, y = 0, yend = 0, colour = "grey25", linewidth = 0.5) +
  annotate("text", x = c(1, 5, 10, 15, 20, 25, 30, 35), y = 0, label = c(1, 5, 10, 15, 20, 25, 30, 35), size = 3.4, colour = "grey15",
           fontface = "bold", vjust = 0.5) |> (\(l) list(annotate("point", x = c(1, 5, 10, 15, 20, 25, 30, 35), y = 0, size = 7, colour = "white"), l))() +
  geom_text_repel(data = fall, aes(label = tag), size = 3.4, colour = "grey12", hjust = 0, nudge_x = 18.5 - fall$x, direction = "y",
                  segment.colour = "grey60", segment.size = 0.3, min.segment.length = 0, box.padding = 0.25, lineheight = 0.95, seed = 2) +
  geom_text_repel(data = rise, aes(label = tag), size = 3.2, colour = "grey30", nudge_y = 1.2, bg.color = "white", bg.r = 0.2, segment.colour = NA, seed = 2) +
  annotate("text", x = 35.6, y = 15.6, label = "The stronger one won", hjust = 1, size = 4.1, fontface = "bold", colour = blue) +
  annotate("text", x = 35.6, y = -11.6, label = "The weaker one won", hjust = 1, size = 4.1, fontface = "bold", colour = red) +
  scale_colour_manual(values = c(`TRUE` = red, `FALSE` = blue), guide = "none") +
  scale_linewidth_manual(values = c(`TRUE` = 0.85, `FALSE` = 0.45), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 0.22, `FALSE` = 0.75), guide = "none") +
  scale_x_continuous(breaks = NULL) +
  coord_cartesian(xlim = c(0, 36.4), ylim = c(-12.4, 18.4), expand = FALSE) +
  labs(
    title    = paste0("Underdogs made ", sum(duels$upset), " of these ", nrow(duels), " kills"),
    subtitle = "Each arc runs from the killer's rank to the victim's, with 1 the strongest in the franchise.\nFaded arcs are deaths that were later undone.",
    x = "Power rank within the franchise", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot2.png", p2, width = 11, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 3: who killed whom in Westeros --------------------------------------------------------------
kills <- deaths |>
  filter(franchise_slug == "westeros") |>
  mutate(victim = recode(victim, "Five Lannister guardsmen, dead or dying" = "Five Lannister guards", "House Reyne of Castamere" = "House Reyne")) |>
  select(killer, victim, undone) |>
  mutate(armed = victim %in% killer) |> arrange(desc(armed)) |> select(-armed)

# follow each killer to the victims, and on to the victims of those victims
hunt <- function(who, path = who, depth = 0, seen = character(), undone = FALSE) {
  prey <- if (who %in% seen) kills[0, ] else filter(kills, killer == who)
  bind_rows(tibble(name = who, path = path, depth = depth, undone = undone, last = nrow(prey) == 0),
            pmap(prey, \(killer, victim, undone) hunt(victim, paste0(path, "/", victim), depth + 1, c(seen, who), undone)) |> list_rbind())
}
trees <- map(setdiff(kills$killer, kills$victim), hunt) |> list_rbind(names_to = "tree") |>
  mutate(leaves = sum(last), deep = max(depth), .by = tree) |>
  arrange(desc(deep), desc(leaves), tree)
trees <- trees |>
  mutate(side = if_else(deep > 1, 0, 1)) |>
  mutate(row = cumsum(last) + 0.75 * (match(tree, unique(tree)) - 1), .by = side) |>
  mutate(row = if_else(last, row, NA), up = str_remove(path, "/[^/]+$"))
for (d in max(trees$depth):0) {
  mid <- trees |> filter(depth == d + 1) |> summarise(m = mean(row), .by = c(tree, up))
  trees <- trees |> left_join(mid, by = c("tree", "path" = "up")) |> mutate(row = if_else(is.na(row) & depth == d, m, row)) |> select(-m)
}
trees <- trees |> mutate(x = depth + side * 5.15,
                         role = case_when(name %in% kills$killer & name %in% kills$victim ~ "Killed, then was killed",
                                          name %in% kills$killer ~ "Killed", .default = "Was killed"))
links <- trees |> filter(depth > 0) |>
  inner_join(select(trees, tree, path, x0 = x, y0 = row), by = c("tree", "up" = "path")) |>
  mutate(id = row_number()) |>
  cross_join(tibble(t = seq(0, 1, length.out = 30))) |>
  mutate(lx = x0 + (x - x0) * t, ly = y0 + (row - y0) * (3 * t^2 - 2 * t^3))
both <- trees |> filter(role == "Killed, then was killed") |> distinct(name) |> nrow()

p3 <- ggplot(trees, aes(x, row)) +
  geom_path(data = links, aes(lx, ly, group = id, linetype = undone), colour = "grey62", linewidth = 0.5) +
  geom_point(aes(colour = role), size = 3) +
  geom_text(data = filter(trees, last), aes(x = x + 0.07, label = name), hjust = 0, size = 3.5, colour = "grey25") +
  geom_text(data = filter(trees, depth == 0), aes(x = x - 0.08, label = name), hjust = 1, size = 3.7, colour = "grey10", fontface = "bold") +
  geom_text_repel(data = filter(trees, depth > 0, !last), aes(label = name), size = 3.6, colour = "grey10", fontface = "bold", nudge_y = 0.62,
                  force = 0, segment.colour = NA, bg.color = "white", bg.r = 0.2) +
  scale_colour_manual(values = c("Killed" = "#D99B1C", "Killed, then was killed" = red, "Was killed" = "grey68"), name = NULL) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "22"), guide = "none") +
  scale_x_continuous(limits = c(-1.3, 7.35), expand = c(0, 0)) +
  scale_y_reverse(expand = expansion(add = 0.7)) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = paste0("In Westeros, ", c("five", "six", "seven", "eight", "nine")[both - 4], " killers met a killer of their own"),
    subtitle = paste0(nrow(kills), " deaths at the hands of a ranked character, read from killer to victim. Dashed where the death was undone."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 12.5, height = 10, dpi = 300, bg = "white")

# ---- Plot 4: what each medium can prove ---------------------------------------------------------------
kinds <- c(episode = "TV episodes", film = "Films", comic = "Comics", game = "Games", novel = "Novels", reference = "Rulebooks\nand guides")
tiles <- cites |>
  mutate(kind = factor(kinds[type], kinds), proof = if_else(confidence == "shown", "Shown on page or screen", "Only stated")) |>
  arrange(kind, desc(proof)) |>
  mutate(k = row_number() - 1, x = k %/% 7, y = k %% 7, .by = kind)
grade <- tiles |> summarise(share = mean(proof == "Shown on page or screen"), n = n(), end = max(x), .by = kind)
g <- deframe(select(grade, kind, share))

p4 <- ggplot(tiles, aes(x, y)) +
  geom_tile(aes(fill = proof), width = 0.82, height = 0.82) +
  geom_text(data = grade, aes(x = end + 2, y = 3, label = paste0(percent(share, 1), " shown\n", comma(n), " citations")), hjust = 0, size = 3.5,
            colour = "grey25", lineheight = 0.95) +
  facet_grid(rows = vars(kind), switch = "y") +
  scale_fill_manual(values = c("Shown on page or screen" = blue, "Only stated" = "#E3B66B"), breaks = c("Shown on page or screen", "Only stated"), name = NULL) +
  coord_equal(xlim = c(-0.6, 140), expand = FALSE, clip = "off") +
  labs(
    title    = "Screens show, novels tell, rulebooks only claim",
    subtitle = paste0("One square per citation. ", percent(g[["TV episodes"]], 1), " of feats cited from television are seen to happen, against ",
                      percent(g[["Novels"]], 1), " in novels\nand none in a rulebook."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), strip.text.y.left = element_text(angle = 0, hjust = 1), panel.spacing.y = unit(1.1, "lines"))

ggsave("plot4.png", p4, width = 11, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 5: which franchises bring receipts ------------------------------------------------------------
shelf <- c(comic = "Comics", game = "Games", episode = "Film and TV", film = "Film and TV", novel = "Books", reference = "Books")
main  <- cites |> mutate(medium = shelf[type]) |> count(franchise_slug, medium) |> slice_max(n, n = 1, by = franchise_slug, with_ties = FALSE)
paper <- ranks |>
  summarise(shown = sum(shown) / sum(citations), each = sum(citations) / n(), n = n(), .by = c(franchise_slug, franchise)) |>
  left_join(select(main, -n), by = "franchise_slug")
topper <- slice_max(paper, each, n = 1)

p5 <- ggplot(paper, aes(shown, each)) +
  geom_vline(xintercept = 0.5, colour = "grey45", linetype = "22", linewidth = 0.4) +
  annotate("text", x = c(0.488, 0.512), y = 11.6, label = c("mostly stated", "mostly shown"), hjust = c(1, 0), size = 3.5, colour = "grey40", fontface = "italic") +
  geom_point(aes(colour = medium, size = n)) +
  geom_text_repel(aes(label = franchise), size = 3.5, colour = "grey12", bg.color = "white", bg.r = 0.18, box.padding = 0.42, seed = 3,
                  point.padding = 0.35, min.segment.length = 0.7, segment.colour = "grey60", segment.size = 0.3, max.overlaps = Inf) +
  scale_colour_manual(values = c(Comics = "#D99B1C", Books = "#B5342A", Games = "#2F5FA8", "Film and TV" = "#3E9C78"), name = NULL,
                      breaks = c("Books", "Comics", "Games", "Film and TV")) +
  scale_size_area(max_size = 8, guide = "none") +
  scale_x_continuous(labels = label_percent(), limits = c(0, 1), expand = expansion(mult = 0.02)) +
  scale_y_log10(breaks = c(1, 2, 3, 5, 10), limits = c(0.98, 12)) +
  guides(colour = guide_legend(override.aes = list(size = 4))) +
  labs(
    title    = paste0(topper$franchise, " keeps the thickest file on its fighters"),
    subtitle = paste0("Citations per character against the share that are seen to happen. Coloured by the most cited medium.\n",
                      topper$franchise, " averages ", number(topper$each, 0.1), " citations a character. The median franchise has ", number(median(paper$each), 0.1), "."),
    x = "Citations that show the feat", y = "Citations per character", caption = src
  ) +
  theme_tt()

ggsave("plot5.png", p5, width = 10.4, height = 8, dpi = 300, bg = "white")
