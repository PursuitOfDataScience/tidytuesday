# TidyTuesday 2026-09-15: The Dead Sea Scrolls
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-09-15
# 809 manuscripts from the caves of the Judaean Desert, with content, language and date.

library(tidyverse)
library(scales)
library(packcircles)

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

src  <- "Source: TidyTuesday 2026-09-15, Leon Levy Dead Sea Scrolls Digital Library (Israel Antiquities Authority)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-15/"

sand  <- "#F3E7D0"
cave  <- "#231B14"
wood  <- "#5B3A1E"
kinds <- c("Bible", "Retold scripture", "Community rules", "Prayer and wisdom", "Other or unidentified")
tint  <- setNames(c("#C9921E", "#27A37E", "#D9482F", "#6C7FF0", "#7D7468"), kinds)

scrolls <- read_csv(paste0(base, "dead_sea_scrolls.csv"), show_col_types = FALSE) |>
  mutate(kind = case_when(
           str_starts(content_category, "Biblical")                   ~ kinds[1],
           content_category == "Parabiblical"                         ~ kinds[2],
           content_category == "Sectarian"                            ~ kinds[3],
           content_category %in% c("Liturgical", "Wisdom Literature") ~ kinds[4],
           TRUE                                                       ~ kinds[5]) |> factor(kinds))

# ---- Plot 1: the caves, filled with what came out of them --------------------------------
# Every manuscript is one tile; tiles are packed into an arched opening from the floor up.
arch_cells <- function(n) {
  for (w in seq(1, 60, by = 0.25)) {
    k <- ceiling(w / 2)
    g <- expand_grid(y = seq(0.5, w, 1), x = if (round(w) %% 2 == 0) seq(-k + 0.5, k - 0.5) else seq(-k, k)) |>
      filter(abs(x) <= w / 2 - 0.2, y <= 0.45 * w + sqrt(pmax(0, (w / 2)^2 - x^2)))
    if (nrow(g) >= n) return(g |> arrange(y, abs(x)) |> slice_head(n = n) |> arrange(y, x) |> mutate(w = w))
  }
}

place <- tribble(
  ~site,             ~cx,  ~cy,
  "Qumran, Cave 4",  14,    0,
  "Qumran, Cave 1",  37,   19.6,
  "Qumran, Cave 2",  49,   19.6,
  "Qumran, Cave 6",  60,   19.6,
  "Qumran, Cave 11", 34.6,  9.3,
  "Qumran, Cave 5",  44,    9.3,
  "Qumran, Cave 7",  53,    9.3,
  "Qumran, Cave 3",  61.4,  9.3,
  "Masada",          32.4,  0,
  "Unknown Cave",    40,    0,
  "Wadi Murabba'at", 48.6,  0,
  "Qumran, Cave 8",  56,    0,
  "Cave of Horror",  62.6,  0
)

tiles <- scrolls |>
  inner_join(place, by = "site") |>
  arrange(site, kind) |>
  mutate(cell = row_number(), .by = site)
tiles <- tiles |>
  left_join(count(scrolls, site, name = "found") |> filter(site %in% place$site) |>
              mutate(cells = map(found, \(n) arch_cells(n) |> mutate(cell = row_number()))) |>
              unnest(cells), by = c("site", "cell"))

openings <- tiles |>
  distinct(site, cx, cy, w, found) |>
  mutate(poly = map(w, \(w) {
    r <- w / 2 + 0.55; h <- 0.45 * w; a <- seq(0, pi, length.out = 80)
    tibble(px = c(r, r * cos(a), -r), py = c(-0.35, h + r * sin(a), -0.35))
  })) |>
  unnest(poly)

p1 <- ggplot(tiles) +
  geom_polygon(data = openings, aes(cx + px, cy + py, group = site), fill = cave) +
  geom_tile(aes(cx + x, cy + y, fill = kind), width = 0.86, height = 0.86) +
  geom_text(data = distinct(tiles, site, cx, cy, found),
            aes(cx, cy - 0.75, label = paste0(str_remove(site, "Qumran, "), "\n", found)),
            size = 3.3, vjust = 1, lineheight = 0.95, colour = "grey15") +
  scale_fill_manual(values = tint, name = NULL) +
  coord_equal(clip = "off") +
  labs(
    title    = "Two thirds of the Dead Sea Scrolls came out of one cave",
    subtitle = "Every tile is a manuscript, stacked in an opening for the site it came from. Numbered caves are at Qumran.",
    x = NULL, y = NULL, caption = paste0(src, "\nCave 9, with a single manuscript, is not drawn.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), plot.background = element_rect(fill = sand, colour = NA),
        panel.background = element_rect(fill = sand, colour = NA))

ggsave("plot1.png", p1, width = 10.4, height = 6.6, dpi = 300, bg = sand)

# ---- Plot 2: the works that were copied most ------------------------------------------------
bible <- c("Genesis", "Exodus", "Leviticus", "Numbers", "Deuteronomy", "Isaiah", "Jeremiah", "Ezekiel",
           "Minor Prophets", "Psalms", "Job", "Daniel", "Ruth", "Lamentations", "Samuel", "Song of Songs")

works <- scrolls |>
  mutate(work = composition |> str_remove("\\?$") |> str_remove("^pap") |>
           str_remove("^paleo") |> str_remove("^LXX"),
         work = str_split(work, "(?<=Genesis|Exodus|Leviticus)-")) |>
  unnest(work) |>
  mutate(work = recode(work, Phylacteries = "Tefillin", "Enoch, Book of Giants" = "Book of Giants",
                       "Hodayot" = "Hodayot (thanksgiving hymns)", "Mezuzah" = "Mezuzot",
                       "Tefillin" = "Tefillin (worn prayer texts)")) |>
  mutate(work = if_else(work == "Tefillin", "Tefillin (worn prayer texts)", work)) |>
  filter(!work %in% c("Unidentified", "Multiple Compositions", "Account", "Narrative", "Prayer")) |>
  count(work) |>
  filter(n >= 7) |>
  mutate(inside = if_else(work %in% bible, "In the Hebrew Bible", "Outside it"),
         work = fct_reorder(work, n))

p2 <- ggplot(works, aes(n, work)) +
  geom_tile(aes(x = n / 2, width = n, fill = inside), height = 0.62) +
  geom_segment(aes(x = 0, xend = 0, y = as.integer(work) - 0.36, yend = as.integer(work) + 0.36),
               colour = wood, linewidth = 2.4, lineend = "round") +
  geom_segment(aes(x = n, xend = n, y = as.integer(work) - 0.36, yend = as.integer(work) + 0.36),
               colour = wood, linewidth = 2.4, lineend = "round") +
  geom_text(aes(label = n), nudge_x = 0.55, hjust = 0, size = 3.5, colour = "grey25") +
  scale_fill_manual(values = c("In the Hebrew Bible" = "#D9A84E", "Outside it" = "#5E97A3"), name = NULL) +
  scale_x_continuous(expand = expansion(c(0.01, 0.06))) +
  labs(
    title    = "What the scribes copied most",
    subtitle = "Works surviving in at least seven manuscripts, each drawn as an unrolled scroll",
    x = "Manuscripts", y = NULL,
    caption  = paste0(src, "\nPapyrus, palaeo-Hebrew and Greek copies are counted with their work.")
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 9.2, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 3: when was each kind of text copied? ------------------------------------------------
# Each manuscript is spread evenly over the years of its script period.
spans <- tribble(
  ~period,             ~from, ~to,
  "Early Hellenistic", -300,  -200,
  "Hellenistic-Roman", -200,    68,
  "Hasmonean",         -150,   -37,
  "Herodian",           -37,    68,
  "Roman",               68,   135
)

yearly <- scrolls |>
  mutate(period = str_remove(period, " \\(period\\)")) |>
  inner_join(spans, by = "period") |>
  count(kind, from, to) |>
  mutate(year = map2(from, to, \(a, b) seq(a, b - 1)), w = n / (to - from)) |>
  unnest(year) |>
  summarise(w = sum(w), .by = c(kind, year)) |>
  arrange(kind, year) |>
  mutate(share = w / sum(w), cum = cumsum(share), .by = kind)

mid <- yearly |> summarise(year = year[which(cum >= 0.5)[1]], .by = kind) |>
  mutate(lab = paste("half copied by", abs(year), if_else(year < 0, "BCE", "CE")))

p3 <- ggplot(yearly, aes(year, share * 10)) +
  geom_area(aes(fill = kind), alpha = 0.95) +
  geom_segment(data = left_join(mid, select(yearly, kind, year, share), by = c("kind", "year")),
               aes(xend = year, y = 0, yend = share * 10), colour = "grey10", linewidth = 0.6) +
  geom_text(data = mid, aes(x = -296, y = 0.055, label = lab), hjust = 0, size = 3.5, colour = "grey25") +
  facet_wrap(~kind, ncol = 1, strip.position = "left") +
  scale_fill_manual(values = tint, guide = "none") +
  scale_x_continuous(breaks = c(-300, -200, -100, 0, 100), expand = c(0, 0),
                     labels = c("300 BCE", "200 BCE", "100 BCE", "1 CE", "100 CE")) +
  scale_y_continuous(breaks = c(0, 0.05), labels = label_percent(1), position = "right",
                     expand = expansion(c(0, 0.08))) +
  labs(
    title    = "The community's own rules were copied last",
    subtitle = "Share of each kind of text copied per decade, spreading every manuscript over its script period",
    x = NULL, y = "Share per decade", caption = src
  ) +
  theme_tt(grid = "y") +
  theme(strip.text.y.left = element_text(angle = 0, hjust = 1), panel.spacing.y = unit(6, "pt"),
        plot.margin = margin(20, 24, 16, 20))

ggsave("plot3.png", p3, width = 9.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 4: which language for which text? -------------------------------------------------------
lang_lv <- c("Hebrew", "Aramaic", "Greek", "Other or unknown")
mosaic <- scrolls |>
  mutate(language = if_else(language %in% lang_lv[1:3], language, lang_lv[4]) |> factor(lang_lv),
         group = fct_recode(content_category, Bible = "Biblical", Bible = "Biblical (Deuterocanonical)",
                            Bible = "Biblical Translation", "Retold scripture" = "Parabiblical",
                            "Community rules" = "Sectarian", "Prayer and wisdom" = "Liturgical",
                            "Prayer and wisdom" = "Wisdom Literature",
                            "Other works" = "Other Non-biblical", "Other works" = "Documentary",
                            Unidentified = "Unidentified")) |>
  count(group, language, .drop = FALSE) |>
  mutate(total = sum(n), share = n / total, .by = group) |>
  mutate(aram = share[language == "Aramaic"], .by = group) |>
  arrange(-aram, group, language) |>
  mutate(ymax = 1 - cumsum(share) + share, ymin = ymax - share, .by = group)
cols <- distinct(mosaic, group, total) |> mutate(xmax = cumsum(total + 9) - 9, xmin = xmax - total)
mosaic <- left_join(mosaic, cols, by = c("group", "total"))

p4 <- ggplot(filter(mosaic, n > 0)) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = language),
            colour = "white", linewidth = 0.7) +
  geom_text(data = filter(mosaic, share > 0.12, total > 40, language != "Other or unknown"),
            aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = percent(share, 1)), colour = "white",
            size = 3.6, fontface = "bold") +
  geom_text(data = cols, aes((xmin + xmax) / 2, 1.025, label = str_wrap(group, 10)), vjust = 0,
            size = 3.5, fontface = "bold", colour = "grey15", lineheight = 0.9) +
  geom_text(data = cols, aes((xmin + xmax) / 2, -0.025, label = total), vjust = 1, size = 3.3, colour = "grey40") +
  scale_fill_manual(values = c(Hebrew = "#2D5DA8", Aramaic = "#D9742B", Greek = "#2A9076",
                               "Other or unknown" = "grey78"), name = NULL) +
  scale_y_continuous(limits = c(-0.05, 1.16), expand = c(0, 0)) +
  scale_x_continuous(expand = c(0.005, 0)) +
  labs(
    title    = "Scripture was copied in Hebrew and retold in Aramaic",
    subtitle = "Width is the number of manuscripts, shown below each column; height is the share in each language",
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())

ggsave("plot4.png", p4, width = 10, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: the archive as a table of fragments ------------------------------------------------------
set.seed(1947)   # the year the first scrolls were found
frags <- scrolls |>
  filter(num_images > 0) |>
  arrange(desc(num_images)) |>
  mutate(id = row_number(), material = if_else(material == "Papyrus", "Papyrus", "Parchment", "Parchment"))
pack <- circleProgressiveLayout(frags$num_images, sizetype = "area")
frags <- bind_cols(frags, pack)

torn <- function(x, y, r) {
  k <- max(9, round(10 + r)); a <- sort(runif(k, 0, 2 * pi))
  rr <- r * runif(k, 0.74, 1.04)
  s <- sum(rr * lead(rr, default = rr[1]) * sin(c(diff(a), 2 * pi - a[k] + a[1]))) / 2
  rr <- rr * min(sqrt(pi * r^2 / s), 1.12) * 0.97
  tibble(px = x + rr * cos(a), py = y + rr * sin(a))
}
shapes <- frags |> mutate(poly = pmap(list(x, y, radius), torn)) |> unnest(poly)
big    <- slice_head(frags, n = 13) |>
  mutate(lab = composition |> str_remove("^pap|^paleo") |> str_replace("Exodus", "Exodus in old Hebrew") |>
           recode("Multiple Compositions" = "Several works", "Paraphrase of Kings" = "Kings, paraphrased"))
top10  <- sum(frags$num_images[1:10]) / sum(frags$num_images)

p5 <- ggplot(shapes) +
  geom_polygon(aes(px, py, group = id, fill = material)) +
  geom_text(data = big, aes(x, y, label = paste0(manuscript_id, "\n", str_wrap(lab, 12)), size = radius),
            colour = "grey8", lineheight = 0.9) +
  scale_size_continuous(range = c(2.3, 3.3), guide = "none") +
  scale_fill_manual(values = c(Parchment = "#C0893A", Papyrus = "#3F9C8A"), name = NULL,
                    labels = c(Parchment = "Parchment and other", Papyrus = "Papyrus")) +
  coord_equal() +
  labs(
    title    = "Ten manuscripts fill a fifth of the archive",
    subtitle = paste0("One fragment per manuscript, sized by its number of photographs. The ten largest hold ",
                      percent(top10, 1), "\nof ", comma(sum(frags$num_images)), " images. Shapes are drawn at random."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot5.png", p5, width = 9.2, height = 10, dpi = 300, bg = "#14161C")
