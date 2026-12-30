# TidyTuesday 2026-11-03: Grambank, the Grammar of 2,467 Languages
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-11-03
# 195 structural features coded for 2,467 languages: word order, articles, gender, counting and more.

library(tidyverse)
library(scales)
library(ggrepel)
library(uwot)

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

src  <- "Source: TidyTuesday 2026-11-03, Grambank v1 (Max Planck Institute for Evolutionary Anthropology)"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-03/"

night <- "#14161C"
verb  <- c("Verb first" = "#D9482F", "Verb in the middle" = "#6C7FF0", "Verb last" = "#C9921E", "More than one order" = "grey52")

tongues  <- read_csv(paste0(base, "grambank_languages.csv"), show_col_types = FALSE) |>
  rename(lon = longitude, lat = latitude)
features <- read_csv(paste0(base, "grambank_parameters.csv"), show_col_types = FALSE)
coded    <- read_csv(paste0(base, "grambank_values.csv"), show_col_types = FALSE) |> filter(!is.na(value))

# six features have more than two states (such as the order of numeral and noun); the rest are yes or no
yes_no <- coded |> filter(max(value) == 1, .by = parameter_id)

# where the verb sits in a plain transitive sentence
verb_place <- coded |>
  filter(parameter_id %in% c("GB131", "GB132", "GB133")) |>
  select(language_id, parameter_id, value) |>
  pivot_wider(names_from = parameter_id, values_from = value) |>
  drop_na() |>
  mutate(place = case_when(GB131 == 1 & GB132 + GB133 == 0 ~ "Verb first",
                           GB132 == 1 & GB131 + GB133 == 0 ~ "Verb in the middle",
                           GB133 == 1 & GB131 + GB132 == 0 ~ "Verb last",
                           .default = "More than one order") |> factor(names(verb))) |>
  left_join(tongues, by = "language_id")

# ---- Plot 1: where in the world the verb goes ----------------------------------------------------
equal_earth <- function(lon, lat) {
  a <- c(1.340264, -0.081106, 0.000893, 0.003796); t <- asin(sqrt(3) / 2 * sin(lat * pi / 180))
  tibble(X = 2 * sqrt(3) * lon * pi / 180 * cos(t) / (3 * (9 * a[4] * t^8 + 7 * a[3] * t^6 + 3 * a[2] * t^2 + a[1])),
         Y = a[4] * t^9 + a[3] * t^7 + a[2] * t^3 + a[1] * t)
}
# the map is cut in the Atlantic so that the Pacific languages stay together
turn <- function(lon) (lon - 155 + 180) %% 360 - 180
land <- map_data("world") |> filter(region != "Antarctica") |> mutate(lon = turn(long)) |>
  mutate(split = max(lon) - min(lon) > 180, .by = group) |>
  mutate(piece = if_else(split & lon < 0, paste0(group, "w"), paste0(group, "e")))
land <- bind_cols(land, equal_earth(land$lon, land$lat))
dots <- bind_cols(verb_place, equal_earth(turn(verb_place$lon), verb_place$lat)) |> drop_na(X) |>
  arrange(place != "More than one order", place)
known <- c("English", "Irish", "Japanese", "Hindi", "Mandarin Chinese", "Swahili", "Turkish", "Standard Arabic", "Hawaiian",
           "Maori", "Cusco Quechua", "Navajo", "Tamil", "Yucatec Maya", "Russian", "Standard Malay", "Igbo")
tally <- count(verb_place, place) |> deframe()

p1 <- ggplot(dots, aes(X, Y)) +
  geom_polygon(data = land, aes(group = piece), fill = "#2A2E39") +
  geom_point(aes(colour = place), size = 1.35, alpha = 0.85, stroke = 0) +
  geom_text_repel(data = filter(dots, language_name %in% known), aes(label = str_remove(language_name, "Standard | Chinese|Cusco ")),
                  size = 3, colour = "white", bg.color = night, bg.r = 0.18, min.segment.length = 0, segment.colour = "grey75",
                  segment.size = 0.3, box.padding = 0.7, max.overlaps = Inf, seed = 11) +
  scale_colour_manual(values = verb, breaks = names(verb), name = NULL,
                      labels = c('First: "ate cat fish"', 'Middle: "cat ate fish"', 'Last: "cat fish ate"', "More than one order")) +
  coord_equal(ylim = c(-0.95, 1.33), expand = FALSE) +
  guides(colour = guide_legend(override.aes = list(size = 3.6, alpha = 1))) +
  labs(
    title    = paste0("Only one language in ", round(sum(tally) / tally[["Verb first"]]), " starts with the verb"),
    subtitle = paste0("Usual place of the verb in ", comma(sum(tally)), " languages: ", tally[["Verb last"]], " put it last, ",
                      tally[["Verb in the middle"]], " in the middle and ", tally[["Verb first"]], " first."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot1.png", p1, width = 11, height = 6.9, dpi = 300, bg = night)

# ---- Plot 2: languages arranged by grammar alone -------------------------------------------------
wide <- yes_no |> select(language_id, parameter_id, value) |> pivot_wider(names_from = parameter_id, values_from = value)
bits <- as.matrix(wide[, -1]); rownames(bits) <- wide$language_id
bits <- bits[rowMeans(!is.na(bits)) >= 0.6, ]
has  <- replace(bits, is.na(bits), 0); lacks <- replace(1 - bits, is.na(bits), 0); seen <- 1 * !is.na(bits)
same <- (tcrossprod(has) + tcrossprod(lacks)) / tcrossprod(seen)   # share of shared features on which two languages agree

set.seed(3)
spot <- umap(as.dist(1 - same), n_neighbors = 14, min_dist = 0.25, n_threads = 1, n_sgd_threads = 1)
charted <- tibble(language_id = rownames(bits), x = spot[, 1], y = spot[, 2]) |> left_join(tongues, by = "language_id")

twin <- same; diag(twin) <- -1
kin  <- charted$family_name; near <- kin[max.col(twin, ties.method = "first")]
hit  <- mean(near == kin, na.rm = TRUE); luck <- sum(prop.table(table(kin))^2)

clans <- charted |> count(family_name, sort = TRUE) |> drop_na() |> slice_head(n = 8)
panel <- clans |> mutate(tag = fct_inorder(paste0(str_remove(family_name, "Nuclear "), "  ", n))) |> select(family_name, tag)
famous <- c("Hawaiian", "Tagalog", "Standard Malay", "Bara Malagasy", "Swahili", "Igbo", "Wolof", "Mandarin Chinese", "Burmese", "Tibetan",
            "Standard Arabic", "Modern Hebrew", "English", "Hindi", "Russian", "Western Farsi", "Vietnamese", "Central Khmer",
            "Finnish", "Hungarian", "Classical Nahuatl")
inked <- inner_join(charted, panel, by = "family_name")

p2 <- ggplot(inked, aes(x, y)) +
  geom_point(data = select(charted, x, y), colour = "grey86", size = 0.7, stroke = 0) +
  geom_point(colour = "#B5342A", size = 1.4, alpha = 0.8, stroke = 0) +
  geom_text_repel(data = filter(inked, language_name %in% famous),
                  aes(label = str_remove(language_name, "Standard |Modern |Western |Central |Bara |Classical | Chinese")), size = 2.9,
                  colour = "grey10", bg.color = "white", bg.r = 0.2, min.segment.length = 0, segment.size = 0.3, box.padding = 0.6,
                  max.overlaps = Inf, seed = 5) +
  facet_wrap(~tag, nrow = 2) +
  labs(
    title    = "Grammar alone gives the family away",
    subtitle = paste0(comma(nrow(charted)), " languages placed so that similar grammars sit close together; each panel lights up one family.\n",
                      percent(hit, 1), " of languages have their closest match inside their own family. Chance would give ", percent(luck, 1), "."),
    x = NULL, y = NULL, caption = paste0(src, "\nUMAP of the share of yes or no features on which two languages differ. Languages with at least 60% of features coded.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank(), panel.border = element_rect(colour = "grey88", fill = NA))

ggsave("plot2.png", p2, width = 11.5, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 3: true bearings from London, distances in grammar ---------------------------------------
london <- c(-0.12, 51.5) * pi / 180
compass <- tibble(language_id = rownames(same), apart = 1 - same[, "stan1293"], shared = tcrossprod(seen)[, "stan1293"]) |>
  left_join(tongues, by = "language_id") |>
  filter(language_id != "stan1293", !is.na(lon)) |>
  mutate(l = lon * pi / 180 - london[1], p = lat * pi / 180,
         way = atan2(sin(l) * cos(p), cos(london[2]) * sin(p) - sin(london[2]) * cos(p) * cos(l)),
         km = 6371 * acos(pmin(1, sin(london[2]) * sin(p) + cos(london[2]) * cos(p) * cos(l))),
         X = apart * sin(way), Y = apart * cos(way))
rings <- cross_join(tibble(r = seq(0.1, 0.5, 0.1)), tibble(t = seq(0, 2 * pi, length.out = 200)))
sides <- compass |> filter(!is.na(macroarea)) |>
  summarise(way = atan2(mean(sin(way)), mean(cos(way))), .by = macroarea) |>
  mutate(way = case_when(macroarea == "Papunesia" ~ way - 0.12, macroarea == "Australia" ~ way + 0.05, .default = way),
         name = recode(macroarea, Papunesia = "Papua and\nthe Pacific", "North America" = "North\nAmerica", "South America" = "South\nAmerica"))
marked <- c("Western Frisian", "Dutch", "Estonian", "Mohawk", "Yele", "Mandarin Chinese", "Japanese", "Swahili", "Hawaiian", "Hindi", "French",
            "Welsh", "Kalaallisut", "Navajo", "Tariana", "Vietnamese", "Nicaragua Creole English", "Modern Hebrew", "Turkish",
            "Chadian Arabic", "Cusco Quechua", "Icelandic", "Igbo", "Tamil", "Emberá-Chamí")
close <- slice_min(compass, apart, n = 1); far <- slice_max(compass, apart, n = 1)

p3 <- ggplot(compass, aes(X, Y)) +
  geom_path(data = rings, aes(r * sin(t), r * cos(t), group = r), colour = "grey32", linewidth = 0.3) +
  geom_point(aes(colour = km), size = 1.7, alpha = 0.9, stroke = 0) +
  annotate("point", x = 0, y = 0, shape = 21, size = 4, fill = "white", colour = night) +
  annotate("text", x = 0, y = -0.027, label = "English", colour = "white", fontface = "bold", size = 3.8) +
  annotate("text", x = 0, y = seq(0.1, 0.5, 0.1) + 0.012, label = percent(seq(0.1, 0.5, 0.1), 1), colour = "grey62", size = 3) +
  geom_text(data = sides, aes(0.6 * sin(way), 0.6 * cos(way), label = name), colour = "grey70", size = 3.8, fontface = "italic", lineheight = 0.9) +
  geom_text_repel(data = filter(compass, language_name %in% marked),
                  aes(label = str_remove(language_name, "Modern | Chinese|Cusco |Western ")), size = 3.1, colour = "white",
                  bg.color = night, bg.r = 0.2, min.segment.length = 0, segment.colour = "grey70", segment.size = 0.3, box.padding = 0.65,
                  max.overlaps = Inf, seed = 8) +
  scale_colour_gradient(low = "#FFF1C9", high = "#B8541E", breaks = c(1000, 5000, 10000, 15000), labels = comma,
                        guide = cbar("Real distance from London, km", 13)) +
  coord_equal(xlim = c(-0.64, 0.64), ylim = c(-0.57, 0.57)) +
  labs(
    title    = "The world, if distance were grammar",
    subtitle = paste0("Each language lies in its true direction from London, but as far out as its grammar differs from English.\n",
                      close$language_name, " is the nearest, differing on ", percent(close$apart, 1), " of features, and ",
                      far$language_name, " the furthest on ", percent(far$apart, 1), "."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "none", dark = TRUE) +
  theme(axis.text = element_blank())

ggsave("plot3.png", p3, width = 10, height = 10.1, dpi = 300, bg = night)

# ---- Plot 4: what the verb gives away ---------------------------------------------------------------
clues <- tribble(
  ~parameter_id, ~clue,
  "GB074", 'Prepositions, as in "on the table"',
  "GB075", 'Postpositions, as in "the table on"',
  "GB327", "A relative clause can follow its noun",
  "GB328", "A relative clause can precede its noun",
  "GB138", 'A "not" can open the sentence',
  "GB137", 'A "not" can close the sentence',
  "GB022", "Articles stand before the noun",
  "GB028", 'Two words for "we", with and without "you"',
  "GB421", 'A word like "that" opens "I think that..."',
  "GB326", 'Question words stay put: "you saw who?"',
  "GB432", "The owner takes a suffix, as in \"dog's\"",
  "GB070", "Nouns are marked as subject or object",
  "GB117", 'A word for "is", as in "she is a doctor"'
)
odds <- yes_no |>
  inner_join(clues, by = "parameter_id") |>
  inner_join(verb_place |> filter(place != "More than one order") |> select(language_id, place), by = "language_id") |>
  summarise(share = mean(value), .by = c(clue, place)) |>
  mutate(gap = share[place == "Verb first"] - share[place == "Verb last"], .by = clue) |>
  mutate(clue = fct_reorder(clue, gap))
pp <- filter(odds, str_starts(clue, "Prepositions")) |> select(place, share) |> deframe()

p4 <- ggplot(odds, aes(share, clue)) +
  geom_line(aes(group = clue), colour = "grey82", linewidth = 1.1) +
  geom_point(aes(colour = place, size = place)) +
  scale_colour_manual(values = c("Verb first" = "#B5342A", "Verb in the middle" = "grey62", "Verb last" = "#D99B1C"), name = NULL) +
  scale_size_manual(values = c("Verb first" = 4.2, "Verb in the middle" = 2.4, "Verb last" = 4.2), name = NULL) +
  scale_x_continuous(labels = label_percent(), limits = c(0, 1), expand = expansion(mult = 0.02)) +
  labs(
    title    = "Know where the verb goes and you can guess the rest",
    subtitle = paste0("Share of languages with each trait, by the usual place of the verb. ", percent(pp[["Verb first"]], 1),
                      " of verb-first\nlanguages have prepositions, against ", percent(pp[["Verb last"]], 1), " of verb-last ones."),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 10.4, height = 7.2, dpi = 300, bg = "white")

# ---- Plot 5: from the rarest feature to the commonest -----------------------------------------------
english <- yes_no |> filter(language_id == "stan1293", value == 1) |> pull(parameter_id)
spread  <- yes_no |>
  summarise(share = mean(value), .by = parameter_id) |>
  arrange(share) |>
  mutate(rank = row_number(), ours = if_else(parameter_id %in% english, "English has it", "English does not"))
notes <- tribble(
  ~parameter_id, ~note,
  "GB165", "A special ending for three of something",
  "GB197", 'Men and women say "I" differently',
  "GB336", "Counting along the body",
  "GB260", "Swapping words to ask: is it?",
  "GB021", 'An indefinite article: "a", "an"',
  "GB415", 'A polite and a familiar "you"',
  "GB335", "Counting in twenties",
  "GB030", '"He" is not "she"',
  "GB323", "Marking what is only hearsay",
  "GB020", 'A definite article: "the"',
  "GB028", '"We" with you, "we" without you',
  "GB044", "Plural endings on nouns",
  "GB333", "Counting in tens",
  "GB158", "Repeating the verb for effect",
  "GB522", "Leaving the subject out",

  "GB134", "Same word order in every clause"
)
tagged <- inner_join(spread, notes, by = "parameter_id")
ask <- spread$share[spread$parameter_id == "GB260"]

p5 <- ggplot(spread, aes(share, rank)) +
  geom_segment(aes(x = 0, xend = share, yend = rank, colour = ours), linewidth = 0.55, alpha = 0.3) +
  geom_point(aes(colour = ours), size = 1.7) +
  geom_text_repel(data = tagged, aes(label = note), size = 3.5, colour = "grey15", hjust = 0, direction = "y", nudge_x = 0.045,
                  min.segment.length = 0, segment.colour = "grey60", segment.size = 0.3, box.padding = 0.12, max.overlaps = Inf, seed = 21) +
  scale_colour_manual(values = c("English has it" = "#B5342A", "English does not" = "#7E93AD"), breaks = c("English has it", "English does not"),
                      name = NULL) +
  scale_x_continuous(labels = label_percent(), breaks = seq(0, 1, 0.25), limits = c(0, 1.36), position = "top",
                     expand = expansion(mult = c(0.005, 0))) +
  scale_y_reverse(breaks = NULL, expand = expansion(mult = 0.012)) +
  labs(
    title    = paste0("English asks questions in a way ", percent(1 - ask, 1), " of languages never do"),
    subtitle = paste0("Share of languages that have each of ", nrow(spread), " grammatical features, from rarest to commonest"),
    x = NULL, y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot5.png", p5, width = 9.8, height = 10.4, dpi = 300, bg = "white")
