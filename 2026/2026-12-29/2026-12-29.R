# TidyTuesday 2026-12-29: Open Access Publishing Charges
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-29
# A billion dollars in article processing charges: who pays, who is paid and what an article costs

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

src <- "Source: TidyTuesday 2026-12-29, article processing charges at five publishers, 2015 to 2018"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-12-29/"
houses <- c("Springer-Nature" = "#2F5FA8", "Elsevier" = "#D99B1C", "Wiley" = "#B5342A", "Taylor & Francis" = "#3E9C78", "Sage" = "#8A8A8A")
access <- c("gold" = "#D99B1C", "hybrid" = "#2F5FA8")
dollars <- \(x) parse_number(str_replace(x, "\\$-", "$0"))

apc <- read_csv(paste0(base, "apc.csv"), show_col_types = FALSE) |>
  rename(price = `apc_ lower`, paid = apc_lower_total, publisher = parent_publisher) |>
  mutate(price = suppressWarnings(as.numeric(price)), paid = coalesce(paid, 0))
countries <- read_csv(paste0(base, "countries.csv"), show_col_types = FALSE) |>
  mutate(paid = coalesce(dollars(apc_total), 0)) |>
  rename(publisher = parent_publisher)
fields <- read_csv(paste0(base, "oecd.csv"), show_col_types = FALSE) |>
  rename(publisher = parent_publisher, paid = apc_total)
total <- sum(apc$paid)

# ---- Plot 1: follow the money from country to publisher to field ------------
big <- countries |> summarise(paid = sum(paid), .by = country) |> slice_max(paid, n = 10) |> pull(country)
left <- countries |>
  mutate(from = if_else(country %in% big, country, "All other countries")) |>
  summarise(paid = sum(paid), .by = c(from, publisher))
right <- fields |>
  filter(!is.na(oecd_major)) |>
  mutate(to = str_to_sentence(oecd_major) |> str_replace("Medical and health sciences", "Medicine and health") |> str_replace("Agricultural sciences", "Agriculture") |>
           str_replace("Engineering and technology", "Engineering")) |>
  summarise(paid = sum(paid, na.rm = TRUE), .by = c(publisher, to))
from_order <- c(big, "All other countries")
to_order   <- right |> summarise(paid = sum(paid), .by = to) |> arrange(desc(paid)) |> pull(to)
stack_up <- function(data, node, levels, gap) {
  data |> summarise(paid = sum(paid) / 1e6, .by = all_of(node)) |> rename(node = 1) |>
    arrange(match(node, levels)) |>
    mutate(top = -(cumsum(lag(paid, default = 0)) + (row_number() - 1) * gap), bottom = top - paid)
}
tallest <- sum(left$paid) / 1e6 + 10 * 16
centred <- \(d) mutate(d, across(c(top, bottom), \(v) v - (tallest + min(d$bottom)) / 2))
n_from <- stack_up(left, "from", from_order, 16)
n_mid  <- stack_up(left, "publisher", names(houses), 34) |> centred()
n_to   <- stack_up(right, "to", to_order, 34) |> centred()
ribbon <- function(links, a, b, xa, xb) {
  s <- seq(0, 1, length.out = 60); w <- s^2 * (3 - 2 * s)
  links |> mutate(id = row_number()) |>
    left_join(select(a, -paid), by = c("a" = "node")) |> left_join(select(b, -paid), by = c("b" = "node"), suffix = c("_a", "_b")) |>
    mutate(paid = paid / 1e6) |>
    arrange(match(b, c(names(houses), to_order))) |> mutate(ya = top_a - cumsum(lag(paid, default = 0)), .by = a) |>
    arrange(match(a, c(from_order, names(houses)))) |> mutate(yb = top_b - cumsum(lag(paid, default = 0)), .by = b) |>
    reframe(x = c(xa + (xb - xa) * s, rev(xa + (xb - xa) * s)),
            y = c(ya + (yb - ya) * w, rev(ya + (yb - ya) * w - paid)), .by = c(id, publisher))
}
flows <- bind_rows(
  ribbon(transmute(left, a = from, b = publisher, publisher, paid), n_from, n_mid, 0.03, 0.97) |> mutate(id = paste("l", id)),
  ribbon(transmute(right, a = publisher, b = to, publisher, paid), n_mid, n_to, 1.03, 1.97) |> mutate(id = paste("r", id))
)
bars <- bind_rows(mutate(n_from, x = 0), mutate(n_mid, x = 1), mutate(n_to, x = 2))
money <- \(m) paste0("$", if_else(m >= 9.95, number(m, 1), number(m, 0.1)), "M")

p1 <- ggplot() +
  geom_polygon(data = flows, aes(x, y, group = id, fill = publisher), alpha = 0.55) +
  geom_rect(data = bars, aes(xmin = x - 0.03, xmax = x + 0.03, ymin = bottom, ymax = top), fill = "grey20") +
  geom_text(data = filter(bars, x == 0), aes(-0.05, (top + bottom) / 2, label = paste0(node, "  ", money(paid))), hjust = 1, size = 3.9, colour = "grey15") +
  geom_text_repel(data = filter(bars, x == 1), aes(1, top + 14, label = paste0(node, "  ", money(paid))), size = 3.9, fontface = "bold", colour = "grey10",
                  bg.color = "white", bg.r = 0.15, force = 0, force_pull = 0, box.padding = 0, point.size = NA, segment.colour = NA) +
  geom_text(data = filter(bars, x == 2), aes(2.05, (top + bottom) / 2, label = paste0(node, "  ", money(paid))), hjust = 0, size = 3.9, colour = "grey15") +
  annotate("text", x = c(0.03, 1, 1.97), y = 62, label = c("Authors' country", "Publisher", "Field"), hjust = c(1, 0.5, 0), size = 4.1, colour = "grey45", fontface = "italic") +
  scale_fill_manual(values = houses, guide = "none") +
  scale_x_continuous(limits = c(-0.7, 2.75), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(add = c(14, 20))) +
  labs(
    title    = paste0("Where $", number(total / 1e9, 0.01), " billion in open access fees went"),
    subtitle = paste0("Estimated article processing charges, 2015 to 2018. ", percent(sum(apc$paid[apc$publisher == "Springer-Nature"]) / total, 1), " was paid to Springer-Nature."),
    x = NULL, y = NULL, caption = paste0(src, ". Lower estimates, split by the authors' affiliations.")
  ) +
  theme_tt(grid = "none") +
  theme(axis.text = element_blank())
ggsave("plot1.png", p1, width = 12, height = 9.6, dpi = 300, bg = "white")

# ---- Plot 2: the three thousand dollar habit --------------------------------
tags <- apc |>
  filter(!is.na(price), price > 0) |>
  mutate(bin = floor(price / 100) * 100, exact = price == 3000) |>
  count(oa_status, bin, exact) |>
  mutate(share = n / sum(n), .by = oa_status) |>
  mutate(panel = factor(if_else(oa_status == "hybrid", "Hybrid: subscription journals that sell open articles", "Gold: journals that are open throughout")))
spike <- tags |> filter(exact, oa_status == "hybrid")
mids  <- apc |> filter(price > 0) |> summarise(med = median(price), .by = oa_status)

p2 <- ggplot(tags, aes(bin + 50, share)) +
  geom_col(aes(fill = exact), width = 88) +
  geom_text(data = filter(tags, exact), aes(label = paste0("exactly $3,000: ", percent(share, 1))), hjust = 0, nudge_x = 90, vjust = 1, size = 4, fontface = "bold", colour = "grey15") +
  facet_wrap(~panel, ncol = 1) +
  scale_fill_manual(values = c(`FALSE` = "#9FB4D3", `TRUE` = "#B5342A"), guide = "none") +
  scale_x_continuous(labels = dollar, breaks = 0:5 * 1000, expand = expansion(mult = 0.01)) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.06))) +
  labs(
    title    = "Nearly half of hybrid journals charge exactly $3,000",
    subtitle = paste0("Share of journals by list price for one open article, each journal counted once a year. The gold median is ", dollar(mids$med[mids$oa_status == "gold"], 1), "."),
    x = "Price of publishing one article, in bands of $100", y = NULL, caption = paste0(src, ". Journals that charge nothing are left out.")
  ) +
  theme_tt(grid = "y") +
  theme(strip.text = element_text(hjust = 0))
ggsave("plot2.png", p2, width = 11, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 3: price times volume ---------------------------------------------
titles <- apc |>
  summarise(paid = sum(paid), articles = sum(n_doi), .by = c(source_title, publisher)) |>
  filter(paid > 0, articles >= 5) |>
  mutate(each = paid / articles, publisher = factor(publisher, names(houses)))
top10  <- slice_max(titles, paid, n = 7)
curves <- expand_grid(level = c(1e5, 1e6, 1e7, 1e8), articles = 10^seq(log10(5), 5.05, length.out = 200)) |>
  mutate(each = level / articles) |> filter(each >= 270, each <= 6500)
edges  <- curves |> slice_max(articles, n = 1, by = level) |> mutate(lab = paste0("$", level / 1e6, "M"))
pairs3 <- top10 |> slice_head(n = 2)

p3 <- ggplot(titles, aes(articles, each)) +
  geom_line(data = curves, aes(group = level), colour = "grey75", linetype = "22", linewidth = 0.4) +
  geom_text(data = edges, aes(label = lab), size = 3.6, colour = "grey45", fontface = "italic", vjust = 1.3) +
  geom_point(aes(fill = publisher, size = paid), shape = 21, colour = "white", stroke = 0.3, alpha = 0.8) +
  geom_text_repel(data = top10, aes(label = source_title), size = 3.6, colour = "grey10", bg.color = "white", bg.r = 0.14, box.padding = 0.6, min.segment.length = 0.2,
                  segment.colour = "grey45", seed = 12, max.overlaps = Inf) +
  scale_fill_manual(values = houses, guide = guide_legend(override.aes = list(size = 4, alpha = 1))) +
  scale_size_area(max_size = 16, guide = "none") +
  scale_x_log10(labels = comma, breaks = c(10, 100, 1000, 1e4, 1e5), limits = c(5, 1.6e5)) +
  scale_y_log10(labels = label_dollar(accuracy = 1), breaks = c(300, 1000, 3000, 5000)) +
  coord_cartesian(ylim = c(240, 6500)) +
  labs(
    title    = paste0(pairs3$source_title[1], " and ", pairs3$source_title[2], " take ", percent(sum(pairs3$paid) / total, 1), " of fees"),
    subtitle = paste0("Each of ", comma(nrow(titles)), " journals by open articles and average charge, both on log scales.\nBubble area is money taken over four years. Dashed lines join journals that earn the same.\n", sum(titles$each < 240), " journals that average under $240 fall below the frame."),
    x = "Open access articles, 2015 to 2018", y = "Average charge", fill = NULL, caption = src
  ) +
  theme_tt()
ggsave("plot3.png", p3, width = 11, height = 8.6, dpi = 300, bg = "white")

# ---- Plot 4: two ways to pay ------------------------------------------------
nations <- countries |>
  filter(!is.na(country)) |>
  summarise(paid = sum(paid), articles = sum(n_dois), gold = sum(n_dois[oa_status == "gold"]) / articles, .by = country) |>
  slice_max(paid, n = 40) |>
  mutate(each = paid / articles)
fit4  <- cor(nations$gold, nations$each)
uk <- filter(nations, country == "United Kingdom"); cn <- filter(nations, country == "China")

p4 <- ggplot(nations, aes(gold, each)) +
  geom_point(aes(size = paid / 1e6, fill = country %in% c("United Kingdom", "China")), shape = 21, colour = "white", stroke = 0.6, alpha = 0.9) +
  geom_text_repel(aes(label = country, point.size = sqrt(paid / max(paid)) * 20), size = 3.5, colour = "grey15", bg.color = "white", bg.r = 0.12, box.padding = 0.3, min.segment.length = 0.25,
                  segment.colour = "grey60", max.overlaps = Inf, seed = 8) +
  scale_fill_manual(values = c(`FALSE` = "#9FB4D3", `TRUE` = "#B5342A"), guide = "none") +
  scale_size_area(max_size = 20, breaks = c(10, 50, 150), labels = \(v) paste0("$", v, "M"), name = "Total paid", guide = guide_legend(override.aes = list(fill = "#9FB4D3"))) +
  scale_x_continuous(labels = percent, expand = expansion(mult = 0.06)) +
  scale_y_continuous(labels = dollar, expand = expansion(mult = 0.08)) +
  labs(
    title    = "Britain buys its way into subscription journals, China rarely does",
    subtitle = paste0("The 40 countries that paid most. ", percent(uk$gold, 1), " of British open articles are in fully open journals, at ", dollar(uk$each, 1), " each.\nFor China it is ", percent(cn$gold, 1), ", at ", dollar(cn$each, 1), "."),
    x = "Share of open articles in gold journals", y = "Average charge for an article", caption = src
  ) +
  theme_tt()
ggsave("plot4.png", p4, width = 11, height = 8.4, dpi = 300, bg = "white")

# ---- Plot 5: growth by publisher --------------------------------------------
growth <- apc |>
  summarise(paid = sum(paid) / 1e6, .by = c(publisher, oa_status, pub_year)) |>
  mutate(publisher = factor(publisher, names(houses)))
tips <- growth |>
  summarise(first = paid[pub_year == 2015], paid = paid[pub_year == 2018], .by = c(publisher, oa_status)) |>
  mutate(pub_year = 2018, lab = paste0("$", number(paid, 1), "M\n\u00D7", number(paid / first, 0.1)))
years5 <- apc |> summarise(paid = sum(paid) / 1e6, .by = pub_year)
hy <- growth |> summarise(paid = sum(paid), .by = c(oa_status, pub_year)) |> pivot_wider(names_from = pub_year, values_from = paid)

p5 <- ggplot(growth, aes(pub_year, paid, colour = oa_status)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 2.6) +
  geom_text(data = tips, aes(label = lab), hjust = 0, nudge_x = 0.13, size = 3.4, lineheight = 0.95, colour = "grey15") +
  facet_wrap(~publisher, nrow = 1, scales = "free_y") +
  scale_colour_manual(values = access, labels = c(gold = "Gold: open journals", hybrid = "Hybrid: open articles in subscription journals")) +
  scale_x_continuous(breaks = c(2015, 2018), limits = c(2014.8, 2019.6)) +
  scale_y_continuous(labels = \(v) paste0("$", v, "M"), limits = c(0, NA), expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = paste0("The bill rose ", percent(years5$paid[years5$pub_year == 2018] / years5$paid[years5$pub_year == 2015] - 1, 1), " in three years, and hybrid fees doubled"),
    subtitle = paste0("Charges a year by publisher, each on its own scale. Hybrid went from $", number(hy$`2015`[hy$oa_status == "hybrid"], 1), "M to $", number(hy$`2018`[hy$oa_status == "hybrid"], 1),
                      "M, gold from $", number(hy$`2015`[hy$oa_status == "gold"], 1), "M to $", number(hy$`2018`[hy$oa_status == "gold"], 1), "M."),
    x = NULL, y = NULL, colour = NULL, caption = src
  ) +
  theme_tt(grid = "y") +
  theme(panel.spacing.x = unit(1.1, "lines"))
ggsave("plot5.png", p5, width = 13.5, height = 5.6, dpi = 300, bg = "white")
