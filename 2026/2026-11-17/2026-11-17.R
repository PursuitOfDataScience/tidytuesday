# TidyTuesday 2026-11-17: Cholesterol and Mortality in US Adults
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-11-17
# Lipid panels of 52,678 NHANES participants from 1999 to 2018, linked to the death records up to 2019.

library(tidyverse)
library(scales)
library(survival)
library(splines)
library(patchwork)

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

src  <- "Source: TidyTuesday 2026-11-17, NHANES 1999 to 2018 linked to the NCHS public-use mortality file"
base <- "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-17/"

orange <- "#D9762B"
blue   <- "#2468B4"

panel <- read_csv(paste0(base, "cholesterol_mortality.csv"), show_col_types = FALSE) |>
  filter(followup_months > 0, !is.na(total_chol)) |>
  mutate(years = followup_months / 12)

# hazard ratio along one measure, from a Cox model with a natural spline;
# ref = NULL compares every value with the safest one
risk_curve <- function(d, v, ref = NULL, adjust = TRUE) {
  d <- d[!is.na(d[[v]]), ]; z <- d[[v]]
  k <- quantile(z, c(0.1, 0.35, 0.65, 0.9)); grid <- seq(quantile(z, 0.01), quantile(z, 0.99), length.out = 160)
  S <- ns(z, knots = k[2:3], Boundary.knots = k[c(1, 4)])
  f <- if (adjust) coxph(Surv(followup_months, died) ~ S + ns(age, 4) * sex, data = d) else coxph(Surv(followup_months, died) ~ S, data = d)
  i <- seq_len(ncol(S)); X <- predict(S, grid)
  if (is.null(ref)) ref <- grid[which.min(X %*% coef(f)[i])]
  L <- sweep(X, 2, predict(S, ref)); e <- as.vector(L %*% coef(f)[i]); s <- sqrt(rowSums((L %*% vcov(f)[i, i]) * L))
  tibble(measure = v, value = grid, hr = exp(e), lo = exp(e - 1.96 * s), hi = exp(e + 1.96 * s), best = ref)
}

# ---- Plot 1: the U-curve, taken apart -----------------------------------------------------------------
steps <- c(raw = "Everyone, unadjusted", adj = "Same age and sex", late = "Same age and sex, first five years left out")
later <- filter(panel, years > 5)
u <- bind_rows(raw = risk_curve(panel, "total_chol", 200, FALSE), adj = risk_curve(panel, "total_chol", 200), late = risk_curve(later, "total_chol", 200), .id = "step") |>
  mutate(step = factor(steps[step], steps))
low  <- u |> slice_min(abs(value - 120), n = 1, by = step) |> select(step, hr) |> deframe()
tint <- set_names(c("grey60", orange, blue), steps)

top <- ggplot(u, aes(value, hr, colour = step, fill = step)) +
  geom_hline(yintercept = 1, colour = "grey40", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.16, colour = NA) +
  geom_line(aes(linetype = step), linewidth = 1.1) +

  scale_colour_manual(values = tint, name = NULL) + scale_fill_manual(values = tint, name = NULL) +
  scale_linetype_manual(values = set_names(c("22", "solid", "solid"), steps), name = NULL) +
  scale_x_continuous(limits = c(100, 310), breaks = seq(120, 300, 30), expand = c(0, 0)) +
  scale_y_log10(breaks = c(1, 1.25, 1.5, 2), labels = c("1", "1.25", "1.5", "2")) +
  labs(x = NULL, y = "Risk of death relative to 200 mg/dL") +
  theme_tt() + theme(axis.text.x = element_blank(), plot.margin = margin(0, 24, 4, 20), legend.key.width = unit(1.8, "lines"))
bottom <- ggplot(filter(panel, between(total_chol, 100, 310)), aes(total_chol)) +
  geom_histogram(binwidth = 5, boundary = 0, fill = "grey78", colour = "white", linewidth = 0.2) +
  scale_x_continuous(limits = c(100, 310), breaks = seq(120, 300, 30), expand = c(0, 0)) +
  scale_y_continuous(breaks = c(0, 2500), labels = comma, expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Total cholesterol, mg/dL", y = "People") +
  theme_tt(grid = "none") + theme(plot.margin = margin(0, 24, 8, 20))
p1 <- top / bottom + plot_layout(heights = c(4.4, 1)) +
  plot_annotation(
    title    = "Low cholesterol looks deadly, partly because the ill have it",
    subtitle = paste0("Among people of the same age and sex, 120 mg/dL carries ", number(low[[2]], 0.1), " times the risk of 200.\n",
                      "Leave out the first five years, when people already ill tend to die, and it is ", number(low[[3]], 0.1), " times."),
    caption  = paste0(src, "\nCox models with natural splines and 95% bands, survey weights not applied."), theme = theme_tt()
  )

ggsave("plot1.png", p1, width = 10.4, height = 8, dpi = 300, bg = "white")

# ---- Plot 2: six ways to read a lipid panel ------------------------------------------------------------
lipids <- c(total_chol = "Total cholesterol", hdl = "HDL", ldl = "LDL", non_hdl = "Non-HDL", triglycerides = "Triglycerides", tc_hdl_ratio = "Total to HDL ratio")
bends  <- map(names(lipids), \(v) risk_curve(panel, v)) |> list_rbind() |>
  mutate(name = factor(lipids[measure], lipids), best = round(best, if_else(measure == "tc_hdl_ratio", 1, 0)))
safest <- distinct(bends, name, best) |> mutate(tag = paste0("safest at ", best))

p2 <- ggplot(bends, aes(value, hr)) +
  geom_hline(yintercept = 1, colour = "grey45", linewidth = 0.4) +
  geom_segment(data = safest, aes(x = best, xend = best, y = 1, yend = 1.62), colour = "grey55", linetype = "22", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = blue, alpha = 0.18) +
  geom_line(colour = blue, linewidth = 1.1) +
  geom_point(data = safest, aes(best, 1), shape = 21, fill = "white", colour = blue, size = 2.8, stroke = 1.1) +
  geom_text(data = safest, aes(best, 1.72, label = tag), size = 3.4, colour = "grey15", hjust = if_else(safest$name == "Triglycerides", 0.12, 0.5)) +
  facet_wrap(~name, scales = "free_x", nrow = 2) +
  scale_y_log10(breaks = c(1, 1.25, 1.5, 2), labels = c("1", "1.25", "1.5", "2")) +
  coord_cartesian(ylim = c(0.88, 2.4)) +
  labs(
    title    = "Whichever number you pick, the middle is the safest place",
    subtitle = "Risk of death at each reading relative to the safest one, among people of the same age and sex.\nValues are in mg/dL, except for the ratio, and run from the 1st to the 99th percentile.",
    x = NULL, y = "Relative risk of death", caption = paste0(src, "\nCox models with natural splines and 95% bands. LDL and triglycerides were measured in about half of the participants.")
  ) +
  theme_tt()

ggsave("plot2.png", p2, width = 11, height = 7.6, dpi = 300, bg = "white")

# ---- Plot 3: a contour map of mortality ------------------------------------------------------------------
cells <- panel |>
  mutate(a = pmin(age, 80), z = round(total_chol / 6) * 6) |>
  summarise(died = sum(died), years = sum(years), .by = c(a, z))
hill <- mgcv::gam(died ~ te(a, z, k = c(8, 6)) + offset(log(years)), family = poisson, data = cells, method = "REML")
relief <- expand_grid(a = seq(20, 80, 0.5), z = seq(120, 300, 1.5))
relief$rate <- exp(predict(hill, mutate(relief, years = 1000)))
steps3 <- c(1, 2, 5, 10, 20, 50, 100)
marks  <- map(steps3, \(s) relief |> filter(z == 282) |> slice_min(abs(log(rate / s)), n = 1) |> mutate(s = s)) |> list_rbind() |>
  filter(abs(log(rate / s)) < 0.08, a < 78)
at20 <- relief |> filter(z %in% c(120, 220.5)) |> slice_min(abs(log(rate / 20)), n = 1, by = z) |> arrange(z)
extra <- round(at20$a[2]) - round(at20$a[1])
words <- c("eight", "nine", "ten", "eleven", "twelve")

p3 <- ggplot(relief, aes(z, a, z = rate)) +
  geom_contour_filled(breaks = c(0, steps3, 1000)) +
  geom_contour(breaks = steps3, colour = "white", linewidth = 0.45) +
  geom_label(data = marks, aes(label = s), size = 3.5, fill = "white", colour = "grey15", linewidth = 0, label.padding = unit(0.14, "lines"), fontface = "bold") +
  annotate("segment", x = 220.5, xend = 124, y = at20$a[2], yend = at20$a[2], linetype = "22", colour = "grey10", linewidth = 0.5) +
  annotate("segment", x = 124, xend = 124, y = at20$a[2], yend = at20$a[1] + 1, colour = "grey10", linewidth = 0.6,
           arrow = arrow(length = unit(0.09, "inches"), type = "closed")) +
  annotate("point", x = 220.5, y = at20$a[2], size = 2.6, colour = "grey10") +
  annotate("text", x = 126.5, y = mean(at20$a) + 1, label = paste(extra, "years"), hjust = 0, size = 4, fontface = "bold", colour = "grey10") +
  scale_fill_manual(values = c("#FBF0E2", "#F6DCC0", "#F0C399", "#E8A671", "#DC844B", "#C4612E", "#9C431E", "#6E2C14"), guide = "none") +
  scale_x_continuous(breaks = seq(120, 300, 30), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(20, 80, 10), labels = c(seq(20, 70, 10), "80+"), expand = c(0, 0)) +
  labs(
    title    = paste0("People with very low cholesterol die as if ", words[extra - 7], " years older"),
    subtitle = paste0("Contours of deaths per 1,000 people a year. People at 220 mg/dL reach a rate of 20 at age ", round(at20$a[2]), ".\n",
                      "Those at 120 are there by ", round(at20$a[1]), ". On the right, the lines hardly bend."),
    x = "Total cholesterol, mg/dL", y = "Age when tested", caption = paste0(src, "\nPoisson surface fitted to deaths and years at risk.")
  ) +
  theme_tt(grid = "none")

ggsave("plot3.png", p3, width = 10, height = 8, dpi = 300, bg = "white")

# ---- Plot 4: which number would you ask for? ------------------------------------------------------------
right <- function(f, d = panel) concordance(coxph(f, data = d))$concordance
guess <- tribble(
  ~what,                                   ~c,
  "Total cholesterol",                     right(Surv(followup_months, died) ~ ns(total_chol, 3)),
  "HDL",                                   right(Surv(followup_months, died) ~ ns(hdl, 3), drop_na(panel, hdl)),
  "LDL",                                   right(Surv(followup_months, died) ~ ns(ldl, 3), drop_na(panel, ldl)),
  "Non-HDL",                               right(Surv(followup_months, died) ~ ns(non_hdl, 3), drop_na(panel, non_hdl)),
  "Triglycerides",                         right(Surv(followup_months, died) ~ ns(triglycerides, 3), drop_na(panel, triglycerides)),
  "Total to HDL ratio",                    right(Surv(followup_months, died) ~ ns(tc_hdl_ratio, 3), drop_na(panel, tc_hdl_ratio)),
  "Sex",                                   right(Surv(followup_months, died) ~ sex),
  "Age",                                   right(Surv(followup_months, died) ~ ns(age, 3)),
  "Age, sex, total cholesterol and HDL",   right(Surv(followup_months, died) ~ ns(age, 3) * sex + ns(total_chol, 3) + ns(hdl, 3), drop_na(panel, hdl))
) |>
  mutate(what = fct_reorder(what, c), kind = if_else(str_detect(what, "Age|Sex"), "Age or sex", "Cholesterol alone"))
g <- deframe(select(guess, what, c)); lip <- max(guess$c[guess$kind == "Cholesterol alone"])

p4 <- ggplot(guess, aes(c * 100, what)) +
  geom_vline(xintercept = 50, colour = "grey35", linewidth = 0.5) +
  geom_segment(aes(x = 50, xend = c * 100, yend = what, colour = kind), linewidth = 2.4) +
  geom_point(aes(colour = kind), size = 5) +
  geom_text(aes(label = round(c * 100)), nudge_x = 1.9, size = 4, colour = "grey15", fontface = "bold") +
  annotate("text", x = 50, y = nrow(guess) + 0.75, label = "a coin flip", size = 3.6, colour = "grey35", hjust = 0.5) +
  scale_colour_manual(values = c("Cholesterol alone" = orange, "Age or sex" = blue), name = NULL) +
  scale_x_continuous(limits = c(48, 101), breaks = seq(50, 100, 10), expand = c(0, 0)) +
  coord_cartesian(ylim = c(0.6, nrow(guess) + 0.9), clip = "off") +
  labs(
    title    = "To guess who dies first, ask for the age",
    subtitle = paste0("Out of 100 pairs of adults, how often each fact alone points to the one who dies first.\n",
                      "No lipid beats ", round(lip * 100), "; adding two of them to age and sex moves the score from ",
                      number(100 * right(Surv(followup_months, died) ~ ns(age, 3) * sex), 0.1), " to ", number(100 * max(g), 0.1), "."),
    x = "Pairs guessed correctly, out of 100", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot4.png", p4, width = 10.4, height = 6.6, dpi = 300, bg = "white")

# ---- Plot 5: a life of cholesterol, then and now ---------------------------------------------------------
eras <- c("1999-2000" = "1999 to 2004", "2001-2002" = "1999 to 2004", "2003-2004" = "1999 to 2004",
          "2013-2014" = "2013 to 2018", "2015-2016" = "2013 to 2018", "2017-2018" = "2013 to 2018")
life <- panel |> mutate(era = eras[cycle], a = pmin(age, 80)) |> drop_na(era) |>
  nest(.by = c(sex, era)) |>
  mutate(fit = map(data, \(d) {
    m <- mgcv::gam(total_chol ~ s(a, k = 8), weights = survey_weight / mean(survey_weight), data = d, method = "REML")
    x <- tibble(a = seq(20, 80, 0.5)); q <- predict(m, x, se.fit = TRUE); mutate(x, chol = as.vector(q$fit), se = as.vector(q$se.fit))
  })) |>
  select(-data) |> unnest(fit)
peak <- life |> slice_max(chol, n = 1, by = c(sex, era))
drop <- life |> select(sex, era, a, chol) |> pivot_wider(names_from = era, values_from = chol) |> mutate(d = `1999 to 2004` - `2013 to 2018`)
at70 <- drop |> filter(a == 70) |> select(sex, d) |> deframe(); at30 <- drop |> filter(a == 30) |> select(sex, d) |> deframe()
shift <- drop |> filter(a %in% c(30, 50, 70))

p5 <- ggplot(life, aes(a, chol, colour = sex)) +
  geom_ribbon(aes(ymin = chol - 1.96 * se, ymax = chol + 1.96 * se, fill = sex, group = interaction(sex, era)), alpha = 0.12, colour = NA) +
  geom_line(aes(linetype = era), linewidth = 1.15) +
  geom_segment(data = filter(shift, a == 70), aes(x = a, xend = a, y = `1999 to 2004` - 1, yend = `2013 to 2018` + 1), linewidth = 0.5,
               arrow = arrow(length = unit(0.08, "inches"), type = "closed"), show.legend = FALSE) +
  geom_text(data = filter(shift, a == 70), aes(x = a + 0.8, y = (`1999 to 2004` + `2013 to 2018`) / 2, label = paste0("\u2212", round(d))), hjust = 0,
            colour = "grey15", size = 3.7, fontface = "bold", show.legend = FALSE) +
  geom_text(data = filter(peak, era == "1999 to 2004"), aes(label = paste0(if_else(sex == "Male", "Men", "Women"), " peaked at ", round(a))), vjust = -1.1,
            colour = "grey15", size = 3.8, show.legend = FALSE) +
  scale_colour_manual(values = c(Female = orange, Male = blue), labels = c(Female = "Women", Male = "Men"), name = NULL) +
  scale_fill_manual(values = c(Female = orange, Male = blue), guide = "none") +
  scale_linetype_manual(values = c("1999 to 2004" = "22", "2013 to 2018" = "solid"), name = NULL) +
  scale_x_continuous(breaks = seq(20, 80, 10), labels = c(seq(20, 70, 10), "80+"), expand = expansion(mult = 0.01)) +
  labs(
    title    = "Cholesterol has fallen, above all in older Americans",
    subtitle = paste0("Average total cholesterol by age, weighted to the US population.\nAt 70, men are down ", round(at70[["Male"]]), " mg/dL and women ",
                      round(at70[["Female"]]), "; at 30 it is ", round(at30[["Male"]]), " and ", round(at30[["Female"]]), "."),
    x = "Age", y = "Total cholesterol, mg/dL", caption = src
  ) +
  theme_tt() +
  theme(legend.key.width = unit(2, "lines"), legend.box = "horizontal")

ggsave("plot5.png", p5, width = 10, height = 7.4, dpi = 300, bg = "white")
