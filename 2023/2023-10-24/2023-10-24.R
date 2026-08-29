# TidyTuesday 2023-10-24 -- Patient Risk Profiles
# Source: https://github.com/rfordatascience/tidytuesday/tree/main/data/2023/2023-10-24
# 100 simulated patients described by 19 age-group flags, 2 sex flags,
# 64 prior-year condition/medication flags and 14 model-predicted 1-year risks.

library(tidyverse)
library(scales)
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


src <- "Source: TidyTuesday 2023-10-24 - Patient Risk Profiles (OHDSI / Jenna Reps)"

risk <- read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2023/2023-10-24/patient_risk_profiles.csv",
  show_col_types = FALSE
)

age_cols  <- names(risk)[str_starts(names(risk), "age group")]
sex_cols  <- names(risk)[str_starts(names(risk), "Sex =")]
pred_cols <- names(risk)[str_starts(names(risk), "predicted risk of")]
cond_cols <- setdiff(names(risk), c("personId", age_cols, sex_cols, pred_cols))

tidy_name <- function(x) {
  x <- x |>
    str_remove(" in prior year$") |>
    str_remove("^Occurrence of ") |>
    str_remove(",.*$") |>
    str_squish()
  shouty <- x == toupper(x) & str_detect(x, "[A-Z]{4,}")
  x[shouty] <- str_to_title(x[shouty])
  str_replace(x, "^([a-z])", toupper)
}

# ---- Plot 1: prevalence of prior-year conditions -----------------------------
p1_dat <- risk |>
  select(personId, all_of(cond_cols)) |>
  pivot_longer(-personId, names_to = "condition", values_to = "flag") |>
  summarise(n = sum(flag), .by = condition) |>
  mutate(condition = tidy_name(condition)) |>
  slice_max(n, n = 22, with_ties = FALSE) |>
  mutate(condition = fct_reorder(condition, n))

p1 <- ggplot(p1_dat, aes(n, condition)) +
  geom_segment(aes(x = 0, xend = n, yend = condition), colour = "grey82", linewidth = 0.9) +
  geom_point(aes(colour = n), size = 4.4) +
  scale_colour_gradient(low = "#8FB8DE", high = "#123B63", guide = "none") +
  scale_x_continuous(labels = label_percent(scale = 1), expand = expansion(c(0, 0.06))) +
  labs(
    title    = "What these 100 patients carried into the year",
    subtitle = "Share of the cohort flagged with each condition or drug exposure in the prior year",
    x = "Share of cohort", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot1.png", p1, width = 8.6, height = 7.4, dpi = 300, bg = "white")

# ---- Plot 2: age-sex pyramid -------------------------------------------------
age_long <- risk |>
  select(personId, all_of(age_cols)) |>
  pivot_longer(-personId, names_to = "age_group", values_to = "flag") |>
  filter(flag == 1) |>
  mutate(age_group = str_squish(str_remove(age_group, "age group:")),
         lower     = as.numeric(str_extract(age_group, "^\\d+"))) |>
  select(personId, age_group, lower)

sex_long <- risk |>
  select(personId, all_of(sex_cols)) |>
  pivot_longer(-personId, names_to = "sex", values_to = "flag") |>
  filter(flag == 1) |>
  mutate(sex = str_to_title(str_remove(sex, "Sex = "))) |>
  add_count(personId, name = "n_flags") |>
  filter(n_flags == 1)

p2_dat <- inner_join(age_long, sex_long, by = "personId") |>
  count(age_group, lower, sex) |>
  mutate(signed = if_else(sex == "Female", -n, n),
         age_group = fct_reorder(age_group, lower))

p2 <- ggplot(p2_dat, aes(signed, age_group, fill = sex)) +
  geom_col(width = 0.78) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.4) +
  scale_x_continuous(labels = abs, breaks = pretty_breaks(7)) +
  scale_fill_manual(values = c(Female = "#C1666B", Male = "#4A7B9D"), name = NULL) +
  labs(
    title    = "A cohort skewed old, and slightly female",
    subtitle = "Patients per five-year age band; 9 records carrying both sex flags are excluded",
    x = "Patients", y = "Age band (years)", caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot2.png", p2, width = 8, height = 6.2, dpi = 300, bg = "white")

# ---- Plot 3: spread of the 14 predicted risks --------------------------------
pred_long <- risk |>
  select(personId, all_of(pred_cols)) |>
  pivot_longer(-personId, names_to = "outcome", values_to = "risk") |>
  mutate(outcome = tidy_name(str_remove(outcome, "^predicted risk of")))

p3 <- pred_long |>
  mutate(outcome = fct_reorder(outcome, risk, median)) |>
  ggplot(aes(risk, outcome)) +
  geom_boxplot(width = 0.55, outlier.shape = NA, fill = "#EAF0F6",
               colour = "#123B63", linewidth = 0.45) +
  geom_jitter(height = 0.16, alpha = 0.28, size = 1.1, colour = "#123B63") +
  scale_x_log10(labels = label_percent(accuracy = 0.001),
                breaks = 10^(-6:-1)) +
  annotation_logticks(sides = "b", colour = "grey70", linewidth = 0.3,
                      short = unit(1, "mm"), mid = unit(1.6, "mm"), long = unit(2.4, "mm")) +
  labs(
    title    = "Fourteen predicted risks, four orders of magnitude apart",
    subtitle = "One-year predicted probability per patient; log scale",
    x = "Predicted 1-year risk", y = NULL, caption = src
  ) +
  theme_tt(grid = "x")

ggsave("plot3.png", p3, width = 9.4, height = 6.4, dpi = 300, bg = "white")

# ---- Plot 4: patient x outcome risk heat map ---------------------------------
p4_dat <- pred_long |>
  mutate(pct = percent_rank(risk), .by = outcome) |>
  mutate(patient_score = mean(pct), .by = personId) |>
  mutate(patient = fct_reorder(factor(personId), patient_score),
         outcome = fct_reorder(outcome, risk, median))

p4 <- ggplot(p4_dat, aes(patient, outcome, fill = pct)) +
  geom_tile() +
  scale_fill_viridis_c(option = "magma", direction = -1, labels = label_percent(),
                       guide = cbar("Within-outcome percentile")) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(
    title    = "Risk travels together",
    subtitle = "Each column is one patient, ordered left to right by average risk percentile",
    x = "Patients (100)", y = NULL, caption = src
  ) +
  theme_tt(grid = "none") +
  theme(axis.text.x = element_blank())

ggsave("plot4.png", p4, width = 10.4, height = 6, dpi = 300, bg = "white")

# ---- Plot 5: comorbidity burden vs dementia risk -----------------------------
burden <- risk |>
  select(personId, all_of(cond_cols)) |>
  pivot_longer(-personId, names_to = "condition", values_to = "flag") |>
  summarise(n_cond = sum(flag), .by = personId)

p5_dat <- pred_long |>
  filter(outcome %in% c("Dementia", "Muscle weakness or injury", "Migraine", "Ulcerative colitis")) |>
  left_join(burden, by = "personId") |>
  left_join(select(age_long, personId, lower), by = "personId")

p5 <- ggplot(p5_dat, aes(n_cond, risk)) +
  geom_smooth(method = "loess", formula = y ~ x, se = TRUE,
              colour = "#123B63", fill = "#C9DCEC", linewidth = 0.8) +
  geom_point(aes(colour = lower), size = 2.2, alpha = 0.85) +
  facet_wrap(~outcome, scales = "free_y") +
  scale_y_log10(labels = label_percent(accuracy = 0.01)) +
  scale_colour_viridis_c(option = "cividis", guide = cbar("Age band (lower bound)")) +
  labs(
    title    = "More comorbidities, more predicted risk",
    subtitle = "Each point is a patient; loess fit with 95% interval, log risk axis",
    x = "Number of prior-year condition flags", y = "Predicted 1-year risk", caption = src
  ) +
  theme_tt()

ggsave("plot5.png", p5, width = 9.4, height = 7, dpi = 300, bg = "white")
