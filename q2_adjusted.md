Q2: Hospital Differences After Patient Case-Mix Adjustment
================
Yulin Zhu
2026-11-21

# Research question

How much of the between-hospital variation in billed charges and
estimated costs remains after accounting for patient severity, age
group, and length of stay? We analyze the five preselected APR-DRGs
separately. This is an observational comparison, not a causal estimate
of hospital effects. Charges are not patient payments; costs are state
estimates.

# 1. Setup and shared eligibility rules

``` r
library(tidyverse)

knitr::opts_chunk$set(fig.width = 9, fig.height = 5, message = FALSE, warning = FALSE)
theme_set(theme_minimal())
set.seed(8105)

dir.create("data", showWarnings = FALSE)

sparcs_clean = read_csv(
  "data/sparcs_clean.csv",
  col_types = cols(
    severity = col_factor(levels = c("Minor", "Moderate", "Major", "Extreme")),
    ownership = col_factor(levels = c("Nonprofit", "Public")),
    condition = col_factor(levels = c("Heart failure", "Respiratory infection", "Stroke", "Sepsis", "Kidney/UTI")),
    age_group = col_factor(levels = c("0 to 17", "18 to 29", "30 to 49", "50 to 69", "70 or Older"))
  )
)

# Shared team rules: cost >= 500, >= 30 eligible stays per hospital-condition;
# retain stays with charges below costs. Complete cases for both monetary outcomes
# and model covariates ensure identical samples for charge and cost comparisons.
base_stays = sparcs_clean |>
  filter(!is.na(costs), costs >= 500) |>
  add_count(condition, hosp_id, name = "hospital_volume") |>
  filter(hospital_volume >= 30) |>
  filter(!is.na(hosp_id), !is.na(charges), charges > 0,
         !is.na(severity), !is.na(age_group), !is.na(los), los >= 0) |>
  mutate(
    hosp_id = factor(hosp_id),
    log_los = log1p(los),
    # Knot at 7 days; used only in sensitivity / CV models.
    los_after_7 = pmax(log_los - log1p(7), 0),
    region = if_else(hospital_service_area == "New York City", "NYC", "Rest of state"),
    log_charges = log(charges),
    log_costs = log(costs)
  )

base_stays |>
  group_by(condition) |>
  summarize(stays = n(), hospitals = n_distinct(hosp_id), .groups = "drop") |>
  knitr::kable()
```

| condition             |  stays | hospitals |
|:----------------------|-------:|----------:|
| Heart failure         |  59327 |       159 |
| Respiratory infection |  34603 |       156 |
| Stroke                |  26048 |       126 |
| Sepsis                | 130829 |       164 |
| Kidney/UTI            |  29740 |       148 |

The `hospital_volume >= 30` rule is applied **before** complete-case
exclusions, to remain consistent with Q1. We explicitly report the final
model sample sizes; exclusion of missing model covariates may reduce
them slightly. Costs under \$500 are removed, and stays with charges
lower than costs remain included.

# 2. Three nested regression models per condition

For each condition, we fit the following models separately for
**log(charges)** and **log(costs)**:

- **M0 (hospital only):** outcome ~ hospital, describing unadjusted
  hospital differences on the log scale.
- **M1 (patient characteristics only):** outcome ~ severity + age
  group + log(1 + length of stay).
- **M2 (combined):** outcome ~ hospital + severity + age group + log(1 +
  length of stay).

The hospital coefficients in M2 describe adjusted *associations*
relative to the model reference hospital. Length of stay is partly
determined by care and therefore should not be interpreted as a pure
pre-admission case-mix characteristic. A secondary model without LOS is
included later as a sensitivity check.

``` r
fit_one = function(d, outcome) {
  y = paste0("log_", outcome)
  f0 = as.formula(paste(y, "~ hosp_id"))
  f1 = as.formula(paste(y, "~ severity + age_group + log_los"))
  f2 = as.formula(paste(y, "~ hosp_id + severity + age_group + log_los"))

  m0 = lm(f0, data = d)
  m1 = lm(f1, data = d)
  m2 = lm(f2, data = d)
  list(m0 = m0, m1 = m1, m2 = m2)
}

condition_data = split(base_stays, as.character(base_stays$condition), drop = TRUE) |>
  lapply(droplevels)
model_fits = list()
for (condition_name in names(condition_data)) {
  model_fits[[condition_name]] = list(
    charges = fit_one(condition_data[[condition_name]], "charges"),
    costs = fit_one(condition_data[[condition_name]], "costs")
  )
}

model_summary = purrr::imap_dfr(model_fits, function(by_outcome, condition_name) {
  purrr::imap_dfr(by_outcome, function(models, outcome) {
    purrr::imap_dfr(models, function(fit, name) {
      tibble(condition = condition_name, outcome = outcome, model = name,
             n_stays = nobs(fit), r_squared = summary(fit)$r.squared,
             adjusted_r_squared = summary(fit)$adj.r.squared,
             residual_sd = sigma(fit))
    })
  })
})
model_summary |>
  arrange(condition, outcome, model) |>
  knitr::kable(digits = 3)
```

| condition | outcome | model | n_stays | r_squared | adjusted_r_squared | residual_sd |
|:---|:---|:---|---:|---:|---:|---:|
| Heart failure | charges | m0 | 59327 | 0.466 | 0.465 | 0.657 |
| Heart failure | charges | m1 | 59327 | 0.526 | 0.526 | 0.619 |
| Heart failure | charges | m2 | 59327 | 0.922 | 0.922 | 0.251 |
| Heart failure | costs | m0 | 59327 | 0.337 | 0.335 | 0.709 |
| Heart failure | costs | m1 | 59327 | 0.624 | 0.624 | 0.533 |
| Heart failure | costs | m2 | 59327 | 0.904 | 0.903 | 0.270 |
| Kidney/UTI | charges | m0 | 29740 | 0.474 | 0.471 | 0.583 |
| Kidney/UTI | charges | m1 | 29740 | 0.441 | 0.441 | 0.600 |
| Kidney/UTI | charges | m2 | 29740 | 0.890 | 0.889 | 0.267 |
| Kidney/UTI | costs | m0 | 29740 | 0.364 | 0.361 | 0.626 |
| Kidney/UTI | costs | m1 | 29740 | 0.565 | 0.565 | 0.517 |
| Kidney/UTI | costs | m2 | 29740 | 0.883 | 0.883 | 0.268 |
| Respiratory infection | charges | m0 | 34603 | 0.416 | 0.413 | 0.663 |
| Respiratory infection | charges | m1 | 34603 | 0.473 | 0.473 | 0.628 |
| Respiratory infection | charges | m2 | 34603 | 0.897 | 0.896 | 0.279 |
| Respiratory infection | costs | m0 | 34603 | 0.264 | 0.261 | 0.713 |
| Respiratory infection | costs | m1 | 34603 | 0.617 | 0.617 | 0.513 |
| Respiratory infection | costs | m2 | 34603 | 0.872 | 0.871 | 0.297 |
| Sepsis | charges | m0 | 130829 | 0.371 | 0.370 | 0.757 |
| Sepsis | charges | m1 | 130829 | 0.582 | 0.582 | 0.617 |
| Sepsis | charges | m2 | 130829 | 0.899 | 0.899 | 0.303 |
| Sepsis | costs | m0 | 130829 | 0.256 | 0.255 | 0.812 |
| Sepsis | costs | m1 | 130829 | 0.693 | 0.693 | 0.521 |
| Sepsis | costs | m2 | 130829 | 0.885 | 0.885 | 0.320 |
| Stroke | charges | m0 | 26048 | 0.464 | 0.462 | 0.612 |
| Stroke | charges | m1 | 26048 | 0.443 | 0.443 | 0.622 |
| Stroke | charges | m2 | 26048 | 0.861 | 0.861 | 0.311 |
| Stroke | costs | m0 | 26048 | 0.304 | 0.301 | 0.705 |
| Stroke | costs | m1 | 26048 | 0.586 | 0.586 | 0.542 |
| Stroke | costs | m2 | 26048 | 0.833 | 0.832 | 0.345 |

# 3. Nested-model ANOVA: contribution of hospital identity

M1 is nested within M2. The partial F-test compares those two models on
the same observations. A small p-value indicates that adding hospital
fixed effects improves in-sample fit, conditional on the included
patient characteristics. This is **not** proof of causal differences
between hospitals.

``` r
anova_results = purrr::imap_dfr(model_fits, function(by_outcome, condition_name) {
  purrr::imap_dfr(by_outcome, function(models, outcome) {
    test = anova(models$m1, models$m2)
    tibble(condition = condition_name, outcome = outcome,
           df_added = test$Df[2], f_statistic = test$F[2],
           p_value = test$`Pr(>F)`[2],
           r2_patient_only = summary(models$m1)$r.squared,
           r2_with_hospital = summary(models$m2)$r.squared,
           delta_r2 = summary(models$m2)$r.squared - summary(models$m1)$r.squared)
  })
})
anova_results |> knitr::kable(digits = 4)
```

| condition | outcome | df_added | f_statistic | p_value | r2_patient_only | r2_with_hospital | delta_r2 |
|:---|:---|---:|---:|---:|---:|---:|---:|
| Heart failure | charges | 158 | 1904.4105 | 0 | 0.5261 | 0.9221 | 0.3961 |
| Heart failure | costs | 158 | 1085.8704 | 0 | 0.6240 | 0.9036 | 0.2796 |
| Kidney/UTI | charges | 147 | 817.9820 | 0 | 0.4407 | 0.8896 | 0.4489 |
| Kidney/UTI | costs | 147 | 547.6818 | 0 | 0.5654 | 0.8832 | 0.3178 |
| Respiratory infection | charges | 155 | 912.0085 | 0 | 0.4732 | 0.8968 | 0.4236 |
| Respiratory infection | costs | 155 | 442.7857 | 0 | 0.6167 | 0.8719 | 0.2552 |
| Sepsis | charges | 163 | 2532.4300 | 0 | 0.5816 | 0.8994 | 0.3178 |
| Sepsis | costs | 163 | 1335.6082 | 0 | 0.6928 | 0.8848 | 0.1920 |
| Stroke | charges | 125 | 625.4311 | 0 | 0.4432 | 0.8614 | 0.4182 |
| Stroke | costs | 125 | 306.5076 | 0 | 0.5864 | 0.8331 | 0.2467 |

# 4. Adjusted hospital scores and before/after gaps

To make scores comparable, we use a **common case-mix reference** within
each condition: the average predicted log outcome across all eligible
stays, with hospital identity set to the same hospital. In this additive
model, that score equals a hospital fixed effect plus the **mean
patient-only linear predictor**, so it can be calculated without
constructing a very large patient-by-hospital grid. After
exponentiating, the score is a **case-mix-standardized geometric mean**
in dollars, not a median or an expected arithmetic mean.

For a fair before/after comparison, we calculate unadjusted hospital
**geometric means** from M0 (not Q1’s raw medians), then compare P90/P10
ratios of the same type of hospital score with and without adjustment.
Each hospital contributes once. A negative reduction indicates that
adjusted gaps grew.

``` r
score_hospitals = function(d, fits, outcome, condition_name) {
  hospitals = tibble(hosp_id = levels(d$hosp_id))
  # Standardize everyone to one common reference patient distribution.
  # M2 is additive on log scale, so average across actual patients is efficient.
  reference = d[1, , drop = FALSE]
  reference$severity = factor(levels(d$severity)[1], levels = levels(d$severity))
  reference$age_group = factor(levels(d$age_group)[1], levels = levels(d$age_group))
  reference$log_los = 0
  reference$hosp_id = factor(levels(d$hosp_id)[1], levels = levels(d$hosp_id))

  # Average patient contribution via predictions with reference hospital held fixed.
  d_reference_hosp = d
  d_reference_hosp$hosp_id = factor(levels(d$hosp_id)[1], levels = levels(d$hosp_id))
  patient_reference_average = mean(predict(fits$m2, newdata = d_reference_hosp))
  baseline_at_reference = as.numeric(predict(fits$m2, newdata = reference))
  hospital_effect_offset = patient_reference_average - baseline_at_reference

  # Every hospital has a separate predicted log outcome from M0 and M2.
  hospital_reference = reference[rep(1, nrow(hospitals)), , drop = FALSE]
  hospital_reference$hosp_id = factor(hospitals$hosp_id, levels = levels(d$hosp_id))

  hospitals |>
    mutate(
      unadjusted = exp(as.numeric(predict(fits$m0, newdata = hospital_reference))),
      adjusted = exp(as.numeric(predict(fits$m2, newdata = hospital_reference)) + hospital_effect_offset),
      outcome = outcome,
      condition = condition_name
    )
}

hospital_scores_long = purrr::imap_dfr(model_fits, function(by_outcome, condition_name) {
  d = condition_data[[condition_name]]
  purrr::imap_dfr(by_outcome, function(models, outcome) {
    score_hospitals(d, models, outcome, condition_name)
  })
})

hospital_scores = hospital_scores_long |>
  pivot_wider(names_from = outcome, values_from = c(unadjusted, adjusted),
              names_glue = "{outcome}_{.value}") |>
  mutate(hosp_id = as.numeric(as.character(hosp_id)))

# Q1 export supplies names, raw medians, volumes and context; it also retains
# low-volume combinations, so join only eligible hospital-condition pairs.
q1_hospitals = read_csv("data/hospital_medians.csv", show_col_types = FALSE) |>
  filter(enough_cases) |>
  distinct(condition, hosp_id, .keep_all = TRUE) |>
  select(condition, hosp_id, facility_name, n, ownership, region,
         median_charges, median_costs)

hospital_adjusted = hospital_scores |>
  left_join(q1_hospitals, by = c("condition", "hosp_id")) |>
  select(condition, hosp_id, facility_name, n, ownership, region,
         median_charges, median_costs,
         charges_unadjusted, charges_adjusted,
         costs_unadjusted, costs_adjusted) |>
  arrange(condition, hosp_id)

write_csv(hospital_adjusted, "data/hospital_adjusted.csv")

# Positive = hospital gap narrowed after adjustment.
ratio90_10 = function(x) {
  as.numeric(quantile(x, 0.9, na.rm = TRUE) / quantile(x, 0.1, na.rm = TRUE))
}

gap_summary = hospital_scores_long |>
  group_by(condition, outcome) |>
  summarize(
    n_hospitals = n(),
    p90_p10_before = ratio90_10(unadjusted),
    p90_p10_after = ratio90_10(adjusted),
    percent_gap_reduction = 100 * (p90_p10_before - p90_p10_after) / p90_p10_before,
    .groups = "drop"
  )

gap_summary |> knitr::kable(digits = 2)
```

| condition | outcome | n_hospitals | p90_p10_before | p90_p10_after | percent_gap_reduction |
|:---|:---|---:|---:|---:|---:|
| Heart failure | charges | 159 | 5.66 | 4.71 | 16.78 |
| Heart failure | costs | 159 | 4.06 | 3.51 | 13.64 |
| Kidney/UTI | charges | 148 | 5.02 | 4.53 | 9.64 |
| Kidney/UTI | costs | 148 | 3.70 | 3.35 | 9.40 |
| Respiratory infection | charges | 156 | 4.76 | 4.49 | 5.55 |
| Respiratory infection | costs | 156 | 3.37 | 2.93 | 13.18 |
| Sepsis | charges | 164 | 5.98 | 4.76 | 20.48 |
| Sepsis | costs | 164 | 4.07 | 3.03 | 25.62 |
| Stroke | charges | 126 | 4.72 | 3.74 | 20.78 |
| Stroke | costs | 126 | 4.19 | 3.07 | 26.76 |

**Important:** The adjusted scores above use geometric means from
log-linear regression. They must not be labeled adjusted medians or
directly compared numerically with Q1’s median-based P90/P10 as though
they were the same estimand.

``` r
gap_summary |>
  select(condition, outcome, Before = p90_p10_before, After = p90_p10_after) |>
  pivot_longer(c(Before, After), names_to = "adjustment", values_to = "ratio") |>
  ggplot(aes(condition, ratio, fill = adjustment)) +
  geom_col(position = "dodge") +
  facet_wrap(~ outcome) +
  labs(title = "Between-hospital P90/P10: before and after case-mix adjustment",
       subtitle = "Geometric mean-based hospital scores; positive narrowing is not guaranteed",
       x = NULL, y = "P90/P10") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
```

![](q2_adjusted_files/figure-gfm/gap-plot-1.png)<!-- -->

# 5. Patient predictors

The regression coefficients are on a log scale. For categorical levels,
`100 * (exp(beta) - 1)` is the conditional percent difference relative
to the baseline. For `log_los`, an increment of one unit in log(1 + LOS)
has the analogous interpretation; do **not** interpret this as one extra
hospital day.

``` r
patient_coefficients = purrr::imap_dfr(model_fits, function(by_outcome, condition_name) {
  purrr::imap_dfr(by_outcome, function(models, outcome) {
    tibble(term = names(coef(models$m2)), estimate = unname(coef(models$m2))) |>
      filter(str_detect(term, "^(severity|age_group|log_los)")) |>
      mutate(condition = condition_name, outcome = outcome,
             percent_difference = 100 * (exp(estimate) - 1))
  })
})
patient_coefficients |> knitr::kable(digits = 2)
```

| term | estimate | condition | outcome | percent_difference |
|:---|---:|:---|:---|---:|
| severityModerate | 0.04 | Heart failure | charges | 4.34 |
| severityMajor | 0.12 | Heart failure | charges | 13.22 |
| severityExtreme | 0.26 | Heart failure | charges | 30.10 |
| age_group18 to 29 | -0.09 | Heart failure | charges | -8.44 |
| age_group30 to 49 | -0.09 | Heart failure | charges | -8.60 |
| age_group50 to 69 | -0.10 | Heart failure | charges | -9.56 |
| age_group70 or Older | -0.14 | Heart failure | charges | -13.14 |
| log_los | 0.94 | Heart failure | charges | 155.15 |
| severityModerate | 0.05 | Heart failure | costs | 4.86 |
| severityMajor | 0.13 | Heart failure | costs | 13.48 |
| severityExtreme | 0.26 | Heart failure | costs | 29.31 |
| age_group18 to 29 | -0.14 | Heart failure | costs | -12.95 |
| age_group30 to 49 | -0.13 | Heart failure | costs | -12.46 |
| age_group50 to 69 | -0.15 | Heart failure | costs | -13.55 |
| age_group70 or Older | -0.19 | Heart failure | costs | -17.00 |
| log_los | 1.02 | Heart failure | costs | 176.82 |
| severityModerate | 0.03 | Kidney/UTI | charges | 2.61 |
| severityMajor | 0.08 | Kidney/UTI | charges | 8.56 |
| severityExtreme | 0.23 | Kidney/UTI | charges | 26.25 |
| age_group18 to 29 | 0.20 | Kidney/UTI | charges | 22.04 |
| age_group30 to 49 | 0.24 | Kidney/UTI | charges | 27.17 |
| age_group50 to 69 | 0.25 | Kidney/UTI | charges | 27.86 |
| age_group70 or Older | 0.21 | Kidney/UTI | charges | 23.75 |
| log_los | 0.87 | Kidney/UTI | charges | 139.33 |
| severityModerate | 0.02 | Kidney/UTI | costs | 2.09 |
| severityMajor | 0.07 | Kidney/UTI | costs | 6.91 |
| severityExtreme | 0.19 | Kidney/UTI | costs | 20.57 |
| age_group18 to 29 | 0.03 | Kidney/UTI | costs | 3.00 |
| age_group30 to 49 | 0.05 | Kidney/UTI | costs | 5.63 |
| age_group50 to 69 | 0.06 | Kidney/UTI | costs | 6.66 |
| age_group70 or Older | 0.03 | Kidney/UTI | costs | 2.67 |
| log_los | 0.97 | Kidney/UTI | costs | 164.86 |
| severityModerate | 0.06 | Respiratory infection | charges | 6.20 |
| severityMajor | 0.12 | Respiratory infection | charges | 12.44 |
| severityExtreme | 0.26 | Respiratory infection | charges | 29.69 |
| age_group18 to 29 | 0.23 | Respiratory infection | charges | 26.01 |
| age_group30 to 49 | 0.26 | Respiratory infection | charges | 29.29 |
| age_group50 to 69 | 0.28 | Respiratory infection | charges | 32.80 |
| age_group70 or Older | 0.25 | Respiratory infection | charges | 28.61 |
| log_los | 0.90 | Respiratory infection | charges | 145.72 |
| severityModerate | 0.05 | Respiratory infection | costs | 5.24 |
| severityMajor | 0.14 | Respiratory infection | costs | 15.48 |
| severityExtreme | 0.28 | Respiratory infection | costs | 32.78 |
| age_group18 to 29 | 0.08 | Respiratory infection | costs | 8.04 |
| age_group30 to 49 | 0.08 | Respiratory infection | costs | 8.34 |
| age_group50 to 69 | 0.10 | Respiratory infection | costs | 10.99 |
| age_group70 or Older | 0.07 | Respiratory infection | costs | 7.74 |
| log_los | 0.98 | Respiratory infection | costs | 166.71 |
| severityModerate | 0.07 | Sepsis | charges | 7.26 |
| severityMajor | 0.19 | Sepsis | charges | 20.41 |
| severityExtreme | 0.43 | Sepsis | charges | 53.87 |
| age_group18 to 29 | 0.17 | Sepsis | charges | 19.07 |
| age_group30 to 49 | 0.19 | Sepsis | charges | 21.03 |
| age_group50 to 69 | 0.19 | Sepsis | charges | 21.31 |
| age_group70 or Older | 0.14 | Sepsis | charges | 14.72 |
| log_los | 0.92 | Sepsis | charges | 150.58 |
| severityModerate | 0.07 | Sepsis | costs | 7.09 |
| severityMajor | 0.18 | Sepsis | costs | 19.87 |
| severityExtreme | 0.43 | Sepsis | costs | 53.11 |
| age_group18 to 29 | 0.06 | Sepsis | costs | 6.60 |
| age_group30 to 49 | 0.07 | Sepsis | costs | 7.37 |
| age_group50 to 69 | 0.07 | Sepsis | costs | 7.73 |
| age_group70 or Older | 0.02 | Sepsis | costs | 2.51 |
| log_los | 1.00 | Sepsis | costs | 171.81 |
| severityModerate | 0.03 | Stroke | charges | 2.91 |
| severityMajor | 0.06 | Stroke | charges | 5.82 |
| severityExtreme | 0.24 | Stroke | charges | 27.57 |
| age_group18 to 29 | -0.03 | Stroke | charges | -2.80 |
| age_group30 to 49 | -0.12 | Stroke | charges | -11.23 |
| age_group50 to 69 | -0.18 | Stroke | charges | -16.37 |
| age_group70 or Older | -0.24 | Stroke | charges | -21.26 |
| log_los | 0.78 | Stroke | charges | 117.22 |
| severityModerate | 0.04 | Stroke | costs | 3.85 |
| severityMajor | 0.06 | Stroke | costs | 6.60 |
| severityExtreme | 0.23 | Stroke | costs | 25.45 |
| age_group18 to 29 | -0.17 | Stroke | costs | -15.28 |
| age_group30 to 49 | -0.25 | Stroke | costs | -21.99 |
| age_group50 to 69 | -0.30 | Stroke | costs | -26.02 |
| age_group70 or Older | -0.35 | Stroke | costs | -29.75 |
| log_los | 0.92 | Stroke | costs | 149.85 |

# 6. 20-fold cross-validation: four candidate models

The 20 held-out folds are generated within each condition, using the
**same fold assignments for all models and both outcomes**. Four
specifications are compared: patient-only linear log-LOS; patient-only
with an additional 7-day spline knot; hospital + patient linear log-LOS;
hospital + patient with a knot. We report out-of-fold root mean squared
error (RMSE) on the **log-dollar** scale. Every eligible hospital has
\>=30 records, so under random folds all hospital levels are
overwhelmingly likely to remain in training data. The code nevertheless
handles unknown factor levels explicitly.

This is computationally substantial (5 conditions × 2 outcomes × 4
models × 20 fits = 800 regressions). Run the core analysis first with
`run_cv = FALSE`, then change it to `TRUE` for the final analysis.

``` r
run_cv = FALSE

cv_formulas = function(outcome) {
  y = paste0("log_", outcome)
  list(
    patient_linear = as.formula(paste(y, "~ severity + age_group + log_los")),
    patient_piecewise = as.formula(paste(y, "~ severity + age_group + log_los + los_after_7")),
    hospital_linear = as.formula(paste(y, "~ hosp_id + severity + age_group + log_los")),
    hospital_piecewise = as.formula(paste(y, "~ hosp_id + severity + age_group + log_los + los_after_7"))
  )
}

cv_one_condition = function(d, condition_name, k = 20) {
  fold = sample(rep(seq_len(k), length.out = nrow(d)))
  all_results = list()
  for (outcome in c("charges", "costs")) {
    forms = cv_formulas(outcome)
    for (j in seq_len(k)) {
      train = d[fold != j, , drop = FALSE]
      test = d[fold == j, , drop = FALSE]
      # Keep only test rows whose factor levels appeared in training.
      keep = as.character(test$hosp_id) %in% as.character(unique(train$hosp_id)) &
        as.character(test$severity) %in% as.character(unique(train$severity)) &
        as.character(test$age_group) %in% as.character(unique(train$age_group))
      test = test[keep, , drop = FALSE]
      if (nrow(test) == 0) next
      for (nm in names(forms)) {
        fit = lm(forms[[nm]], data = train)
        prediction = predict(fit, newdata = test)
        truth = test[[paste0("log_", outcome)]]
        all_results[[length(all_results) + 1]] = tibble(
          condition = condition_name, outcome = outcome, model = nm,
          fold = j, squared_error = sum((prediction - truth)^2),
          n_test = length(truth)
        )
      }
    }
  }
  bind_rows(all_results)
}

if (run_cv) {
  set.seed(8105)
  cv_details = purrr::imap_dfr(condition_data, cv_one_condition)
  cv_summary = cv_details |>
    group_by(condition, outcome, model) |>
    summarize(rmse_log = sqrt(sum(squared_error) / sum(n_test)),
              n_test = sum(n_test), .groups = "drop")
  write_csv(cv_summary, "data/q2_cv_summary.csv")
  print(knitr::kable(cv_summary, digits = 3))
} else {
  cat("CV not run. Set run_cv = TRUE when ready for the final 20-fold analysis.\n")
}
```

    ## CV not run. Set run_cv = TRUE when ready for the final 20-fold analysis.

# 7. Output and quality checks

``` r
stopifnot(!anyDuplicated(hospital_adjusted[c("condition", "hosp_id")]))
stopifnot(all(is.finite(hospital_adjusted$charges_adjusted)))
stopifnot(all(is.finite(hospital_adjusted$costs_adjusted)))
stopifnot(all(hospital_adjusted$charges_adjusted > 0))
stopifnot(all(hospital_adjusted$costs_adjusted > 0))

cat("Saved: data/hospital_adjusted.csv\n")
```

    ## Saved: data/hospital_adjusted.csv

``` r
cat("Rows:", nrow(hospital_adjusted), "\n")
```

    ## Rows: 753

``` r
print(names(hospital_adjusted))
```

    ##  [1] "condition"          "hosp_id"            "facility_name"     
    ##  [4] "n"                  "ownership"          "region"            
    ##  [7] "median_charges"     "median_costs"       "charges_unadjusted"
    ## [10] "charges_adjusted"   "costs_unadjusted"   "costs_adjusted"

# Discussion / limitations

The results quantify how hospital-level variation in charges and
estimated costs changes after statistical adjustment for available
patient characteristics. They do not establish why hospitals charge
differently. Important unmeasured factors include clinical complexity
beyond APR-DRG severity, procedures, teaching status, service intensity,
payer arrangements, and regional prices. Adjustment for length of stay
may also remove variation associated with hospital care practices. Our
log-linear scores describe standardized geometric mean amounts, while Q1
reports raw medians. Hospital fixed effects provide descriptive adjusted
comparisons, not a causal ranking of hospitals.
