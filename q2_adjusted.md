Q2: Hospital Differences After Patient Case-Mix Adjustment
================
Yulin Zhu

# Research question

How much of the variation in hospital charges and costs remains after
adjusting for patient severity, age group, and length of stay? We
examine this question separately for five conditions.

# 1. Setup and shared eligibility rules

``` r
library(tidyverse)
library(modelr)

knitr::opts_chunk$set(
  fig.width = 9,
  fig.height = 5,
  message = FALSE,
  warning = FALSE
)

theme_set(theme_minimal())
set.seed(8105)

dir.create("data", showWarnings = FALSE)

sparcs_clean = read_csv(
  "data/sparcs_clean.csv",
  col_types = cols(
    severity = col_factor(
      levels = c("Minor", "Moderate", "Major", "Extreme")
    ),
    ownership = col_factor(
      levels = c("Nonprofit", "Public")
    ),
    condition = col_factor(
      levels = c(
        "Heart failure",
        "Respiratory infection",
        "Stroke",
        "Sepsis",
        "Kidney/UTI"
      )
    ),
    age_group = col_factor(
      levels = c(
        "0 to 17",
        "18 to 29",
        "30 to 49",
        "50 to 69",
        "70 or Older"
      )
    )
  )
)

base_stays = sparcs_clean |>
  filter(!is.na(costs), costs >= 500) |>
  add_count(condition, hosp_id, name = "hospital_volume") |>
  filter(hospital_volume >= 30) |>
  filter(
    !is.na(condition),
    !is.na(hosp_id),
    !is.na(charges),
    charges > 0,
    !is.na(severity),
    !is.na(age_group),
    !is.na(los),
    los >= 0
  ) |>
  mutate(
    hosp_id = factor(hosp_id),
    los_sp = (los > 6) * (los - 6),
    region = if_else(
      hospital_service_area == "New York City",
      "NYC",
      "Rest of state"
    ),
    log_charges = log(charges),
    log_costs = log(costs)
  )

base_stays |>
  group_by(condition) |>
  summarize(
    stays = n(),
    hospitals = n_distinct(hosp_id),
    .groups = "drop"
  ) |>
  knitr::kable()
```

| condition             |  stays | hospitals |
|:----------------------|-------:|----------:|
| Heart failure         |  59327 |       159 |
| Respiratory infection |  34603 |       156 |
| Stroke                |  26048 |       126 |
| Sepsis                | 130829 |       164 |
| Kidney/UTI            |  29740 |       148 |

We follow the same eligibility rules as Q1. We exclude stays with costs
below \$500 and hospital-condition groups with fewer than 30 eligible
stays. We also remove observations with missing model variables.

# 2. Regression models

For each condition, we fit three models for log charges and log costs:

- M0: hospital only.
- M1: patient severity, age group, and length of stay.
- M2: hospital and patient characteristics.

We use a piecewise linear term for length of stay with a knot at 6 days,
consistent with the other parts of our project.

``` r
fit_one = function(d, outcome) {

  if (outcome == "charges") {

    m0 = lm(
      log_charges ~ hosp_id,
      data = d
    )

    m1 = lm(
      log_charges ~ severity + age_group + los + los_sp,
      data = d
    )

    m2 = lm(
      log_charges ~ hosp_id + severity + age_group + los + los_sp,
      data = d
    )

  } else {

    m0 = lm(
      log_costs ~ hosp_id,
      data = d
    )

    m1 = lm(
      log_costs ~ severity + age_group + los + los_sp,
      data = d
    )

    m2 = lm(
      log_costs ~ hosp_id + severity + age_group + los + los_sp,
      data = d
    )
  }

  list(m0 = m0, m1 = m1, m2 = m2)
}

# [not in class] Split data and remove unused factor levels.
condition_data = split(
  base_stays,
  as.character(base_stays$condition),
  drop = TRUE
) |>
  map(droplevels)

# [not in class] Use imap to retain condition names.
model_fits = purrr::imap(
  condition_data,
  function(d, condition_name) {

    list(
      charges = fit_one(d, "charges"),
      costs = fit_one(d, "costs")
    )
  }
)

# [not in class] Use imap_dfr to combine named model results.
model_summary = purrr::imap_dfr(
  model_fits,
  function(by_outcome, condition_name) {

    purrr::imap_dfr(
      by_outcome,
      function(models, outcome) {

        purrr::imap_dfr(
          models,
          function(fit, name) {

            tibble(
              condition = condition_name,
              outcome = outcome,
              model = name,
              n_stays = nobs(fit),
              r_squared = summary(fit)$r.squared,
              adjusted_r_squared = summary(fit)$adj.r.squared,
              residual_sd = summary(fit)$sigma
            )
          }
        )
      }
    )
  }
)

model_summary |>
  arrange(condition, outcome, model) |>
  knitr::kable(digits = 3)
```

| condition | outcome | model | n_stays | r_squared | adjusted_r_squared | residual_sd |
|:---|:---|:---|---:|---:|---:|---:|
| Heart failure | charges | m0 | 59327 | 0.466 | 0.465 | 0.657 |
| Heart failure | charges | m1 | 59327 | 0.507 | 0.507 | 0.631 |
| Heart failure | charges | m2 | 59327 | 0.906 | 0.906 | 0.276 |
| Heart failure | costs | m0 | 59327 | 0.337 | 0.335 | 0.709 |
| Heart failure | costs | m1 | 59327 | 0.604 | 0.604 | 0.548 |
| Heart failure | costs | m2 | 59327 | 0.883 | 0.883 | 0.297 |
| Kidney/UTI | charges | m0 | 29740 | 0.474 | 0.471 | 0.583 |
| Kidney/UTI | charges | m1 | 29740 | 0.429 | 0.428 | 0.606 |
| Kidney/UTI | charges | m2 | 29740 | 0.877 | 0.876 | 0.282 |
| Kidney/UTI | costs | m0 | 29740 | 0.364 | 0.361 | 0.626 |
| Kidney/UTI | costs | m1 | 29740 | 0.550 | 0.550 | 0.526 |
| Kidney/UTI | costs | m2 | 29740 | 0.866 | 0.866 | 0.287 |
| Respiratory infection | charges | m0 | 34603 | 0.416 | 0.413 | 0.663 |
| Respiratory infection | charges | m1 | 34603 | 0.459 | 0.459 | 0.637 |
| Respiratory infection | charges | m2 | 34603 | 0.879 | 0.878 | 0.302 |
| Respiratory infection | costs | m0 | 34603 | 0.264 | 0.261 | 0.713 |
| Respiratory infection | costs | m1 | 34603 | 0.595 | 0.595 | 0.528 |
| Respiratory infection | costs | m2 | 34603 | 0.848 | 0.847 | 0.324 |
| Sepsis | charges | m0 | 130829 | 0.371 | 0.370 | 0.757 |
| Sepsis | charges | m1 | 130829 | 0.560 | 0.560 | 0.633 |
| Sepsis | charges | m2 | 130829 | 0.880 | 0.879 | 0.331 |
| Sepsis | costs | m0 | 130829 | 0.256 | 0.255 | 0.812 |
| Sepsis | costs | m1 | 130829 | 0.666 | 0.666 | 0.543 |
| Sepsis | costs | m2 | 130829 | 0.860 | 0.860 | 0.352 |
| Stroke | charges | m0 | 26048 | 0.464 | 0.462 | 0.612 |
| Stroke | charges | m1 | 26048 | 0.431 | 0.431 | 0.629 |
| Stroke | charges | m2 | 26048 | 0.847 | 0.846 | 0.327 |
| Stroke | costs | m0 | 26048 | 0.304 | 0.301 | 0.705 |
| Stroke | costs | m1 | 26048 | 0.570 | 0.570 | 0.553 |
| Stroke | costs | m2 | 26048 | 0.814 | 0.813 | 0.364 |

# 3. Nested-model ANOVA

We compare M1 and M2 using an F-test to examine whether adding hospital
identity improves model fit after adjusting for patient characteristics.

``` r
# [not in class] Use imap_dfr to combine ANOVA results.
anova_results = purrr::imap_dfr(
  model_fits,
  function(by_outcome, condition_name) {

    purrr::imap_dfr(
      by_outcome,
      function(models, outcome) {

        test = anova(models$m1, models$m2)

        tibble(
          condition = condition_name,
          outcome = outcome,
          df_added = test$Df[2],
          f_statistic = test$F[2],
          p_value = test$`Pr(>F)`[2],
          r2_patient_only = summary(models$m1)$r.squared,
          r2_with_hospital = summary(models$m2)$r.squared,
          delta_r2 =
            summary(models$m2)$r.squared -
            summary(models$m1)$r.squared
        )
      }
    )
  }
)

anova_results |>
  mutate(
    p_value = format.pval(p_value, digits = 3, eps = 0.001)
  ) |>
  knitr::kable(digits = 4)
```

| condition | outcome | df_added | f_statistic | p_value | r2_patient_only | r2_with_hospital | delta_r2 |
|:---|:---|---:|---:|:---|---:|---:|---:|
| Heart failure | charges | 158 | 1595.0427 | \<0.001 | 0.5070 | 0.9063 | 0.3993 |
| Heart failure | costs | 158 | 898.2913 | \<0.001 | 0.6037 | 0.8834 | 0.2797 |
| Kidney/UTI | charges | 147 | 733.0866 | \<0.001 | 0.4287 | 0.8769 | 0.4483 |
| Kidney/UTI | costs | 147 | 476.0066 | \<0.001 | 0.5500 | 0.8663 | 0.3163 |
| Respiratory infection | charges | 155 | 769.2011 | \<0.001 | 0.4590 | 0.8788 | 0.4198 |
| Respiratory infection | costs | 155 | 370.4803 | \<0.001 | 0.5948 | 0.8481 | 0.2533 |
| Sepsis | charges | 163 | 2130.9040 | \<0.001 | 0.5597 | 0.8796 | 0.3200 |
| Sepsis | costs | 163 | 1113.7343 | \<0.001 | 0.6664 | 0.8604 | 0.1940 |
| Stroke | charges | 125 | 564.9998 | \<0.001 | 0.4309 | 0.8472 | 0.4164 |
| Stroke | costs | 125 | 271.9325 | \<0.001 | 0.5699 | 0.8140 | 0.2440 |

A larger R-squared and a small p-value suggest that hospital identity
provides additional information beyond the included patient
characteristics.

# 4. Adjusted hospital scores and before/after gaps

We calculate adjusted hospital scores using the same patient mix for
every hospital. We then compare the P90/P10 ratios before and after
adjustment.

A smaller P90/P10 ratio indicates less variation between hospitals.

``` r
# [not in class] Model-based standardization to a common patient mix.
score_hospitals = function(d, fits, outcome, condition_name) {

  hospitals = tibble(
    hosp_id = levels(d$hosp_id)
  )

  first_hospital = levels(d$hosp_id)[1]

  common_patients = d

  common_patients$hosp_id = factor(
    first_hospital,
    levels = levels(d$hosp_id)
  )

  common_average = mean(
    predict(fits$m2, newdata = common_patients)
  )

  one_patient = common_patients[1, , drop = FALSE]

  offset = common_average -
    as.numeric(
      predict(fits$m2, newdata = one_patient)
    )

  hospital_reference = one_patient[
    rep(1, nrow(hospitals)), ,
    drop = FALSE
  ]

  hospital_reference$hosp_id = factor(
    hospitals$hosp_id,
    levels = levels(d$hosp_id)
  )

  hospitals |>
    mutate(
      unadjusted = exp(
        as.numeric(
          predict(fits$m0, newdata = hospital_reference)
        )
      ),
      adjusted = exp(
        as.numeric(
          predict(fits$m2, newdata = hospital_reference)
        ) + offset
      ),
      outcome = outcome,
      condition = condition_name
    )
}

# [not in class] Combine standardized scores across conditions.
hospital_scores_long = purrr::imap_dfr(
  model_fits,
  function(by_outcome, condition_name) {

    d = condition_data[[condition_name]]

    purrr::imap_dfr(
      by_outcome,
      function(models, outcome) {

        score_hospitals(
          d,
          models,
          outcome,
          condition_name
        )
      }
    )
  }
)

hospital_scores = hospital_scores_long |>
  pivot_wider(
    names_from = outcome,
    values_from = c(unadjusted, adjusted),
    names_glue = "{outcome}_{.value}"
  ) |>
  mutate(
    hosp_id = as.numeric(as.character(hosp_id))
  )

q1_hospitals = read_csv(
  "data/hospital_medians.csv",
  show_col_types = FALSE
) |>
  filter(enough_cases) |>
  distinct(condition, hosp_id, .keep_all = TRUE) |>
  select(
    condition,
    hosp_id,
    facility_name,
    n,
    ownership,
    region,
    median_charges,
    median_costs
  )

hospital_adjusted = hospital_scores |>
  left_join(
    q1_hospitals,
    by = c("condition", "hosp_id")
  ) |>
  select(
    condition,
    hosp_id,
    facility_name,
    n,
    ownership,
    region,
    median_charges,
    median_costs,
    charges_unadjusted,
    charges_adjusted,
    costs_unadjusted,
    costs_adjusted
  ) |>
  arrange(condition, hosp_id)

write_csv(
  hospital_adjusted,
  "data/hospital_adjusted.csv"
)

ratio90_10 = function(x) {

  as.numeric(
    quantile(x, 0.9, na.rm = TRUE) /
    quantile(x, 0.1, na.rm = TRUE)
  )
}

gap_summary = hospital_scores_long |>
  group_by(condition, outcome) |>
  summarize(
    n_hospitals = n(),
    p90_p10_before = ratio90_10(unadjusted),
    p90_p10_after = ratio90_10(adjusted),
    percent_gap_reduction =
      100 * (p90_p10_before - p90_p10_after) /
      p90_p10_before,
    .groups = "drop"
  )

gap_summary |>
  knitr::kable(digits = 2)
```

| condition | outcome | n_hospitals | p90_p10_before | p90_p10_after | percent_gap_reduction |
|:---|:---|---:|---:|---:|---:|
| Heart failure | charges | 159 | 5.66 | 4.68 | 17.26 |
| Heart failure | costs | 159 | 4.06 | 3.46 | 14.81 |
| Kidney/UTI | charges | 148 | 5.02 | 4.48 | 10.61 |
| Kidney/UTI | costs | 148 | 3.70 | 3.32 | 10.17 |
| Respiratory infection | charges | 156 | 4.76 | 4.42 | 7.10 |
| Respiratory infection | costs | 156 | 3.37 | 2.96 | 12.25 |
| Sepsis | charges | 164 | 5.98 | 4.68 | 21.76 |
| Sepsis | costs | 164 | 4.07 | 3.11 | 23.55 |
| Stroke | charges | 126 | 4.72 | 3.76 | 20.31 |
| Stroke | costs | 126 | 4.19 | 3.07 | 26.84 |

Both the unadjusted and adjusted hospital scores are based on geometric
means. These scores differ from the raw hospital medians reported in Q1.

``` r
gap_summary |>
  select(
    condition,
    outcome,
    Before = p90_p10_before,
    After = p90_p10_after
  ) |>
  pivot_longer(
    c(Before, After),
    names_to = "adjustment",
    values_to = "ratio"
  ) |>
  mutate(
    adjustment = factor(
      adjustment,
      levels = c("Before", "After")
    )
  ) |>
  ggplot(
    aes(
      x = condition,
      y = ratio,
      fill = adjustment
    )
  ) +
  geom_col(position = "dodge") +
  facet_wrap(~ outcome) +
  labs(
    title = "Hospital differences before and after adjustment",
    subtitle = "P90/P10 ratios based on geometric mean hospital scores",
    x = NULL,
    y = "P90/P10",
    fill = "Adjustment"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )
```

![](q2_adjusted_files/figure-gfm/gap-plot-1.png)<!-- -->

# 5. Patient predictors

We examine how patient severity, age group, and length of stay are
associated with charges and costs.

Since the outcomes are log-transformed, we convert the regression
coefficients into percentage differences.

``` r
# [not in class] Combine coefficients from named model lists.
patient_coefficients = purrr::imap_dfr(
  model_fits,
  function(by_outcome, condition_name) {

    purrr::imap_dfr(
      by_outcome,
      function(models, outcome) {

        broom::tidy(models$m2, conf.int = TRUE) |>
          filter(
            str_detect(term, "^(severity|age_group|los)")
          ) |>
          mutate(
            condition = condition_name,
            outcome = outcome,
            percent_difference =
              100 * (exp(estimate) - 1)
          ) |>
          select(
            condition,
            outcome,
            term,
            estimate,
            conf_low = conf.low,
            conf_high = conf.high,
            percent_difference
          )
      }
    )
  }
)

write_csv(patient_coefficients, "data/q2_coefficients.csv")

patient_coefficients |>
  knitr::kable(digits = 2)
```

| condition | outcome | term | estimate | conf_low | conf_high | percent_difference |
|:---|:---|:---|---:|---:|---:|---:|
| Heart failure | charges | severityModerate | 0.05 | 0.04 | 0.06 | 5.33 |
| Heart failure | charges | severityMajor | 0.15 | 0.14 | 0.16 | 16.03 |
| Heart failure | charges | severityExtreme | 0.31 | 0.30 | 0.32 | 35.98 |
| Heart failure | charges | age_group18 to 29 | -0.07 | -0.16 | 0.03 | -6.42 |
| Heart failure | charges | age_group30 to 49 | -0.07 | -0.15 | 0.02 | -6.36 |
| Heart failure | charges | age_group50 to 69 | -0.07 | -0.15 | 0.01 | -6.86 |
| Heart failure | charges | age_group70 or Older | -0.11 | -0.19 | -0.02 | -10.28 |
| Heart failure | charges | los | 0.24 | 0.24 | 0.24 | 26.86 |
| Heart failure | charges | los_sp | -0.19 | -0.19 | -0.19 | -17.21 |
| Heart failure | costs | severityModerate | 0.05 | 0.04 | 0.06 | 5.53 |
| Heart failure | costs | severityMajor | 0.15 | 0.14 | 0.16 | 15.94 |
| Heart failure | costs | severityExtreme | 0.30 | 0.29 | 0.32 | 35.56 |
| Heart failure | costs | age_group18 to 29 | -0.13 | -0.23 | -0.03 | -12.06 |
| Heart failure | costs | age_group30 to 49 | -0.12 | -0.21 | -0.03 | -11.28 |
| Heart failure | costs | age_group50 to 69 | -0.13 | -0.22 | -0.04 | -11.93 |
| Heart failure | costs | age_group70 or Older | -0.17 | -0.26 | -0.08 | -15.30 |
| Heart failure | costs | los | 0.27 | 0.26 | 0.27 | 30.37 |
| Heart failure | costs | los_sp | -0.21 | -0.22 | -0.21 | -19.31 |
| Kidney/UTI | charges | severityModerate | 0.04 | 0.03 | 0.05 | 3.69 |
| Kidney/UTI | charges | severityMajor | 0.11 | 0.09 | 0.12 | 11.17 |
| Kidney/UTI | charges | severityExtreme | 0.29 | 0.27 | 0.31 | 34.05 |
| Kidney/UTI | charges | age_group18 to 29 | 0.18 | 0.16 | 0.20 | 19.73 |
| Kidney/UTI | charges | age_group30 to 49 | 0.22 | 0.20 | 0.24 | 25.11 |
| Kidney/UTI | charges | age_group50 to 69 | 0.24 | 0.22 | 0.26 | 26.73 |
| Kidney/UTI | charges | age_group70 or Older | 0.21 | 0.19 | 0.22 | 22.89 |
| Kidney/UTI | charges | los | 0.22 | 0.22 | 0.23 | 25.17 |
| Kidney/UTI | charges | los_sp | -0.18 | -0.19 | -0.18 | -16.73 |
| Kidney/UTI | costs | severityModerate | 0.03 | 0.02 | 0.04 | 2.99 |
| Kidney/UTI | costs | severityMajor | 0.09 | 0.08 | 0.10 | 9.40 |
| Kidney/UTI | costs | severityExtreme | 0.26 | 0.24 | 0.28 | 29.34 |
| Kidney/UTI | costs | age_group18 to 29 | 0.01 | -0.02 | 0.03 | 0.91 |
| Kidney/UTI | costs | age_group30 to 49 | 0.04 | 0.02 | 0.06 | 3.72 |
| Kidney/UTI | costs | age_group50 to 69 | 0.05 | 0.03 | 0.07 | 5.54 |
| Kidney/UTI | costs | age_group70 or Older | 0.02 | 0.00 | 0.04 | 1.68 |
| Kidney/UTI | costs | los | 0.26 | 0.25 | 0.26 | 29.14 |
| Kidney/UTI | costs | los_sp | -0.21 | -0.21 | -0.21 | -19.13 |
| Respiratory infection | charges | severityModerate | 0.06 | 0.03 | 0.08 | 5.68 |
| Respiratory infection | charges | severityMajor | 0.12 | 0.09 | 0.14 | 12.28 |
| Respiratory infection | charges | severityExtreme | 0.28 | 0.25 | 0.31 | 32.32 |
| Respiratory infection | charges | age_group18 to 29 | 0.24 | 0.21 | 0.27 | 26.92 |
| Respiratory infection | charges | age_group30 to 49 | 0.26 | 0.24 | 0.28 | 29.89 |
| Respiratory infection | charges | age_group50 to 69 | 0.29 | 0.27 | 0.31 | 34.14 |
| Respiratory infection | charges | age_group70 or Older | 0.27 | 0.25 | 0.29 | 30.97 |
| Respiratory infection | charges | los | 0.24 | 0.24 | 0.24 | 26.82 |
| Respiratory infection | charges | los_sp | -0.20 | -0.20 | -0.19 | -17.76 |
| Respiratory infection | costs | severityModerate | 0.04 | 0.01 | 0.07 | 4.44 |
| Respiratory infection | costs | severityMajor | 0.14 | 0.11 | 0.17 | 15.02 |
| Respiratory infection | costs | severityExtreme | 0.30 | 0.27 | 0.33 | 35.33 |
| Respiratory infection | costs | age_group18 to 29 | 0.08 | 0.05 | 0.12 | 8.77 |
| Respiratory infection | costs | age_group30 to 49 | 0.08 | 0.06 | 0.11 | 8.54 |
| Respiratory infection | costs | age_group50 to 69 | 0.11 | 0.09 | 0.13 | 11.67 |
| Respiratory infection | costs | age_group70 or Older | 0.09 | 0.07 | 0.11 | 9.16 |
| Respiratory infection | costs | los | 0.27 | 0.26 | 0.27 | 30.48 |
| Respiratory infection | costs | los_sp | -0.22 | -0.22 | -0.22 | -19.95 |
| Sepsis | charges | severityModerate | 0.07 | 0.06 | 0.08 | 7.21 |
| Sepsis | charges | severityMajor | 0.20 | 0.19 | 0.21 | 21.81 |
| Sepsis | charges | severityExtreme | 0.47 | 0.46 | 0.48 | 59.58 |
| Sepsis | charges | age_group18 to 29 | 0.18 | 0.16 | 0.20 | 19.75 |
| Sepsis | charges | age_group30 to 49 | 0.20 | 0.18 | 0.21 | 21.72 |
| Sepsis | charges | age_group50 to 69 | 0.20 | 0.19 | 0.22 | 22.75 |
| Sepsis | charges | age_group70 or Older | 0.15 | 0.13 | 0.16 | 15.96 |
| Sepsis | charges | los | 0.24 | 0.24 | 0.24 | 26.88 |
| Sepsis | charges | los_sp | -0.19 | -0.19 | -0.19 | -17.57 |
| Sepsis | costs | severityModerate | 0.06 | 0.05 | 0.07 | 6.47 |
| Sepsis | costs | severityMajor | 0.18 | 0.17 | 0.20 | 20.22 |
| Sepsis | costs | severityExtreme | 0.46 | 0.45 | 0.47 | 58.42 |
| Sepsis | costs | age_group18 to 29 | 0.07 | 0.05 | 0.09 | 7.21 |
| Sepsis | costs | age_group30 to 49 | 0.08 | 0.06 | 0.09 | 7.86 |
| Sepsis | costs | age_group50 to 69 | 0.08 | 0.07 | 0.10 | 8.72 |
| Sepsis | costs | age_group70 or Older | 0.03 | 0.01 | 0.05 | 3.14 |
| Sepsis | costs | los | 0.27 | 0.27 | 0.27 | 30.87 |
| Sepsis | costs | los_sp | -0.22 | -0.22 | -0.22 | -19.96 |
| Stroke | charges | severityModerate | 0.04 | 0.03 | 0.05 | 4.24 |
| Stroke | charges | severityMajor | 0.09 | 0.08 | 0.11 | 9.57 |
| Stroke | charges | severityExtreme | 0.31 | 0.29 | 0.33 | 36.10 |
| Stroke | charges | age_group18 to 29 | -0.04 | -0.17 | 0.09 | -3.67 |
| Stroke | charges | age_group30 to 49 | -0.13 | -0.25 | 0.00 | -11.75 |
| Stroke | charges | age_group50 to 69 | -0.18 | -0.30 | -0.06 | -16.36 |
| Stroke | charges | age_group70 or Older | -0.23 | -0.35 | -0.12 | -20.89 |
| Stroke | charges | los | 0.20 | 0.20 | 0.20 | 22.17 |
| Stroke | charges | los_sp | -0.16 | -0.17 | -0.16 | -15.08 |
| Stroke | costs | severityModerate | 0.04 | 0.03 | 0.06 | 4.47 |
| Stroke | costs | severityMajor | 0.09 | 0.08 | 0.11 | 9.83 |
| Stroke | costs | severityExtreme | 0.31 | 0.29 | 0.33 | 35.93 |
| Stroke | costs | age_group18 to 29 | -0.17 | -0.32 | -0.03 | -16.00 |
| Stroke | costs | age_group30 to 49 | -0.25 | -0.38 | -0.12 | -22.07 |
| Stroke | costs | age_group50 to 69 | -0.30 | -0.43 | -0.16 | -25.62 |
| Stroke | costs | age_group70 or Older | -0.35 | -0.48 | -0.21 | -29.25 |
| Stroke | costs | los | 0.25 | 0.24 | 0.25 | 28.11 |
| Stroke | costs | los_sp | -0.21 | -0.21 | -0.21 | -18.82 |

For length of stay, we calculate the percentage change per additional
hospital day before and after the 6-day knot.

``` r
# [not in class] Combine LOS and spline coefficients.
los_summary = purrr::imap_dfr(
  model_fits,
  function(by_outcome, condition_name) {

    purrr::imap_dfr(
      by_outcome,
      function(models, outcome) {

        b = coef(models$m2)

        tibble(
          condition = condition_name,
          outcome = outcome,
          per_day_through_6_pct =
            100 * (exp(b["los"]) - 1),
          per_day_after_6_pct =
            100 * (exp(b["los"] + b["los_sp"]) - 1)
        )
      }
    )
  }
)

los_summary |>
  knitr::kable(digits = 2)
```

| condition             | outcome | per_day_through_6_pct | per_day_after_6_pct |
|:----------------------|:--------|----------------------:|--------------------:|
| Heart failure         | charges |                 26.86 |                5.03 |
| Heart failure         | costs   |                 30.37 |                5.20 |
| Kidney/UTI            | charges |                 25.17 |                4.23 |
| Kidney/UTI            | costs   |                 29.14 |                4.43 |
| Respiratory infection | charges |                 26.82 |                4.30 |
| Respiratory infection | costs   |                 30.48 |                4.44 |
| Sepsis                | charges |                 26.88 |                4.59 |
| Sepsis                | costs   |                 30.87 |                4.75 |
| Stroke                | charges |                 22.17 |                3.75 |
| Stroke                | costs   |                 28.11 |                3.99 |

The LOS coefficient represents the association per additional day
through day 6. After day 6, we use the sum of the LOS and spline
coefficients.

# 6. Cross-validation

We use 20 repeated Monte Carlo cross-validation splits with 80% of the
observations for training and 20% for testing.

We compare four models:

- Patient characteristics with linear LOS.
- Patient characteristics with piecewise LOS.
- Hospital and patient characteristics with linear LOS.
- Hospital and patient characteristics with piecewise LOS.

All models use the same train/test splits within each condition. We
compare their RMSE on the log scale.

``` r
set.seed(8105)

cv_one_condition = function(d) {

  cv_df = crossv_mc(
    d,
    n = 20,
    test = 0.2
  ) |>
    mutate(
      train = map(train, as_tibble),
      test = map(test, as_tibble)
    ) |>
    mutate(
      # [not in class] Remove test observations with unseen factor levels.
      test = map2(
        train,
        test,
        function(train_df, test_df) {

          test_df |>
            filter(
              hosp_id %in% train_df$hosp_id,
              severity %in% train_df$severity,
              age_group %in% train_df$age_group
            )
        }
      )
    )

  cv_df |>
    mutate(
      charges_patient_linear = map(
        train,
        function(df) {
          lm(
            log_charges ~ severity + age_group + los,
            data = df
          )
        }
      ),

      charges_patient_piecewise = map(
        train,
        function(df) {
          lm(
            log_charges ~ severity + age_group + los + los_sp,
            data = df
          )
        }
      ),

      charges_hospital_linear = map(
        train,
        function(df) {
          lm(
            log_charges ~ hosp_id + severity + age_group + los,
            data = df
          )
        }
      ),

      charges_hospital_piecewise = map(
        train,
        function(df) {
          lm(
            log_charges ~ hosp_id + severity + age_group + los + los_sp,
            data = df
          )
        }
      )
    ) |>
    mutate(
      rmse_charges_patient_linear =
        map2_dbl(charges_patient_linear, test, rmse),

      rmse_charges_patient_piecewise =
        map2_dbl(charges_patient_piecewise, test, rmse),

      rmse_charges_hospital_linear =
        map2_dbl(charges_hospital_linear, test, rmse),

      rmse_charges_hospital_piecewise =
        map2_dbl(charges_hospital_piecewise, test, rmse)
    ) |>
    select(
      train,
      test,
      starts_with("rmse_")
    ) |>
    mutate(
      costs_patient_linear = map(
        train,
        function(df) {
          lm(
            log_costs ~ severity + age_group + los,
            data = df
          )
        }
      ),

      costs_patient_piecewise = map(
        train,
        function(df) {
          lm(
            log_costs ~ severity + age_group + los + los_sp,
            data = df
          )
        }
      ),

      costs_hospital_linear = map(
        train,
        function(df) {
          lm(
            log_costs ~ hosp_id + severity + age_group + los,
            data = df
          )
        }
      ),

      costs_hospital_piecewise = map(
        train,
        function(df) {
          lm(
            log_costs ~ hosp_id + severity + age_group + los + los_sp,
            data = df
          )
        }
      )
    ) |>
    mutate(
      rmse_costs_patient_linear =
        map2_dbl(costs_patient_linear, test, rmse),

      rmse_costs_patient_piecewise =
        map2_dbl(costs_patient_piecewise, test, rmse),

      rmse_costs_hospital_linear =
        map2_dbl(costs_hospital_linear, test, rmse),

      rmse_costs_hospital_piecewise =
        map2_dbl(costs_hospital_piecewise, test, rmse)
    ) |>
    select(starts_with("rmse_")) |>
    pivot_longer(
      everything(),
      names_to = c("outcome", "model"),
      names_pattern = "rmse_(charges|costs)_(.*)",
      values_to = "rmse_log"
    )
}

cv_results = base_stays |>
  nest(data = -condition) |>
  mutate(
    results = map(data, cv_one_condition)
  ) |>
  select(condition, results) |>
  unnest(results)

cv_summary = cv_results |>
  group_by(condition, outcome, model) |>
  summarize(
    rmse_log = mean(rmse_log),
    .groups = "drop"
  ) |>
  arrange(condition, outcome, rmse_log)

cv_summary |>
  knitr::kable(digits = 3)
```

| condition             | outcome | model              | rmse_log |
|:----------------------|:--------|:-------------------|---------:|
| Heart failure         | charges | hospital_piecewise |    0.276 |
| Heart failure         | charges | hospital_linear    |    0.375 |
| Heart failure         | charges | patient_piecewise  |    0.631 |
| Heart failure         | charges | patient_linear     |    0.689 |
| Heart failure         | costs   | hospital_piecewise |    0.298 |
| Heart failure         | costs   | hospital_linear    |    0.415 |
| Heart failure         | costs   | patient_piecewise  |    0.547 |
| Heart failure         | costs   | patient_linear     |    0.623 |
| Respiratory infection | charges | hospital_piecewise |    0.303 |
| Respiratory infection | charges | hospital_linear    |    0.409 |
| Respiratory infection | charges | patient_piecewise  |    0.635 |
| Respiratory infection | charges | patient_linear     |    0.693 |
| Respiratory infection | costs   | hospital_piecewise |    0.324 |
| Respiratory infection | costs   | hospital_linear    |    0.451 |
| Respiratory infection | costs   | patient_piecewise  |    0.527 |
| Respiratory infection | costs   | patient_linear     |    0.616 |
| Stroke                | charges | hospital_piecewise |    0.327 |
| Stroke                | charges | hospital_linear    |    0.401 |
| Stroke                | charges | patient_piecewise  |    0.631 |
| Stroke                | charges | patient_linear     |    0.676 |
| Stroke                | costs   | hospital_piecewise |    0.366 |
| Stroke                | costs   | hospital_linear    |    0.469 |
| Stroke                | costs   | patient_piecewise  |    0.553 |
| Stroke                | costs   | patient_linear     |    0.630 |
| Sepsis                | charges | hospital_piecewise |    0.332 |
| Sepsis                | charges | hospital_linear    |    0.426 |
| Sepsis                | charges | patient_piecewise  |    0.634 |
| Sepsis                | charges | patient_linear     |    0.692 |
| Sepsis                | costs   | hospital_piecewise |    0.352 |
| Sepsis                | costs   | hospital_linear    |    0.467 |
| Sepsis                | costs   | patient_piecewise  |    0.543 |
| Sepsis                | costs   | patient_linear     |    0.625 |
| Kidney/UTI            | charges | hospital_piecewise |    0.282 |
| Kidney/UTI            | charges | hospital_linear    |    0.374 |
| Kidney/UTI            | charges | patient_piecewise  |    0.605 |
| Kidney/UTI            | charges | patient_linear     |    0.652 |
| Kidney/UTI            | costs   | hospital_piecewise |    0.288 |
| Kidney/UTI            | costs   | hospital_linear    |    0.405 |
| Kidney/UTI            | costs   | patient_piecewise  |    0.526 |
| Kidney/UTI            | costs   | patient_linear     |    0.595 |

``` r
write_csv(
  cv_summary,
  "data/q2_cv_summary.csv"
)
```

A lower RMSE indicates better prediction of held-out observations. This
analysis evaluates prediction for hospitals represented in the training
data rather than completely new hospitals.

``` r
cv_results |>
  mutate(
    model = factor(
      model,
      levels = c(
        "patient_linear",
        "patient_piecewise",
        "hospital_linear",
        "hospital_piecewise"
      ),
      labels = c(
        "Patient linear",
        "Patient piecewise",
        "Hospital linear",
        "Hospital piecewise"
      )
    )
  ) |>
  ggplot(
    aes(
      x = model,
      y = rmse_log,
      fill = model
    )
  ) +
  geom_boxplot() +
  facet_grid(
    outcome ~ condition,
    scales = "free_y"
  ) +
  labs(
    title = "Cross-validation RMSE across four models",
    x = NULL,
    y = "RMSE (log scale)"
  ) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    legend.position = "none"
  )
```

![](q2_adjusted_files/figure-gfm/cv-plot-1.png)<!-- -->

``` r
cv_summary |>
  group_by(condition, outcome) |>
  slice_min(
    order_by = rmse_log,
    n = 1,
    with_ties = FALSE
  ) |>
  ungroup() |>
  knitr::kable(digits = 3)
```

| condition             | outcome | model              | rmse_log |
|:----------------------|:--------|:-------------------|---------:|
| Heart failure         | charges | hospital_piecewise |    0.276 |
| Heart failure         | costs   | hospital_piecewise |    0.298 |
| Respiratory infection | charges | hospital_piecewise |    0.303 |
| Respiratory infection | costs   | hospital_piecewise |    0.324 |
| Stroke                | charges | hospital_piecewise |    0.327 |
| Stroke                | costs   | hospital_piecewise |    0.366 |
| Sepsis                | charges | hospital_piecewise |    0.332 |
| Sepsis                | costs   | hospital_piecewise |    0.352 |
| Kidney/UTI            | charges | hospital_piecewise |    0.282 |
| Kidney/UTI            | costs   | hospital_piecewise |    0.288 |

# 7. Output and quality checks

``` r
hospital_adjusted |>
  summarize(
    rows = n(),
    missing_charges = sum(is.na(charges_adjusted)),
    missing_costs = sum(is.na(costs_adjusted)),
    missing_facility_names = sum(is.na(facility_name)),
    nonpositive_charges = sum(charges_adjusted <= 0, na.rm = TRUE),
    nonpositive_costs = sum(costs_adjusted <= 0, na.rm = TRUE),
    min_charges = min(charges_adjusted, na.rm = TRUE),
    min_costs = min(costs_adjusted, na.rm = TRUE)
  ) |>
  knitr::kable(digits = 2)
```

| rows | missing_charges | missing_costs | missing_facility_names | nonpositive_charges | nonpositive_costs | min_charges | min_costs |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 753 | 0 | 0 | 0 | 0 | 0 | 6427.98 | 3229.88 |

``` r
hospital_adjusted |>
  count(condition, hosp_id) |>
  filter(n > 1)
```

    ## # A tibble: 0 × 3
    ## # ℹ 3 variables: condition <chr>, hosp_id <dbl>, n <int>

``` r
dim(hospital_adjusted)
```

    ## [1] 753  12

``` r
names(hospital_adjusted)
```

    ##  [1] "condition"          "hosp_id"            "facility_name"     
    ##  [4] "n"                  "ownership"          "region"            
    ##  [7] "median_charges"     "median_costs"       "charges_unadjusted"
    ## [10] "charges_adjusted"   "costs_unadjusted"   "costs_adjusted"

``` r
dim(cv_summary)
```

    ## [1] 40  4

``` r
cv_results |>
  group_by(condition, outcome, model) |>
  summarize(
    n_splits = n(),
    missing_rmse = sum(!is.finite(rmse_log)),
    .groups = "drop"
  ) |>
  knitr::kable()
```

| condition             | outcome | model              | n_splits | missing_rmse |
|:----------------------|:--------|:-------------------|---------:|-------------:|
| Heart failure         | charges | hospital_linear    |       20 |            0 |
| Heart failure         | charges | hospital_piecewise |       20 |            0 |
| Heart failure         | charges | patient_linear     |       20 |            0 |
| Heart failure         | charges | patient_piecewise  |       20 |            0 |
| Heart failure         | costs   | hospital_linear    |       20 |            0 |
| Heart failure         | costs   | hospital_piecewise |       20 |            0 |
| Heart failure         | costs   | patient_linear     |       20 |            0 |
| Heart failure         | costs   | patient_piecewise  |       20 |            0 |
| Respiratory infection | charges | hospital_linear    |       20 |            0 |
| Respiratory infection | charges | hospital_piecewise |       20 |            0 |
| Respiratory infection | charges | patient_linear     |       20 |            0 |
| Respiratory infection | charges | patient_piecewise  |       20 |            0 |
| Respiratory infection | costs   | hospital_linear    |       20 |            0 |
| Respiratory infection | costs   | hospital_piecewise |       20 |            0 |
| Respiratory infection | costs   | patient_linear     |       20 |            0 |
| Respiratory infection | costs   | patient_piecewise  |       20 |            0 |
| Stroke                | charges | hospital_linear    |       20 |            0 |
| Stroke                | charges | hospital_piecewise |       20 |            0 |
| Stroke                | charges | patient_linear     |       20 |            0 |
| Stroke                | charges | patient_piecewise  |       20 |            0 |
| Stroke                | costs   | hospital_linear    |       20 |            0 |
| Stroke                | costs   | hospital_piecewise |       20 |            0 |
| Stroke                | costs   | patient_linear     |       20 |            0 |
| Stroke                | costs   | patient_piecewise  |       20 |            0 |
| Sepsis                | charges | hospital_linear    |       20 |            0 |
| Sepsis                | charges | hospital_piecewise |       20 |            0 |
| Sepsis                | charges | patient_linear     |       20 |            0 |
| Sepsis                | charges | patient_piecewise  |       20 |            0 |
| Sepsis                | costs   | hospital_linear    |       20 |            0 |
| Sepsis                | costs   | hospital_piecewise |       20 |            0 |
| Sepsis                | costs   | patient_linear     |       20 |            0 |
| Sepsis                | costs   | patient_piecewise  |       20 |            0 |
| Kidney/UTI            | charges | hospital_linear    |       20 |            0 |
| Kidney/UTI            | charges | hospital_piecewise |       20 |            0 |
| Kidney/UTI            | charges | patient_linear     |       20 |            0 |
| Kidney/UTI            | charges | patient_piecewise  |       20 |            0 |
| Kidney/UTI            | costs   | hospital_linear    |       20 |            0 |
| Kidney/UTI            | costs   | hospital_piecewise |       20 |            0 |
| Kidney/UTI            | costs   | patient_linear     |       20 |            0 |
| Kidney/UTI            | costs   | patient_piecewise  |       20 |            0 |

# Discussion and limitations

We compare hospital charges and costs before and after adjusting for
patient severity, age group, and length of stay. We also examine whether
hospital identity improves model fit and prediction.

There are several limitations to this analysis. Other factors, such as
treatment procedures, hospital resources, and regional prices, may
contribute to hospital differences. Length of stay may reflect both
patient characteristics and hospital practices.

Our results describe associations rather than causal effects. The
adjusted hospital scores are based on geometric means, while Q1 uses
hospital medians. Hospital charges also do not represent the actual
amounts paid by patients.
