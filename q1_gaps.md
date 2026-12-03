Q1: Differences Across Hospitals
================
Yichuan Ma
2026-11-16

# 1. Data source and eligibility

We used the cleaned 2023 New York SPARCS discharge data for heart
failure, respiratory infection, stroke, sepsis, and kidney/urinary tract
infection. Following the shared analysis rules, we excluded stays with
estimated costs below \$500 and retained stays where charges were lower
than estimated costs. Main comparisons included hospitals with at least
30 remaining stays per condition. Funnel plots and the exported
hospital-level dataset included hospitals of all volumes after the cost
exclusion.

``` r
set.seed(8105)
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
knitr::opts_chunk$set(
  fig.width = 8,
  fig.height = 5,
  out.width = "100%"
)

theme_set(theme_minimal())

sparcs_clean =
  read_csv(
    "data/sparcs_clean.csv",
    col_types = cols(
      condition = col_factor(levels = c(
        "Heart failure", "Respiratory infection", "Stroke",
        "Sepsis", "Kidney/UTI"
      )),
      ownership = col_factor(levels = c("Nonprofit", "Public"))
    )
  )
```

# 2. Hospital-level summaries

We calculated eligible stay counts, median charges, and median estimated
costs for each hospital-condition combination. We flagged combinations
with at least 30 eligible stays as having enough cases for the main
comparisons. We retained hospital names, ownership, and geographic
information and classified hospitals as NYC or Rest of state based on
hospital service area.

``` r
q1_stays =
  sparcs_clean |>
  filter(costs >= 500)

hospital_info =
  q1_stays |>
  select(
    hosp_id,
    facility_name,
    hospital_service_area,
    ownership,
    latitude,
    longitude
  ) |>
  distinct()

hospital_medians_all =
  q1_stays |>
  group_by(condition, hosp_id) |>
  summarize(
    n_stays = n(),
    n_charges = sum(!is.na(charges)),
    n_costs = sum(!is.na(costs)),
    median_charge = median(charges, na.rm = TRUE),
    median_cost = median(costs, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(hospital_info, by = "hosp_id") |>
  mutate(
    enough_cases = n_stays >= 30,
    region = if_else(
      hospital_service_area == "New York City",
      "NYC",
      "Rest of state"
    ),
    markup_ratio = median_charge / median_cost
  )

hospital_medians =
  hospital_medians_all |>
  filter(enough_cases)

hospital_medians_all |>
  count(condition, enough_cases, name = "n_hospitals") |>
  knitr::kable()
```

| condition             | enough_cases | n_hospitals |
|:----------------------|:-------------|------------:|
| Heart failure         | FALSE        |          30 |
| Heart failure         | TRUE         |         159 |
| Respiratory infection | FALSE        |          34 |
| Respiratory infection | TRUE         |         156 |
| Stroke                | FALSE        |          56 |
| Stroke                | TRUE         |         126 |
| Sepsis                | FALSE        |          23 |
| Sepsis                | TRUE         |         164 |
| Kidney/UTI            | FALSE        |          40 |
| Kidney/UTI            | TRUE         |         148 |

# 3. Compare the 90th and 10th percentiles

Within each condition, we calculated the 10th and 90th percentiles of
hospital median charges and estimated costs among hospitals with at
least 30 eligible stays. Each hospital contributed one median per
measure. We divided the 90th percentile by the 10th percentile to obtain
the P90/P10 ratio. A larger ratio indicates greater relative variation
across hospitals.

``` r
q1_gaps =
  hospital_medians |>
  group_by(condition) |>
  summarize(
    n_hospitals = n(),
    charge_p10 = quantile(median_charge, 0.10, na.rm = TRUE),
    charge_p90 = quantile(median_charge, 0.90, na.rm = TRUE),
    cost_p10 = quantile(median_cost, 0.10, na.rm = TRUE),
    cost_p90 = quantile(median_cost, 0.90, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    charge_p90_p10 = if_else(
  charge_p10 == 0,
  NA_real_,
  charge_p90 / charge_p10
),
    cost_p90_p10 = cost_p90 / cost_p10
  )

q1_gaps |>
  select(
    condition, n_hospitals,
    charge_p10, charge_p90, charge_p90_p10,
    cost_p10, cost_p90, cost_p90_p10
  ) |>
  knitr::kable(digits = 2)
```

| condition | n_hospitals | charge_p10 | charge_p90 | charge_p90_p10 | cost_p10 | cost_p90 | cost_p90_p10 |
|:---|---:|---:|---:|---:|---:|---:|---:|
| Heart failure | 159 | 15530.96 | 89923.24 | 5.79 | 6426.51 | 27708.76 | 4.31 |
| Respiratory infection | 156 | 18610.26 | 86691.77 | 4.66 | 7526.46 | 26888.89 | 3.57 |
| Stroke | 126 | 23115.74 | 110363.50 | 4.77 | 7454.15 | 31998.21 | 4.29 |
| Sepsis | 164 | 20190.12 | 117376.90 | 5.81 | 8664.68 | 35072.01 | 4.05 |
| Kidney/UTI | 148 | 13290.11 | 67268.29 | 5.06 | 5540.66 | 20079.61 | 3.62 |

# 4. Bootstrap confidence intervals and hospital rankings

We estimated 95% confidence intervals for hospital medians using 1,000
bootstrap samples. Within each eligible hospital-condition combination,
we sampled stays with replacement and recalculated the median charge and
estimated cost. Confidence limits were the 2.5th and 97.5th percentiles
of the bootstrap medians. Hospitals were ranked separately within each
condition and measure. Combinations with fewer than 30 eligible stays
were excluded from rankings and received NA values in the exported
confidence interval columns.

``` r
bootstrap_medians = function(amount) {
  map_dbl(
    1:1000,
    function(i) {
      median(
        sample(
          amount,
          size = length(amount),
          replace = TRUE
        )
      )
    }
  )
}

hospital_ci =
  q1_stays |>
  inner_join(
    hospital_medians |>
      select(condition, hosp_id),
    by = c("condition", "hosp_id")
  ) |>
  pivot_longer(
    cols = c(charges, costs),
    names_to = "measure",
    values_to = "amount"
  ) |>
  drop_na(amount) |>
  group_by(condition, hosp_id, measure) |>
  summarize(
    boot_medians = list(bootstrap_medians(amount)),
    .groups = "drop"
  ) |>
  mutate(
    lower = map_dbl(
      boot_medians,
      function(x) quantile(x, 0.025)
    ),
    upper = map_dbl(
      boot_medians,
      function(x) quantile(x, 0.975)
    )
  ) |>
  select(-boot_medians)
```

``` r
hospital_rankings =
  hospital_medians |>
  select(
    condition,
    hosp_id,
    charges = median_charge,
    costs = median_cost
  ) |>
  pivot_longer(
    cols = c(charges, costs),
    names_to = "measure",
    values_to = "hospital_median"
  ) |>
  left_join(
    hospital_ci,
    by = c("condition", "hosp_id", "measure")
  ) |>
  drop_na(hospital_median) |>
  group_by(condition, measure) |>
  arrange(hospital_median, hosp_id, .by_group = TRUE) |>
  mutate(hospital_rank = row_number()) |>
  ungroup()

hospital_rankings |>
  ggplot(
    aes(
      x = hospital_rank,
      y = hospital_median,
      colour = measure
    )
  ) +
  geom_linerange(
    aes(ymin = lower, ymax = upper),
    alpha = 0.35,
    linewidth = 0.3
  ) +
  geom_point(size = 0.8) +
  facet_wrap(
    vars(condition, measure),
    ncol = 2,
    scales = "free_y",
    labeller = labeller(
      measure = c(
        charges = "Billed charges",
        costs = "Estimated costs"
      )
    )
  ) +
  scale_colour_manual(
    values = c(
      charges = "#1D4E89",
      costs = "#12806A"
    ),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(
      scale = 0.001,
      suffix = "k",
      accuracy = 1
    ),
    breaks = scales::breaks_pretty(n = 4)
  ) +
  labs(
    title = "Hospital charges and estimated costs by condition",
    subtitle = "Points show hospital medians. Vertical lines show 95% bootstrap confidence intervals.",
    x = "Hospital rank within each panel",
    y = "Median amount per stay",
    caption = "Includes hospitals with at least 30 eligible stays per condition."
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(
      colour = "grey35",
      size = 9
    ),
    strip.text = element_text(
      face = "bold",
      size = 10,
      margin = margin(b = 6)
    ),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.spacing = grid::unit(1, "lines"),
    plot.caption = element_text(
      colour = "grey40",
      size = 8,
      hjust = 0
    )
  )
```

<img src="q1_gaps_files/figure-gfm/ranking-plot-1.png" alt="" width="100%" />

# 5. Funnel plots

We plotted hospital median charges and estimated costs against eligible
stay counts, including hospitals of all volumes. Within each condition
and measure, we sampled n stays with replacement from the pooled
eligible stays, calculated the median, and repeated this process 1,000
times for each hospital volume. The 2.5th and 97.5th percentiles defined
the 95% reference limits. We classified hospital medians as Above,
Within, or Below these limits and counted hospitals in each category.
The exported funnel limits and classifications refer to charges. These
comparisons were unadjusted for patient case-mix.

``` r
# Draw pooled stays with replacement and calculate the median.
  simulate_medians = function(amounts, sample_size) {
  map_dbl(
    1:1000,
    function(i) {
      sampled_rows = sample(
        1:length(amounts),
        size = sample_size,
        replace = TRUE
      )

      median(amounts[sampled_rows])
    }
  )
}

# Pool stays within each condition and measure.
funnel_reference =
  q1_stays |>
  pivot_longer(
    cols = c(charges, costs),
    names_to = "measure",
    values_to = "amount"
  ) |>
  drop_na(amount) |>
  group_by(condition, measure) |>
  summarize(
    pooled_amounts = list(amount),
    center = median(amount),
    .groups = "drop"
  )

# Include hospitals of every volume.
funnel_hospitals =
  hospital_medians_all |>
  select(
    condition,
    hosp_id,
    n = n_stays,
    median_charges = median_charge,
    median_costs = median_cost
  ) |>
  pivot_longer(
    cols = c(median_charges, median_costs),
    names_to = "measure",
    names_prefix = "median_",
    values_to = "median"
  )

# Calculate limits at each observed hospital volume.
funnel_limits =
  funnel_hospitals |>
  distinct(condition, measure, n) |>
  left_join(
    funnel_reference,
    by = c("condition", "measure")
  ) |>
  mutate(
    simulated_medians = map2(
      pooled_amounts,
      n,
      \(amounts, size) simulate_medians(amounts, size)
    ),
    lower = map_dbl(
      simulated_medians,
      \(x) quantile(x, 0.025)
    ),
    upper = map_dbl(
      simulated_medians,
      \(x) quantile(x, 0.975)
    )
  ) |>
  select(condition, measure, n, lower, upper)

funnel_classifications =
  funnel_hospitals |>
  left_join(
    funnel_limits,
    by = c("condition", "measure", "n")
  ) |>
  mutate(
    funnel = case_when(
      is.na(median) ~ NA_character_,
      median > upper ~ "Above",
      median < lower ~ "Below",
      TRUE ~ "Within"
    )
  )

funnel_counts =
  funnel_classifications |>
  count(
    condition,
    measure,
    funnel,
    name = "n_hospitals"
  ) |>
  complete(
    condition,
    measure,
    funnel = c("Above", "Within", "Below"),
    fill = list(n_hospitals = 0)
  )

funnel_counts |>
  knitr::kable()
```

| condition             | measure | funnel | n_hospitals |
|:----------------------|:--------|:-------|------------:|
| Heart failure         | charges | Above  |          59 |
| Heart failure         | charges | Below  |         100 |
| Heart failure         | charges | Within |          30 |
| Heart failure         | costs   | Above  |          55 |
| Heart failure         | costs   | Below  |          89 |
| Heart failure         | costs   | Within |          45 |
| Respiratory infection | charges | Above  |          57 |
| Respiratory infection | charges | Below  |          95 |
| Respiratory infection | charges | Within |          38 |
| Respiratory infection | costs   | Above  |          49 |
| Respiratory infection | costs   | Below  |          75 |
| Respiratory infection | costs   | Within |          66 |
| Stroke                | charges | Above  |          47 |
| Stroke                | charges | Below  |          89 |
| Stroke                | charges | Within |          46 |
| Stroke                | costs   | Above  |          44 |
| Stroke                | costs   | Below  |          73 |
| Stroke                | costs   | Within |          65 |
| Sepsis                | charges | Above  |          54 |
| Sepsis                | charges | Below  |         105 |
| Sepsis                | charges | Within |          28 |
| Sepsis                | costs   | Above  |          58 |
| Sepsis                | costs   | Below  |          97 |
| Sepsis                | costs   | Within |          32 |
| Kidney/UTI            | charges | Above  |          48 |
| Kidney/UTI            | charges | Below  |         102 |
| Kidney/UTI            | charges | Within |          38 |
| Kidney/UTI            | costs   | Above  |          50 |
| Kidney/UTI            | costs   | Below  |          81 |
| Kidney/UTI            | costs   | Within |          57 |

``` r
ggplot(funnel_hospitals, aes(x = n, y = median)) +
  geom_hline(
    data = funnel_reference,
    aes(yintercept = center),
    colour = "grey40",
    linewidth = 0.4
  ) +
  geom_line(
    data = funnel_limits,
    aes(y = lower),
    colour = "grey55",
    linetype = "dashed",
    linewidth = 0.4
  ) +
  geom_line(
    data = funnel_limits,
    aes(y = upper),
    colour = "grey55",
    linetype = "dashed",
    linewidth = 0.4
  ) +
  geom_point(
    aes(colour = measure),
    size = 1.2,
    alpha = 0.6
  ) +
  facet_wrap(
    vars(condition, measure),
    ncol = 2,
    scales = "free_y",
    labeller = labeller(
      measure = c(
        charges = "Billed charges",
        costs = "Estimated costs"
      )
    )
  ) +
  scale_colour_manual(
    values = c(
      charges = "#1D4E89",
      costs = "#12806A"
    ),
    guide = "none"
  ) +
  scale_x_log10(
    breaks = c(1, 10, 100, 1000, 10000),
    labels = scales::label_comma()
  ) +
  scale_y_continuous(
    trans = scales::pseudo_log_trans(
      sigma = 1000,
      base = 10
    ),
    breaks = c(0, 1000, 10000, 100000, 1000000, 10000000),
    labels = scales::label_dollar(
      scale = 0.001,
      suffix = "k",
      accuracy = 1
    ),
    minor_breaks = NULL
  ) +
  labs(
    title = "Hospital medians and hospital volume",
    subtitle = "Dashed lines show simulated 95% reference limits.",
    x = "Eligible stays (log scale)",
    y = "Median amount per stay (pseudo-log scale)",
    caption = paste(
      "Solid lines show pooled medians. All hospital volumes included.",
      "Reference limits are unadjusted for patient characteristics.",
      sep = "\n"
    )
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(
      colour = "grey35",
      size = 9
    ),
    strip.text = element_text(
      face = "bold",
      size = 10,
      margin = margin(b = 6)
    ),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.spacing = grid::unit(1, "lines"),
    plot.caption = element_text(
      colour = "grey40",
      size = 8,
      hjust = 0
    )
  )
```

<img src="q1_gaps_files/figure-gfm/funnel-plot-1.png" alt="" width="100%" />

# 6. Hospital charges and estimated costs

We used scatterplots to examine the relationship between hospital median
charges and median estimated costs within each condition. Each point
represents a hospital with at least 30 eligible stays. We calculated
Spearman correlations to summarize whether hospitals with higher median
estimated costs also tended to have higher median charges.

``` r
charge_cost_pairs =
  hospital_medians |>
  drop_na(median_charge, median_cost)

spearman_results =
  charge_cost_pairs |>
  group_by(condition) |>
  summarize(
    n_hospitals = n(),
    spearman_rho = cor(
      median_charge,
      median_cost,
      method = "spearman"
    ),
    .groups = "drop"
  )

spearman_results |>
  knitr::kable(
    digits = 3,
    col.names = c("Condition", "Hospitals", "Spearman rho")
  )
```

| Condition             | Hospitals | Spearman rho |
|:----------------------|----------:|-------------:|
| Heart failure         |       159 |        0.765 |
| Respiratory infection |       156 |        0.673 |
| Stroke                |       126 |        0.709 |
| Sepsis                |       164 |        0.792 |
| Kidney/UTI            |       148 |        0.704 |

``` r
charge_cost_pairs |>
  ggplot(aes(x = median_cost, y = median_charge)) +
  geom_point(colour = "#1D4E89", alpha = 0.65, size = 1.8) +
  facet_wrap(vars(condition), ncol = 3, scales = "free") +
  scale_x_continuous(
    labels = scales::label_dollar(scale = 0.001, suffix = "k")
  ) +
  scale_y_continuous(
    labels = scales::label_dollar(scale = 0.001, suffix = "k")
  ) +
  labs(
    title = "Hospital charges versus estimated costs",
    x = "Hospital median estimated cost",
    y = "Hospital median charge",
    caption = "Each point represents a hospital with at least 30 eligible stays for the condition."
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.spacing = grid::unit(1, "lines"),
    plot.caption = element_text(colour = "grey40", hjust = 0)
  )
```

<img src="q1_gaps_files/figure-gfm/charge-cost-plot-1.png" alt="" width="100%" />

# 7. Markup ratios

For each hospital-condition combination, we defined markup as median
charges divided by median estimated costs. Among combinations with at
least 30 eligible stays, we summarized the lowest and highest ratios
within each condition and calculated median markup by region and
ownership. We also identified the 10 highest and 10 lowest markup ratios
within each condition, retaining ties at the cutoff. Missing ownership
categories were labeled “Unknown” in these summaries. Markup is a ratio
of hospital-level medians and differs from the median of individual
stay-level charge-to-cost ratios.

``` r
markup_data =
  hospital_medians |>
  filter(is.finite(markup_ratio)) |>
  mutate(
    ownership = if_else(
      is.na(ownership),
      "Unknown",
      as.character(ownership)
    )
  )

markup_overall =
  markup_data |>
  group_by(condition) |>
  summarize(
    n_hospitals = n(),
    lowest_markup = min(markup_ratio),
    highest_markup = max(markup_ratio),
    .groups = "drop"
  )

markup_overall |>
  knitr::kable(digits = 2)
```

| condition             | n_hospitals | lowest_markup | highest_markup |
|:----------------------|------------:|--------------:|---------------:|
| Heart failure         |         159 |          0.73 |           7.22 |
| Respiratory infection |         156 |          0.71 |           7.55 |
| Stroke                |         126 |          0.73 |          10.20 |
| Sepsis                |         164 |          0.83 |           7.38 |
| Kidney/UTI            |         148 |          0.70 |           7.25 |

``` r
markup_by_region_ownership =
  markup_data |>
  group_by(condition, region, ownership) |>
  summarize(
    n_hospitals = n(),
    median_markup = median(markup_ratio),
    .groups = "drop"
  )

markup_by_region_ownership |>
  knitr::kable(digits = 2)
```

| condition             | region        | ownership | n_hospitals | median_markup |
|:----------------------|:--------------|:----------|------------:|--------------:|
| Heart failure         | NYC           | Nonprofit |          35 |          3.96 |
| Heart failure         | NYC           | Public    |          12 |          1.58 |
| Heart failure         | NYC           | Unknown   |           1 |          4.13 |
| Heart failure         | Rest of state | Nonprofit |          95 |          2.85 |
| Heart failure         | Rest of state | Public    |          14 |          3.82 |
| Heart failure         | Rest of state | Unknown   |           2 |          2.11 |
| Respiratory infection | NYC           | Nonprofit |          34 |          3.91 |
| Respiratory infection | NYC           | Public    |          12 |          1.58 |
| Respiratory infection | NYC           | Unknown   |           2 |          5.06 |
| Respiratory infection | Rest of state | Nonprofit |          92 |          2.87 |
| Respiratory infection | Rest of state | Public    |          14 |          3.67 |
| Respiratory infection | Rest of state | Unknown   |           2 |          2.09 |
| Stroke                | NYC           | Nonprofit |          33 |          4.30 |
| Stroke                | NYC           | Public    |          12 |          1.58 |
| Stroke                | NYC           | Unknown   |           1 |          4.91 |
| Stroke                | Rest of state | Nonprofit |          71 |          3.69 |
| Stroke                | Rest of state | Public    |           9 |          4.36 |
| Sepsis                | NYC           | Nonprofit |          36 |          3.82 |
| Sepsis                | NYC           | Public    |          12 |          1.58 |
| Sepsis                | NYC           | Unknown   |           2 |          4.57 |
| Sepsis                | Rest of state | Nonprofit |          96 |          2.83 |
| Sepsis                | Rest of state | Public    |          15 |          4.06 |
| Sepsis                | Rest of state | Unknown   |           3 |          1.70 |
| Kidney/UTI            | NYC           | Nonprofit |          34 |          3.91 |
| Kidney/UTI            | NYC           | Public    |          12 |          1.58 |
| Kidney/UTI            | NYC           | Unknown   |           2 |          5.03 |
| Kidney/UTI            | Rest of state | Nonprofit |          85 |          3.05 |
| Kidney/UTI            | Rest of state | Public    |          14 |          3.89 |
| Kidney/UTI            | Rest of state | Unknown   |           1 |          2.75 |

``` r
markup_rankings =
  markup_data |>
  group_by(condition) |>
  mutate(
    highest_rank = min_rank(desc(markup_ratio)),
    lowest_rank = min_rank(markup_ratio)
  ) |>
  ungroup()

# Highest 10 within each condition, including ties.
markup_rankings |>
  filter(highest_rank <= 10) |>
  arrange(condition, highest_rank) |>
  select(
    condition, facility_name, n_stays,
    region, ownership, markup_ratio
  ) |>
  knitr::kable(digits = 2)
```

| condition | facility_name | n_stays | region | ownership | markup_ratio |
|:---|:---|---:|:---|:---|---:|
| Heart failure | Mount Sinai South Nassau | 510 | Rest of state | Nonprofit | 7.22 |
| Heart failure | Mount Sinai Brooklyn | 571 | NYC | Nonprofit | 6.77 |
| Heart failure | Good Samaritan Hospital Medical Center | 551 | Rest of state | Nonprofit | 6.09 |
| Heart failure | Long Island Jewish Forest Hills | 333 | NYC | Nonprofit | 6.00 |
| Heart failure | Brooklyn Hospital Center - Downtown Campus | 248 | NYC | Nonprofit | 5.94 |
| Heart failure | North Shore University Hospital | 1140 | Rest of state | Nonprofit | 5.93 |
| Heart failure | Good Samaritan Hospital of Suffern | 508 | Rest of state | Public | 5.92 |
| Heart failure | Long Island Jewish Medical Center | 896 | NYC | Nonprofit | 5.92 |
| Heart failure | Syosset Hospital | 83 | Rest of state | Nonprofit | 5.91 |
| Heart failure | Montefiore Medical Center-Wakefield Hospital | 418 | NYC | Nonprofit | 5.89 |
| Respiratory infection | Mount Sinai South Nassau | 327 | Rest of state | Nonprofit | 7.55 |
| Respiratory infection | Good Samaritan Hospital of Suffern | 361 | Rest of state | Public | 6.64 |
| Respiratory infection | Montefiore Med Center - Jack D Weiler Hosp of A Einstein College Div | 398 | NYC | Nonprofit | 6.53 |
| Respiratory infection | Mount Sinai Brooklyn | 279 | NYC | Nonprofit | 6.46 |
| Respiratory infection | Montefiore Medical Center-Wakefield Hospital | 203 | NYC | Nonprofit | 6.31 |
| Respiratory infection | Montefiore Medical Center - Henry & Lucy Moses Div | 526 | NYC | Nonprofit | 6.27 |
| Respiratory infection | Long Island Jewish Forest Hills | 231 | NYC | Nonprofit | 6.14 |
| Respiratory infection | Long Island Jewish Medical Center | 434 | NYC | Nonprofit | 6.11 |
| Respiratory infection | Brooklyn Hospital Center - Downtown Campus | 126 | NYC | Nonprofit | 5.88 |
| Respiratory infection | St Anthony Community Hospital | 54 | Rest of state | Public | 5.71 |
| Stroke | Mount Sinai South Nassau | 294 | Rest of state | Nonprofit | 10.20 |
| Stroke | Mount Sinai Brooklyn | 225 | NYC | Nonprofit | 8.34 |
| Stroke | Long Island Jewish Forest Hills | 185 | NYC | Nonprofit | 7.02 |
| Stroke | Mercy Hospital | 130 | Rest of state | Nonprofit | 6.52 |
| Stroke | Montefiore Medical Center-Wakefield Hospital | 109 | NYC | Nonprofit | 6.41 |
| Stroke | Good Samaritan Hospital Medical Center | 412 | Rest of state | Nonprofit | 6.39 |
| Stroke | Long Island Jewish Medical Center | 357 | NYC | Nonprofit | 6.35 |
| Stroke | Saratoga Hospital | 126 | Rest of state | Nonprofit | 6.23 |
| Stroke | Peconic Bay Medical Center | 168 | Rest of state | Nonprofit | 6.19 |
| Stroke | St. Francis Hospital & Heart Center | 201 | Rest of state | Nonprofit | 6.15 |
| Sepsis | Mount Sinai South Nassau | 2385 | Rest of state | Nonprofit | 7.38 |
| Sepsis | Long Island Jewish Forest Hills | 1264 | NYC | Nonprofit | 6.43 |
| Sepsis | Mount Sinai Brooklyn | 745 | NYC | Nonprofit | 6.34 |
| Sepsis | Syosset Hospital | 310 | Rest of state | Nonprofit | 6.16 |
| Sepsis | Long Island Jewish Medical Center | 2327 | NYC | Nonprofit | 6.09 |
| Sepsis | North Shore University Hospital | 2635 | Rest of state | Nonprofit | 6.08 |
| Sepsis | Montefiore Med Center - Jack D Weiler Hosp of A Einstein College Div | 1441 | NYC | Nonprofit | 6.03 |
| Sepsis | Brooklyn Hospital Center - Downtown Campus | 642 | NYC | Nonprofit | 5.96 |
| Sepsis | Montefiore Medical Center-Wakefield Hospital | 1098 | NYC | Nonprofit | 5.85 |
| Sepsis | Montefiore Medical Center - Henry & Lucy Moses Div | 1906 | NYC | Nonprofit | 5.85 |
| Kidney/UTI | Bon Secours Community Hospital | 56 | Rest of state | Public | 7.25 |
| Kidney/UTI | Mount Sinai South Nassau | 264 | Rest of state | Nonprofit | 7.23 |
| Kidney/UTI | Good Samaritan Hospital of Suffern | 323 | Rest of state | Public | 7.15 |
| Kidney/UTI | Long Island Jewish Forest Hills | 305 | NYC | Nonprofit | 6.57 |
| Kidney/UTI | Mount Sinai Brooklyn | 235 | NYC | Nonprofit | 6.48 |
| Kidney/UTI | St Anthony Community Hospital | 54 | Rest of state | Public | 6.42 |
| Kidney/UTI | Long Island Jewish Medical Center | 482 | NYC | Nonprofit | 6.37 |
| Kidney/UTI | Montefiore Med Center - Jack D Weiler Hosp of A Einstein College Div | 403 | NYC | Nonprofit | 6.16 |
| Kidney/UTI | North Shore University Hospital | 701 | Rest of state | Nonprofit | 6.13 |
| Kidney/UTI | Syosset Hospital | 67 | Rest of state | Nonprofit | 6.11 |

``` r
# Lowest 10 within each condition, including ties.
markup_rankings |>
  filter(lowest_rank <= 10) |>
  arrange(condition, lowest_rank) |>
  select(
    condition, facility_name, n_stays,
    region, ownership, markup_ratio
  ) |>
  knitr::kable(digits = 2)
```

| condition | facility_name | n_stays | region | ownership | markup_ratio |
|:---|:---|---:|:---|:---|---:|
| Heart failure | BronxCare Hospital Center | 1002 | NYC | Nonprofit | 0.73 |
| Heart failure | Carthage Area Hospital Inc | 36 | Rest of state | Nonprofit | 1.06 |
| Heart failure | Metropolitan Hospital Center | 149 | NYC | Public | 1.11 |
| Heart failure | Mount St. Mary’s Hospital and Health Center | 157 | Rest of state | Nonprofit | 1.21 |
| Heart failure | Harlem Hospital Center | 405 | NYC | Public | 1.30 |
| Heart failure | University Hospital of Brooklyn | 307 | NYC | Public | 1.31 |
| Heart failure | Little Falls Hospital | 51 | Rest of state | Nonprofit | 1.34 |
| Heart failure | Massena Hospital | 66 | Rest of state | Nonprofit | 1.36 |
| Heart failure | Kings County Hospital Center | 804 | NYC | Public | 1.39 |
| Heart failure | Community Memorial Hospital Inc | 63 | Rest of state | Nonprofit | 1.40 |
| Respiratory infection | BronxCare Hospital Center | 539 | NYC | Nonprofit | 0.71 |
| Respiratory infection | The University of Vermont Health Network - Elizabethtown Community Hospital | 40 | Rest of state | Nonprofit | 1.00 |
| Respiratory infection | Mount St. Mary’s Hospital and Health Center | 76 | Rest of state | Nonprofit | 1.07 |
| Respiratory infection | Metropolitan Hospital Center | 83 | NYC | Public | 1.11 |
| Respiratory infection | Harlem Hospital Center | 105 | NYC | Public | 1.30 |
| Respiratory infection | University Hospital of Brooklyn | 119 | NYC | Public | 1.35 |
| Respiratory infection | Kings County Hospital Center | 161 | NYC | Public | 1.39 |
| Respiratory infection | Wyoming County Community Hospital | 58 | Rest of state | Unknown | 1.43 |
| Respiratory infection | Woodhull Medical & Mental Health Center | 84 | NYC | Public | 1.47 |
| Respiratory infection | John R. Oishei Children’s Hospital | 95 | Rest of state | Nonprofit | 1.54 |
| Stroke | BronxCare Hospital Center | 265 | NYC | Nonprofit | 0.73 |
| Stroke | Metropolitan Hospital Center | 37 | NYC | Public | 1.11 |
| Stroke | Harlem Hospital Center | 122 | NYC | Public | 1.30 |
| Stroke | Kings County Hospital Center | 435 | NYC | Public | 1.39 |
| Stroke | Woodhull Medical & Mental Health Center | 81 | NYC | Public | 1.47 |
| Stroke | Mount St. Mary’s Hospital and Health Center | 81 | Rest of state | Nonprofit | 1.52 |
| Stroke | University Hospital of Brooklyn | 142 | NYC | Public | 1.53 |
| Stroke | Lincoln Medical & Mental Health Center | 273 | NYC | Public | 1.56 |
| Stroke | North Central Bronx Hospital | 59 | NYC | Public | 1.59 |
| Stroke | Flushing Hospital Medical Center | 92 | NYC | Nonprofit | 1.62 |
| Sepsis | BronxCare Hospital Center | 1123 | NYC | Nonprofit | 0.83 |
| Sepsis | The University of Vermont Health Network - Elizabethtown Community Hospital | 42 | Rest of state | Nonprofit | 1.05 |
| Sepsis | Metropolitan Hospital Center | 320 | NYC | Public | 1.11 |
| Sepsis | Mount St. Mary’s Hospital and Health Center | 195 | Rest of state | Nonprofit | 1.18 |
| Sepsis | Harlem Hospital Center | 690 | NYC | Public | 1.30 |
| Sepsis | University Hospital of Brooklyn | 344 | NYC | Public | 1.35 |
| Sepsis | Kings County Hospital Center | 1031 | NYC | Public | 1.39 |
| Sepsis | Cobleskill Regional Hospital | 61 | Rest of state | Nonprofit | 1.40 |
| Sepsis | Woodhull Medical & Mental Health Center | 386 | NYC | Public | 1.47 |
| Sepsis | Community Memorial Hospital Inc | 58 | Rest of state | Nonprofit | 1.51 |
| Kidney/UTI | BronxCare Hospital Center | 370 | NYC | Nonprofit | 0.70 |
| Kidney/UTI | Schuyler Hospital | 38 | Rest of state | Nonprofit | 0.97 |
| Kidney/UTI | The University of Vermont Health Network - Elizabethtown Community Hospital | 40 | Rest of state | Nonprofit | 1.06 |
| Kidney/UTI | Metropolitan Hospital Center | 67 | NYC | Public | 1.11 |
| Kidney/UTI | University Hospital of Brooklyn | 110 | NYC | Public | 1.14 |
| Kidney/UTI | Mount St. Mary’s Hospital and Health Center | 53 | Rest of state | Nonprofit | 1.16 |
| Kidney/UTI | Harlem Hospital Center | 121 | NYC | Public | 1.30 |
| Kidney/UTI | Kings County Hospital Center | 206 | NYC | Public | 1.39 |
| Kidney/UTI | Flushing Hospital Medical Center | 190 | NYC | Nonprofit | 1.46 |
| Kidney/UTI | Woodhull Medical & Mental Health Center | 49 | NYC | Public | 1.47 |

# 8. Export hospital results

We saved all hospital-condition combinations to
data/hospital_medians.csv using the agreed column names and order. The
file includes eligible stay counts, median charges and estimated costs,
the enough_cases flag, bootstrap confidence limits, charge-based funnel
reference limits and classifications, ownership, region, geographic
coordinates, and markup. Combinations with fewer than 30 eligible stays
remain in the file with NA values in the bootstrap confidence interval
columns.

``` r
hospital_ci_wide =
  hospital_ci |>
  pivot_wider(
    names_from = measure,
    values_from = c(lower, upper)
  ) |>
  rename(
    charges_ci_lower = lower_charges,
    charges_ci_upper = upper_charges,
    costs_ci_lower = lower_costs,
    costs_ci_upper = upper_costs
  )

charge_funnel =
  funnel_classifications |>
  filter(measure == "charges") |>
  select(
    condition,
    hosp_id,
    funnel_lower = lower,
    funnel_upper = upper,
    funnel
  )

hospital_results =
  hospital_medians_all |>
  left_join(
    hospital_ci_wide,
    by = c("condition", "hosp_id")
  ) |>
    left_join(
    charge_funnel,
    by = c("condition", "hosp_id")
  ) |>
  select(
    condition,
    hosp_id,
    facility_name,
    n = n_stays,
    median_charges = median_charge,
    median_costs = median_cost,
    enough_cases,
    charges_ci_lower,
    charges_ci_upper,
    costs_ci_lower,
    costs_ci_upper,
    funnel_lower,
    funnel_upper,
    funnel,
    ownership,
    region,
    latitude,
    longitude,
    markup = markup_ratio
  )

write_csv(
  hospital_results,
  "data/hospital_medians.csv"
)

names(hospital_results)
```

    ##  [1] "condition"        "hosp_id"          "facility_name"    "n"               
    ##  [5] "median_charges"   "median_costs"     "enough_cases"     "charges_ci_lower"
    ##  [9] "charges_ci_upper" "costs_ci_lower"   "costs_ci_upper"   "funnel_lower"    
    ## [13] "funnel_upper"     "funnel"           "ownership"        "region"          
    ## [17] "latitude"         "longitude"        "markup"

``` r
hospital_results |>
  count(enough_cases)
```

    ## # A tibble: 2 × 2
    ##   enough_cases     n
    ##   <lgl>        <int>
    ## 1 FALSE          183
    ## 2 TRUE           753

# 9. Summary of findings

Hospital median charges and estimated costs varied substantially within
each condition. Between 126 and 164 hospitals met the minimum
requirement of 30 eligible stays per condition. The P90/P10 ratio ranged
from 4.66 to 5.81 for hospital median charges and from 3.57 to 4.31 for
hospital median estimated costs. Charges showed greater relative
variation than estimated costs across all five conditions. Sepsis had
the highest charge P90/P10 ratio (5.81), closely followed by heart
failure (5.79). Hospital median charges and estimated costs were
positively associated, with Spearman correlations ranging from 0.673 for
respiratory infection to 0.792 for sepsis. Among hospital-condition
combinations with at least 30 eligible stays, markup ratios ranged from
0.70 to 10.20. Funnel plots compared hospital medians with simulated
reference limits based on hospital volume. These analyses were
unadjusted for patient severity, age, and length of stay, so differences
in patient case-mix may explain part of the observed variation. Billed
charges and estimated hospital costs do not measure patients’ actual
payments.

# Numbers for QC

We report the number of stays remaining after the cost exclusion, the
number of hospitals with at least 30 eligible stays per condition,
charge and cost P90/P10 ratios, and Spearman correlations. We also
report the three highest- and lowest-charge hospitals for heart failure,
including their eligible stay counts and median charges, and the highest
and lowest markup ratios among eligible hospital-condition combinations.
Ties are retained in the heart failure rankings.

``` r
# Number of stays after the cost rule.
tibble(
  rows_after_rule_1 = nrow(q1_stays)
) |>
  knitr::kable()
```

| rows_after_rule_1 |
|------------------:|
|            282424 |

``` r
# Hospitals meeting the 30-stay threshold.
hospital_medians |>
  count(condition, name = "n_hospitals") |>
  knitr::kable()
```

| condition             | n_hospitals |
|:----------------------|------------:|
| Heart failure         |         159 |
| Respiratory infection |         156 |
| Stroke                |         126 |
| Sepsis                |         164 |
| Kidney/UTI            |         148 |

``` r
# P90/P10 ratios.
q1_gaps |>
  select(
    condition,
    charge_p90_p10,
    cost_p90_p10
  ) |>
  knitr::kable(digits = 3)
```

| condition             | charge_p90_p10 | cost_p90_p10 |
|:----------------------|---------------:|-------------:|
| Heart failure         |          5.790 |        4.312 |
| Respiratory infection |          4.658 |        3.573 |
| Stroke                |          4.774 |        4.293 |
| Sepsis                |          5.814 |        4.048 |
| Kidney/UTI            |          5.062 |        3.624 |

``` r
# Spearman correlations.
spearman_results |>
  knitr::kable(digits = 3)
```

| condition             | n_hospitals | spearman_rho |
|:----------------------|------------:|-------------:|
| Heart failure         |         159 |        0.765 |
| Respiratory infection |         156 |        0.673 |
| Stroke                |         126 |        0.709 |
| Sepsis                |         164 |        0.792 |
| Kidney/UTI            |         148 |        0.704 |

``` r
# Heart failure: three highest and three lowest charge ranks.
hospital_medians |>
  filter(condition == "Heart failure") |>
  mutate(
    highest_rank = min_rank(desc(median_charge)),
    lowest_rank = min_rank(median_charge)
  ) |>
  filter(highest_rank <= 3 | lowest_rank <= 3) |>
  arrange(median_charge) |>
  select(
    hosp_id,
    facility_name,
    n_stays,
    median_charge,
    highest_rank,
    lowest_rank
  ) |>
  knitr::kable(digits = 2)
```

| hosp_id | facility_name | n_stays | median_charge | highest_rank | lowest_rank |
|---:|:---|---:|---:|---:|---:|
| 401 | Community Memorial Hospital Inc | 63 | 7622.16 | 159 | 1 |
| 362 | Little Falls Hospital | 51 | 8429.15 | 158 | 2 |
| 280 | Bertrand Chaffee Hospital | 55 | 9416.36 | 157 | 3 |
| 511 | NYU Langone Hospital-Long Island | 874 | 123712.50 | 3 | 157 |
| 1458 | New York-Presbyterian Hospital - New York Weill Cornell Center | 552 | 129269.80 | 2 | 158 |
| 1139 | Westchester Medical Center | 216 | 143385.00 | 1 | 159 |

``` r
# Highest and lowest markup across eligible hospital-condition pairs.
markup_data |>
  filter(
    markup_ratio == max(markup_ratio) |
      markup_ratio == min(markup_ratio)
  ) |>
  arrange(markup_ratio) |>
  select(
    condition,
    hosp_id,
    facility_name,
    n_stays,
    markup_ratio
  ) |>
  knitr::kable(digits = 3)
```

| condition  | hosp_id | facility_name             | n_stays | markup_ratio |
|:-----------|--------:|:--------------------------|--------:|-------------:|
| Kidney/UTI |    1178 | BronxCare Hospital Center |     370 |        0.704 |
| Stroke     |     527 | Mount Sinai South Nassau  |     294 |       10.197 |
