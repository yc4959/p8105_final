Hospital rankings across conditions
================

## Do the same hospitals charge more across conditions?

We compared hospitals with at least 30 eligible stays for both
conditions in each pair. Q1 gives each hospital’s median charge and
cost. Q2 gives geometric means before adjustment (M0) and after
adjustment for severity, age group, and length of stay with a change
point at 6 days (M2). Both models use the same hospitals in each pair.
For each method, markup is the charge divided by the cost.

``` r
rank_stats = function(x, y) {
  rho = function(a, b) cor(a, b, method = "spearman")
  boot = replicate(1000, {
    i = sample.int(length(x), replace = TRUE)
    rho(x[i], y[i])
  })
  shuffled = replicate(1000, rho(x, sample(y)))
  tibble(
    hospitals = length(x), rho = rho(x, y),
    low = quantile(boot, 0.025), high = quantile(boot, 0.975),
    null_low = quantile(shuffled, 0.025), null_high = quantile(shuffled, 0.975)
  )
}

compare_pair = function(pair) {
  first_values = values |>
    filter(condition == pair[1]) |>
    select(hosp_id, measure, model, x = value)
  second_values = values |>
    filter(condition == pair[2]) |>
    select(hosp_id, measure, model, y = value)

  inner_join(first_values, second_values, by = c("hosp_id", "measure", "model")) |>
    drop_na(x, y) |>
    group_by(measure, model) |>
    summarize(rank_stats(x, y), .groups = "drop") |>
    mutate(first = pair[1], second = pair[2], .before = 1)
}

conditions = unique(eligible$condition)
pairs = map_dfr(combn(conditions, 2, simplify = FALSE), compare_pair)
write_csv(pairs, "data/q3_pairs.csv")

pair_table = function(metric) {
  pairs |>
    filter(measure == metric) |>
    arrange(first, second, factor(model, levels = c("Raw median", "M0", "M2"))) |>
    transmute(
      Conditions = paste(first, second, sep = " / "), Method = model, Hospitals = hospitals,
      Spearman = round(rho, 3), `95% CI` = sprintf("%.3f to %.3f", low, high),
      `Shuffled range` = sprintf("%.3f to %.3f", null_low, null_high)
    ) |>
    knitr::kable()
}

charge_range = function(method) {
  x = pairs |> filter(measure == "Charges", model == method) |> pull(rho)
  sprintf("%.3f to %.3f", min(x), max(x))
}
```

Hospitals with higher charges for one condition also tended to charge
more for the others. Across the ten pairs, charge correlations ranged
from 0.942 to 0.974 for raw medians, from 0.952 to 0.978 for M0, and
from 0.974 to 0.993 for M2.

Each 95% confidence interval comes from 1,000 bootstrap samples of
hospitals. We kept both condition values together when sampling a
hospital. The shuffled range shows the middle 95% of correlations after
randomly reassigning one condition’s values across hospitals 1,000
times.

## Pairwise results

### Charges

``` r
pair_table("Charges")
```

| Conditions | Method | Hospitals | Spearman | 95% CI | Shuffled range |
|:---|:---|---:|---:|:---|:---|
| Heart failure / Kidney/UTI | Raw median | 143 | 0.966 | 0.948 to 0.976 | -0.164 to 0.163 |
| Heart failure / Kidney/UTI | M0 | 143 | 0.968 | 0.950 to 0.975 | -0.160 to 0.173 |
| Heart failure / Kidney/UTI | M2 | 143 | 0.989 | 0.982 to 0.992 | -0.164 to 0.162 |
| Heart failure / Respiratory infection | Raw median | 151 | 0.966 | 0.950 to 0.975 | -0.157 to 0.166 |
| Heart failure / Respiratory infection | M0 | 151 | 0.975 | 0.960 to 0.983 | -0.163 to 0.160 |
| Heart failure / Respiratory infection | M2 | 151 | 0.990 | 0.983 to 0.993 | -0.169 to 0.155 |
| Heart failure / Sepsis | Raw median | 155 | 0.967 | 0.952 to 0.975 | -0.153 to 0.168 |
| Heart failure / Sepsis | M0 | 155 | 0.972 | 0.959 to 0.978 | -0.160 to 0.162 |
| Heart failure / Sepsis | M2 | 155 | 0.993 | 0.989 to 0.995 | -0.158 to 0.164 |
| Heart failure / Stroke | Raw median | 126 | 0.958 | 0.936 to 0.970 | -0.157 to 0.169 |
| Heart failure / Stroke | M0 | 126 | 0.966 | 0.948 to 0.974 | -0.172 to 0.167 |
| Heart failure / Stroke | M2 | 126 | 0.980 | 0.966 to 0.985 | -0.181 to 0.173 |
| Respiratory infection / Kidney/UTI | Raw median | 147 | 0.974 | 0.959 to 0.981 | -0.174 to 0.165 |
| Respiratory infection / Kidney/UTI | M0 | 147 | 0.978 | 0.967 to 0.983 | -0.162 to 0.165 |
| Respiratory infection / Kidney/UTI | M2 | 147 | 0.987 | 0.976 to 0.991 | -0.160 to 0.165 |
| Respiratory infection / Sepsis | Raw median | 155 | 0.947 | 0.921 to 0.964 | -0.148 to 0.153 |
| Respiratory infection / Sepsis | M0 | 155 | 0.953 | 0.931 to 0.967 | -0.168 to 0.169 |
| Respiratory infection / Sepsis | M2 | 155 | 0.989 | 0.981 to 0.991 | -0.157 to 0.155 |
| Respiratory infection / Stroke | Raw median | 126 | 0.949 | 0.920 to 0.962 | -0.174 to 0.171 |
| Respiratory infection / Stroke | M0 | 126 | 0.958 | 0.937 to 0.968 | -0.176 to 0.175 |
| Respiratory infection / Stroke | M2 | 126 | 0.976 | 0.963 to 0.982 | -0.178 to 0.178 |
| Sepsis / Kidney/UTI | Raw median | 146 | 0.950 | 0.924 to 0.964 | -0.152 to 0.167 |
| Sepsis / Kidney/UTI | M0 | 146 | 0.954 | 0.928 to 0.968 | -0.159 to 0.163 |
| Sepsis / Kidney/UTI | M2 | 146 | 0.986 | 0.977 to 0.990 | -0.157 to 0.169 |
| Stroke / Kidney/UTI | Raw median | 125 | 0.942 | 0.911 to 0.958 | -0.169 to 0.177 |
| Stroke / Kidney/UTI | M0 | 125 | 0.952 | 0.930 to 0.964 | -0.174 to 0.173 |
| Stroke / Kidney/UTI | M2 | 125 | 0.974 | 0.959 to 0.982 | -0.167 to 0.179 |
| Stroke / Sepsis | Raw median | 126 | 0.954 | 0.930 to 0.967 | -0.175 to 0.172 |
| Stroke / Sepsis | M0 | 126 | 0.960 | 0.941 to 0.970 | -0.170 to 0.183 |
| Stroke / Sepsis | M2 | 126 | 0.977 | 0.964 to 0.982 | -0.179 to 0.175 |

### Costs

``` r
pair_table("Costs")
```

| Conditions | Method | Hospitals | Spearman | 95% CI | Shuffled range |
|:---|:---|---:|---:|:---|:---|
| Heart failure / Kidney/UTI | Raw median | 143 | 0.943 | 0.916 to 0.960 | -0.158 to 0.176 |
| Heart failure / Kidney/UTI | M0 | 143 | 0.939 | 0.905 to 0.957 | -0.177 to 0.162 |
| Heart failure / Kidney/UTI | M2 | 143 | 0.965 | 0.941 to 0.977 | -0.181 to 0.168 |
| Heart failure / Respiratory infection | Raw median | 151 | 0.895 | 0.841 to 0.932 | -0.160 to 0.157 |
| Heart failure / Respiratory infection | M0 | 151 | 0.930 | 0.890 to 0.954 | -0.163 to 0.154 |
| Heart failure / Respiratory infection | M2 | 151 | 0.959 | 0.932 to 0.973 | -0.159 to 0.166 |
| Heart failure / Sepsis | Raw median | 155 | 0.928 | 0.895 to 0.951 | -0.168 to 0.166 |
| Heart failure / Sepsis | M0 | 155 | 0.937 | 0.907 to 0.954 | -0.159 to 0.160 |
| Heart failure / Sepsis | M2 | 155 | 0.980 | 0.967 to 0.985 | -0.165 to 0.158 |
| Heart failure / Stroke | Raw median | 126 | 0.913 | 0.866 to 0.939 | -0.167 to 0.181 |
| Heart failure / Stroke | M0 | 126 | 0.924 | 0.882 to 0.946 | -0.178 to 0.166 |
| Heart failure / Stroke | M2 | 126 | 0.962 | 0.938 to 0.974 | -0.163 to 0.169 |
| Respiratory infection / Kidney/UTI | Raw median | 147 | 0.930 | 0.893 to 0.957 | -0.164 to 0.175 |
| Respiratory infection / Kidney/UTI | M0 | 147 | 0.948 | 0.921 to 0.965 | -0.161 to 0.161 |
| Respiratory infection / Kidney/UTI | M2 | 147 | 0.955 | 0.926 to 0.973 | -0.166 to 0.157 |
| Respiratory infection / Sepsis | Raw median | 155 | 0.862 | 0.783 to 0.916 | -0.154 to 0.161 |
| Respiratory infection / Sepsis | M0 | 155 | 0.888 | 0.825 to 0.931 | -0.162 to 0.155 |
| Respiratory infection / Sepsis | M2 | 155 | 0.958 | 0.934 to 0.972 | -0.152 to 0.155 |
| Respiratory infection / Stroke | Raw median | 126 | 0.824 | 0.739 to 0.885 | -0.184 to 0.186 |
| Respiratory infection / Stroke | M0 | 126 | 0.859 | 0.791 to 0.906 | -0.172 to 0.185 |
| Respiratory infection / Stroke | M2 | 126 | 0.924 | 0.881 to 0.947 | -0.173 to 0.183 |
| Sepsis / Kidney/UTI | Raw median | 146 | 0.914 | 0.861 to 0.945 | -0.169 to 0.150 |
| Sepsis / Kidney/UTI | M0 | 146 | 0.907 | 0.854 to 0.942 | -0.177 to 0.157 |
| Sepsis / Kidney/UTI | M2 | 146 | 0.961 | 0.938 to 0.976 | -0.163 to 0.159 |
| Stroke / Kidney/UTI | Raw median | 125 | 0.867 | 0.806 to 0.911 | -0.172 to 0.171 |
| Stroke / Kidney/UTI | M0 | 125 | 0.876 | 0.816 to 0.917 | -0.178 to 0.179 |
| Stroke / Kidney/UTI | M2 | 125 | 0.936 | 0.903 to 0.956 | -0.173 to 0.185 |
| Stroke / Sepsis | Raw median | 126 | 0.903 | 0.853 to 0.938 | -0.160 to 0.170 |
| Stroke / Sepsis | M0 | 126 | 0.916 | 0.867 to 0.947 | -0.185 to 0.167 |
| Stroke / Sepsis | M2 | 126 | 0.949 | 0.923 to 0.965 | -0.173 to 0.192 |

### Markup

``` r
pair_table("Markup")
```

| Conditions | Method | Hospitals | Spearman | 95% CI | Shuffled range |
|:---|:---|---:|---:|:---|:---|
| Heart failure / Kidney/UTI | Raw median | 143 | 0.980 | 0.966 to 0.987 | -0.161 to 0.168 |
| Heart failure / Kidney/UTI | M0 | 143 | 0.980 | 0.964 to 0.988 | -0.157 to 0.173 |
| Heart failure / Kidney/UTI | M2 | 143 | 0.980 | 0.965 to 0.988 | -0.175 to 0.170 |
| Heart failure / Respiratory infection | Raw median | 151 | 0.954 | 0.928 to 0.970 | -0.158 to 0.169 |
| Heart failure / Respiratory infection | M0 | 151 | 0.975 | 0.959 to 0.983 | -0.155 to 0.163 |
| Heart failure / Respiratory infection | M2 | 151 | 0.976 | 0.960 to 0.984 | -0.154 to 0.158 |
| Heart failure / Sepsis | Raw median | 155 | 0.984 | 0.974 to 0.989 | -0.159 to 0.149 |
| Heart failure / Sepsis | M0 | 155 | 0.987 | 0.976 to 0.992 | -0.149 to 0.166 |
| Heart failure / Sepsis | M2 | 155 | 0.988 | 0.977 to 0.992 | -0.149 to 0.153 |
| Heart failure / Stroke | Raw median | 126 | 0.944 | 0.906 to 0.965 | -0.174 to 0.192 |
| Heart failure / Stroke | M0 | 126 | 0.947 | 0.912 to 0.966 | -0.187 to 0.177 |
| Heart failure / Stroke | M2 | 126 | 0.954 | 0.924 to 0.971 | -0.180 to 0.178 |
| Respiratory infection / Kidney/UTI | Raw median | 147 | 0.966 | 0.943 to 0.978 | -0.165 to 0.155 |
| Respiratory infection / Kidney/UTI | M0 | 147 | 0.980 | 0.966 to 0.987 | -0.162 to 0.147 |
| Respiratory infection / Kidney/UTI | M2 | 147 | 0.979 | 0.965 to 0.987 | -0.160 to 0.166 |
| Respiratory infection / Sepsis | Raw median | 155 | 0.973 | 0.959 to 0.981 | -0.165 to 0.158 |
| Respiratory infection / Sepsis | M0 | 155 | 0.985 | 0.975 to 0.989 | -0.156 to 0.155 |
| Respiratory infection / Sepsis | M2 | 155 | 0.985 | 0.974 to 0.990 | -0.159 to 0.163 |
| Respiratory infection / Stroke | Raw median | 126 | 0.925 | 0.883 to 0.951 | -0.170 to 0.178 |
| Respiratory infection / Stroke | M0 | 126 | 0.937 | 0.899 to 0.957 | -0.166 to 0.170 |
| Respiratory infection / Stroke | M2 | 126 | 0.942 | 0.905 to 0.961 | -0.171 to 0.176 |
| Sepsis / Kidney/UTI | Raw median | 146 | 0.982 | 0.971 to 0.988 | -0.164 to 0.149 |
| Sepsis / Kidney/UTI | M0 | 146 | 0.979 | 0.962 to 0.987 | -0.161 to 0.163 |
| Sepsis / Kidney/UTI | M2 | 146 | 0.978 | 0.961 to 0.987 | -0.161 to 0.170 |
| Stroke / Kidney/UTI | Raw median | 125 | 0.938 | 0.892 to 0.966 | -0.175 to 0.185 |
| Stroke / Kidney/UTI | M0 | 125 | 0.938 | 0.895 to 0.962 | -0.173 to 0.182 |
| Stroke / Kidney/UTI | M2 | 125 | 0.944 | 0.900 to 0.965 | -0.168 to 0.168 |
| Stroke / Sepsis | Raw median | 126 | 0.951 | 0.919 to 0.971 | -0.167 to 0.173 |
| Stroke / Sepsis | M0 | 126 | 0.953 | 0.921 to 0.969 | -0.179 to 0.184 |
| Stroke / Sepsis | M2 | 126 | 0.957 | 0.929 to 0.972 | -0.188 to 0.176 |

## Hospital rankings

``` r
ranks = values |>
  group_by(condition, measure, model) |>
  mutate(pct = 100 * percent_rank(value)) |>
  ungroup()

scores = ranks |>
  group_by(hosp_id, measure, model) |>
  summarize(mean_pct = mean(pct), .groups = "drop") |>
  mutate(
    measure = recode(measure, Charges = "charge", Costs = "cost", Markup = "markup"),
    model = recode(model, "Raw median" = "raw", M0 = "m0", M2 = "m2")
  ) |>
  pivot_wider(names_from = c(model, measure), values_from = mean_pct,
              names_glue = "{model}_{measure}_pct")

hospitals = medians |>
  distinct(hosp_id, facility_name, region, ownership, latitude, longitude) |>
  left_join(eligible |> count(hosp_id, name = "n_conditions"), by = "hosp_id") |>
  left_join(q2 |> count(hosp_id, name = "n_model_conditions"), by = "hosp_id") |>
  left_join(scores, by = "hosp_id") |>
  mutate(across(c(n_conditions, n_model_conditions), ~ replace_na(.x, 0L))) |>
  arrange(hosp_id)
write_csv(hospitals, "data/hospital_consistency.csv")

complete_hospitals = hospitals |> filter(n_conditions == 5)

heat = ranks |>
  filter(model == "Raw median", measure == "Charges") |>
  inner_join(complete_hospitals |> select(hosp_id, raw_charge_pct), by = "hosp_id") |>
  mutate(hospital = fct_reorder(factor(hosp_id), raw_charge_pct))
```

The heatmap shows the 125 hospitals with at least 30 eligible stays for
all five conditions. Each row is one hospital. Yellow means a higher
median charge within that condition.

``` r
ggplot(heat, aes(condition, hospital, fill = pct)) +
  geom_tile() +
  scale_fill_viridis_c(limits = c(0, 100)) +
  labs(x = NULL, y = "Hospitals", fill = "Charge percentile") +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
        axis.text.x = element_text(angle = 25, hjust = 1))
```

![](q3_consistency_files/figure-gfm/q3-heatmap-1.png)<!-- -->

The table shows the ten highest and ten lowest average charge
percentiles. Each of the five conditions counts equally.

``` r
high = complete_hospitals |> arrange(desc(raw_charge_pct), hosp_id) |> slice_head(n = 10)
low = complete_hospitals |> arrange(raw_charge_pct, hosp_id) |> slice_head(n = 10)

tibble(
  "Highest charges" = high$facility_name, "Mean percentile (high)" = high$raw_charge_pct,
  "Lowest charges" = low$facility_name, "Mean percentile (low)" = low$raw_charge_pct
) |> knitr::kable(digits = 1)
```

| Highest charges | Mean percentile (high) | Lowest charges | Mean percentile (low) |
|:---|---:|:---|---:|
| Westchester Medical Center | 99.6 | F.F. Thompson Hospital | 4.5 |
| NYU Langone Hospital-Long Island | 98.1 | Olean General Hospital | 6.9 |
| Mid-Hudson Valley Division of Westchester Medical Center | 97.7 | UPMC Chautauqua at WCA | 7.3 |
| NewYork-Presbyterian Brooklyn Methodist Hospital | 96.4 | Mount St. Mary’s Hospital and Health Center | 8.1 |
| Long Island Community Hospital at NYU Langone Health | 95.9 | Geneva General Hospital | 8.8 |
| NYU Langone Hospital-Brooklyn | 94.2 | United Memorial Medical Center North Street Campus | 10.0 |
| North Shore University Hospital | 92.9 | Highland Hospital | 13.3 |
| New York-Presbyterian Hospital - New York Weill Cornell Center | 92.5 | The Unity Hospital of Rochester | 13.5 |
| Montefiore Med Center - Jack D Weiler Hosp of A Einstein College Div | 91.5 | Flushing Hospital Medical Center | 14.2 |
| NYU Langone Hospitals | 90.8 | Kenmore Mercy Hospital | 15.5 |
