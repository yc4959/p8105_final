# Helpers shared by every page: colours, the ggplot theme, placeholder figures,
# and the function that hands chart data to js/site.js.

site_paper = "#F5F8FB"
site_ink = "#0B1F3A"
site_muted = "#51607A"
site_rule = "#CBD6DF"
site_blue = "#0A5BC4"
site_blue_deep = "#062A5E"
site_blue_tint = "#DCE9F8"
site_teal = "#0E8F8A"

# data colours: lighter = lower, darker = higher (no red, yellow or purple)
site_low = "#A6E0D8"
site_mid = "#4B9CC9"
site_high = "#062A5E"
site_grey_cell = "#DDE3E8"

min_cases = 30

# the order used everywhere on the site (same as in the team's analysis files)
condition_levels = c("Heart failure", "Respiratory infection", "Stroke", "Sepsis", "Kidney/UTI")

theme_site = function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background = element_rect(fill = site_paper, color = NA),
      panel.background = element_rect(fill = site_paper, color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = site_rule, linewidth = 0.3),
      axis.title = element_text(color = site_muted, size = rel(0.85)),
      axis.text = element_text(color = site_ink),
      plot.title = element_text(face = "bold", color = site_ink),
      plot.subtitle = element_text(color = site_muted),
      plot.caption = element_text(color = site_muted, hjust = 0),
      strip.text = element_text(color = site_ink, face = "bold", hjust = 0),
      legend.position = "bottom"
    )
}

# light mint (low) -> blue (typical) -> navy (high); readable by lightness alone
ratio_colour = function(ratio, limit = 2) {
  position = (log(pmin(pmax(ratio, 1 / limit), limit)) / log(limit) + 1) / 2
  scales::gradient_n_pal(c(site_low, site_mid, site_high))(position)
}

# An empty framed figure that says what will go there.
# TODO (team): replace each call with the real plot.
placeholder_fig = function(title, note = "Placeholder: replace with the real figure") {
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1, fill = "#E8EEF3", color = site_muted, linetype = "dashed", linewidth = 0.4) +
    annotate("text", x = 0.5, y = 0.58, label = title, color = site_ink, size = 5.2, fontface = "bold", lineheight = 1.1) +
    annotate("text", x = 0.5, y = 0.40, label = note, color = site_muted, size = 3.6) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    theme_void() +
    theme(plot.background = element_rect(fill = site_paper, color = NA))
}

# Writes the data for one scroll-driven chart into the page.
#   marks:  one row per (mark, state) with columns id, label, shape, r, w, h, state, x, y, fill, o
#   states: one row per state with columns readout, labels (list of tibbles), guides (list of tibbles)
scrolly_script = function(marks, states) {
  marks_nested =
    marks |>
    arrange(id, state) |>
    mutate(across(c(x, y), \(v) round(v, 1))) |>
    select(-state) |>
    nest(s = c(x, y, fill, o)) |>
    select(-id)

  json =
    jsonlite::toJSON(
      list(marks = marks_nested, states = states),
      dataframe = "rows",
      auto_unbox = TRUE,
      na = "null"
    )

  cat('<script type="application/json">', json, "</script>", sep = "\n")
}

# Marks sections that still wait for a team member's results
demo_badge = '<span class="demo-badge">Draft</span>'

# ---- Team data -------------------------------------------------------------
# The analysis files in the main repository write their results to ../data.
# The site only reads those files; the functions below rename a few columns
# so every page uses the same names. The team's files are never changed here.

team_data = "../data"
severity_levels = c("Minor", "Moderate", "Major", "Extreme")

# Q1 output: one row per hospital and condition (all volumes)
read_hospital_medians = function() {
  read_csv(file.path(team_data, "hospital_medians.csv"), show_col_types = FALSE) |>
    rename(
      n_stays = n,
      charges_low = charges_ci_lower,
      charges_high = charges_ci_upper,
      costs_low = costs_ci_lower,
      costs_high = costs_ci_upper
    ) |>
    mutate(condition = fct_relevel(condition, condition_levels))
}

# Estimator output: one row per hospital, condition and severity.
# Each severity has its own typical patient, which the site calls a profile.
read_estimator_grid = function() {
  ownership =
    read_hospital_medians() |>
    distinct(hosp_id, ownership)

  read_csv(file.path(team_data, "estimator_grid.csv"), show_col_types = FALSE) |>
    rename(predicted_charges = pred_charges) |>
    left_join(ownership, by = "hosp_id") |>
    mutate(
      condition = fct_relevel(condition, condition_levels),
      severity = factor(severity, levels = severity_levels),
      ownership = replace_na(ownership, "Ownership unknown"),
      profile = str_c(severity, " severity, ", str_to_lower(age_group), ", ", los, "-day stay")
    )
}

# Q2 output: one row per hospital and condition (hospitals with 30+ stays).
# The Q2 scores are case-mix standardized geometric means in dollars; the site
# shows them relative to the typical hospital (the median score) for the condition.
read_hospital_adjusted = function() {
  read_csv(file.path(team_data, "hospital_adjusted.csv"), show_col_types = FALSE) |>
    rename(n_stays = n) |>
    group_by(condition) |>
    mutate(
      unadjusted_ratio = charges_unadjusted / median(charges_unadjusted),
      adjusted_ratio = charges_adjusted / median(charges_adjusted)
    ) |>
    ungroup() |>
    mutate(condition = fct_relevel(condition, condition_levels))
}

# Q2 cross-validation: mean RMSE (log scale) for four models, by condition and outcome
read_q2_cv = function() {
  read_csv(file.path(team_data, "q2_cv_summary.csv"), show_col_types = FALSE) |>
    mutate(
      condition = fct_relevel(condition, condition_levels),
      model = factor(
        model,
        levels = c("patient_linear", "patient_piecewise", "hospital_linear", "hospital_piecewise"),
        labels = c("Patients, linear LOS", "Patients, piecewise LOS", "Hospital + patients, linear LOS", "Hospital + patients, piecewise LOS")
      )
    )
}
