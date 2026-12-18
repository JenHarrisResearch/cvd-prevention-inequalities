# Supplementary tables from the saved primary analysis.
# Called after 01_primary.R by run_analysis.R --mode=full.

# ---- 1. Setup ---------------------------------------------------------------

SUPP_OUT <- if (exists("OUT", inherits = TRUE)) get("OUT", inherits = TRUE) else "outputs"
classified_path <- file.path(SUPP_OUT, "internal", "classified.rds")

packages_supp <- c("dplyr", "tidyr", "purrr", "readr", "gt", "broom")
missing_supp <- packages_supp[
  !vapply(packages_supp, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_supp)) {
  stop(
    "Install required packages first: install.packages(c(",
    paste(sprintf('"%s"', missing_supp), collapse = ", "),
    "))"
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(gt)
})

dir.create(file.path(SUPP_OUT, "tables"), recursive = TRUE, showWarnings = FALSE)

if (exists("classified", inherits = TRUE)) {
  supp <- get("classified", inherits = TRUE)
} else {
  if (!file.exists(classified_path)) {
    stop(
      "Cannot find ", classified_path, ". Run run_analysis.R --mode=full first or ",
      "place the saved outputs folder in the project directory."
    )
  }
  supp <- readRDS(classified_path)
}

required_supp_vars <- c(
  "PRACTICE_CODE", "quadrant", "imd_mean", "pct_top_quintile",
  "pct_75plus", "pct_ltc", "pct_mental_health", "pct_carer",
  "pct_unemployed", "hyp_prevalence", "hyp_treated_target",
  "hyp_bp_recorded", "bp_recorded_45plus", "bp_control_under80",
  "qrisk_lipid_therapy"
)
missing_vars <- setdiff(required_supp_vars, names(supp))
if (length(missing_vars)) {
  stop("The classified object is missing: ", paste(missing_vars, collapse = ", "))
}
if (anyDuplicated(supp$PRACTICE_CODE)) stop("Duplicate practice codes in classified data.")

save_supp_table <- function(data, name, title, note = "") {
  readr::write_csv(
    data,
    file.path(SUPP_OUT, "tables", paste0(name, ".csv")),
    na = ""
  )
  out <- gt(data) |>
    tab_header(title = title) |>
    tab_source_note(note) |>
    tab_style(
      style = cell_text(weight = "bold"),
      locations = cells_column_labels()
    ) |>
    opt_row_striping() |>
    tab_options(
      row.striping.background_color = "#f0f0f0",
      table.font.size = px(13),
      table.width = pct(100),
      heading.align = "left",
      source_notes.font.size = px(11)
    )
  gtsave(out, file.path(SUPP_OUT, "tables", paste0(name, ".html")))
  gtsave(out, file.path(SUPP_OUT, "tables", paste0(name, ".rtf")))
  invisible(out)
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.na(x), "Not available", formatC(x, digits = digits, format = "f"))
}

fmt_p <- function(x) {
  ifelse(
    is.na(x),
    "Not available",
    ifelse(x < 0.001, "<0.001", formatC(x, digits = 3, format = "f"))
  )
}

fmt_est_ci <- function(est, low, high, digits = 2) {
  ifelse(
    is.na(est) | is.na(low) | is.na(high),
    "Not available",
    paste0(
      formatC(est, digits = digits, format = "f"),
      " (",
      formatC(low, digits = digits, format = "f"),
      " to ",
      formatC(high, digits = digits, format = "f"),
      ")"
    )
  )
}

median_iqr <- function(x, digits = 1) {
  x <- x[is.finite(x)]
  if (!length(x)) return("Not available")
  q <- stats::quantile(x, c(0.50, 0.25, 0.75), names = FALSE)
  paste0(
    formatC(q[1], digits = digits, format = "f"),
    " (",
    formatC(q[2], digits = digits, format = "f"),
    " to ",
    formatC(q[3], digits = digits, format = "f"),
    ")"
  )
}

tidy_term <- function(model, term_name, scale = 1) {
  out <- broom::tidy(model, conf.int = TRUE) |>
    filter(.data$term == term_name)
  if (nrow(out) != 1L) stop("Could not identify model term: ", term_name)
  out |>
    transmute(
      estimate = .data$estimate * scale,
      std_error = .data$std.error * scale,
      conf_low = .data$conf.low * scale,
      conf_high = .data$conf.high * scale,
      p_value = .data$p.value
    )
}

warn_if_unexpected <- function(observed, expected, label, tolerance = 0) {
  if (!isTRUE(all.equal(as.numeric(observed), as.numeric(expected), tolerance = tolerance))) {
    warning(
      label, ": observed ", observed, ", manuscript value ", expected,
      ". Reconcile the sample and definition before publication."
    )
  }
}

# ---- 2. Core20 distribution and masked-pocket count ------------------------

# "Less deprived half" is operationalised as the lower 50% of practices after
# ordering by mean IMD; practice code breaks any exact IMD ties deterministically.
core20_data <- supp |>
  filter(is.finite(.data$imd_mean), is.finite(.data$pct_top_quintile)) |>
  arrange(.data$imd_mean, .data$PRACTICE_CODE) |>
  mutate(
    less_deprived_half = row_number() <= floor(n() / 2),
    core20_at_least_5 = .data$pct_top_quintile >= 5,
    masked_pocket = .data$less_deprived_half & .data$core20_at_least_5
  )

core20_summary_numeric <- tibble(
  practices = nrow(core20_data),
  median_core20_pct = median(core20_data$pct_top_quintile),
  minimum_core20_pct = min(core20_data$pct_top_quintile),
  maximum_core20_pct = max(core20_data$pct_top_quintile),
  core20_at_least_5_n = sum(core20_data$core20_at_least_5),
  core20_at_least_5_pct = 100 * mean(core20_data$core20_at_least_5),
  less_deprived_half_n = sum(core20_data$less_deprived_half),
  masked_pocket_n = sum(core20_data$masked_pocket),
  masked_pocket_pct_all = 100 * mean(core20_data$masked_pocket)
)

readr::write_csv(
  core20_summary_numeric,
  file.path(SUPP_OUT, "tables", "TableS_Core20_distribution_numeric.csv")
)

core20_summary_display <- tibble(
  Measure = c(
    "Practices included",
    "Median Core20 exposure, %",
    "Range of Core20 exposure, %",
    "Core20 exposure >=5%, n (%)",
    "Practices in less deprived half, n",
    "Masked-pocket practices, n (%)"
  ),
  Result = c(
    as.character(core20_summary_numeric$practices),
    fmt_num(core20_summary_numeric$median_core20_pct, 2),
    paste0(
      fmt_num(core20_summary_numeric$minimum_core20_pct, 1),
      " to ",
      fmt_num(core20_summary_numeric$maximum_core20_pct, 1)
    ),
    paste0(
      core20_summary_numeric$core20_at_least_5_n,
      " (", fmt_num(core20_summary_numeric$core20_at_least_5_pct, 1), ")"
    ),
    as.character(core20_summary_numeric$less_deprived_half_n),
    paste0(
      core20_summary_numeric$masked_pocket_n,
      " (", fmt_num(core20_summary_numeric$masked_pocket_pct_all, 1), ")"
    )
  )
)

save_supp_table(
  core20_summary_display,
  "TableS_Core20_distribution",
  "Core20 exposure and masked-pocket classification",
  paste(
    "Analysis uses the 253-practice composite sample.",
    "Core20 exposure is the percentage of registered patients living in the",
    "nationally most deprived 20% of LSOAs. The less deprived half contains",
    "the lower 50% of practices after ordering by population-weighted mean IMD.",
    "Masked-pocket practices are in this less deprived half and have Core20",
    "exposure of at least 5%. Percentages are percentages of all included practices."
  )
)

warn_if_unexpected(nrow(core20_data), 253, "Core20 analysis sample")
warn_if_unexpected(
  core20_summary_numeric$core20_at_least_5_n,
  65,
  "Practices with Core20 exposure >=5%"
)
warn_if_unexpected(
  core20_summary_numeric$masked_pocket_n,
  3,
  "Masked-pocket practices"
)

# ---- 3. Deprivation and contextual-need indicators -------------------------

context_outcomes <- c(
  pct_ltc = "Patients with a long-term condition, %",
  pct_mental_health = "Recorded long-term mental-health condition, %",
  pct_carer = "Unpaid caring, %",
  pct_unemployed = "Unemployment, %"
)

context_deprivation_numeric <- imap_dfr(context_outcomes, function(label, variable) {
  analysis_data <- supp |>
    filter(
      is.finite(.data[[variable]]),
      is.finite(.data$imd_mean),
      is.finite(.data$pct_75plus)
    )
  crude <- lm(reformulate("imd_mean", response = variable), data = analysis_data)
  adjusted <- lm(
    reformulate(c("imd_mean", "pct_75plus"), response = variable),
    data = analysis_data
  )
  bind_rows(
    tidy_term(crude, "imd_mean", scale = 10) |>
      mutate(model = "Crude", n = stats::nobs(crude)),
    tidy_term(adjusted, "imd_mean", scale = 10) |>
      mutate(model = "Adjusted for aged 75+", n = stats::nobs(adjusted))
  ) |>
    mutate(variable = variable, outcome = label, .before = 1)
})

readr::write_csv(
  context_deprivation_numeric,
  file.path(SUPP_OUT, "tables", "TableS_contextual_need_by_IMD_numeric.csv")
)

context_deprivation_display <- context_deprivation_numeric |>
  transmute(
    Outcome = .data$outcome,
    Model = .data$model,
    n = .data$n,
    `Difference per 10-point higher mean IMD (95% CI)` =
      fmt_est_ci(.data$estimate, .data$conf_low, .data$conf_high, 2),
    SE = fmt_num(.data$std_error, 2),
    p = fmt_p(.data$p_value)
  )

save_supp_table(
  context_deprivation_display,
  "TableS_contextual_need_by_IMD",
  "Associations between mean deprivation and contextual need",
  paste(
    "Unstandardised ordinary least-squares coefficients are reported per",
    "10-point increase in population-weighted mean IMD score.",
    "Adjusted models include the percentage of registered patients aged 75 years",
    "and over. Positive coefficients indicate higher recorded contextual need",
    "with greater deprivation. Associations are ecological and descriptive."
  )
)

# ---- 4. Contextual need by priority-desert classification ------------------

priority_data <- supp |>
  mutate(priority_desert = as.integer(as.character(.data$quadrant) == "Priority desert"))

context_priority_numeric <- imap_dfr(context_outcomes, function(label, variable) {
  analysis_data <- priority_data |>
    filter(
      is.finite(.data[[variable]]),
      is.finite(.data$priority_desert),
      is.finite(.data$pct_75plus)
    )
  adjusted <- lm(
    reformulate(c("priority_desert", "pct_75plus"), response = variable),
    data = analysis_data
  )
  estimate <- tidy_term(adjusted, "priority_desert")
  tibble(
    variable = variable,
    outcome = label,
    n_priority = sum(analysis_data$priority_desert == 1),
    priority_median_iqr = median_iqr(
      analysis_data[[variable]][analysis_data$priority_desert == 1]
    ),
    n_other = sum(analysis_data$priority_desert == 0),
    other_median_iqr = median_iqr(
      analysis_data[[variable]][analysis_data$priority_desert == 0]
    )
  ) |>
    bind_cols(estimate)
})

readr::write_csv(
  context_priority_numeric,
  file.path(SUPP_OUT, "tables", "TableS_contextual_need_by_priority_numeric.csv")
)

context_priority_display <- context_priority_numeric |>
  transmute(
    Outcome = .data$outcome,
    `Priority deserts, n` = .data$n_priority,
    `Priority deserts, median (IQR)` = .data$priority_median_iqr,
    `Other practices, n` = .data$n_other,
    `Other practices, median (IQR)` = .data$other_median_iqr,
    `Age-adjusted difference (95% CI)` =
      fmt_est_ci(.data$estimate, .data$conf_low, .data$conf_high, 2),
    p = fmt_p(.data$p_value)
  )

save_supp_table(
  context_priority_display,
  "TableS_contextual_need_by_priority",
  "Contextual need by priority-desert classification",
  paste(
    "Descriptive values are unweighted practice-level medians (IQR).",
    "Adjusted differences are ordinary least-squares coefficients for priority-desert",
    "versus other practices, adjusted for the percentage aged 75 years and over.",
    "Positive differences indicate higher values among priority-desert practices.",
    "Classifications are relative signals for local enquiry, not judgements of quality."
  )
)

# ---- 5. Recorded hypertension prevalence models ----------------------------

prevalence_data <- supp |>
  filter(
    is.finite(.data$hyp_prevalence),
    is.finite(.data$imd_mean),
    is.finite(.data$pct_75plus)
  )

prevalence_models <- list(
  "Mean IMD only" = lm(hyp_prevalence ~ imd_mean, data = prevalence_data),
  "Aged 75+ only" = lm(hyp_prevalence ~ pct_75plus, data = prevalence_data),
  "Mean IMD plus aged 75+" = lm(
    hyp_prevalence ~ imd_mean + pct_75plus,
    data = prevalence_data
  )
)

prevalence_terms <- list(
  "Mean IMD only" = "imd_mean",
  "Aged 75+ only" = "pct_75plus",
  "Mean IMD plus aged 75+" = c("imd_mean", "pct_75plus")
)

prevalence_model_numeric <- imap_dfr(prevalence_models, function(model, model_name) {
  fit_stats <- broom::glance(model)
  fit_n <- stats::nobs(model)
  broom::tidy(model, conf.int = TRUE) |>
    filter(.data$term %in% prevalence_terms[[model_name]]) |>
    transmute(
      model = model_name,
      predictor = recode(
        .data$term,
        imd_mean = "Mean IMD score",
        pct_75plus = "Aged 75+, %"
      ),
      n = fit_n,
      estimate = .data$estimate,
      std_error = .data$std.error,
      conf_low = .data$conf.low,
      conf_high = .data$conf.high,
      p_value = .data$p.value,
      r_squared = fit_stats$r.squared,
      adjusted_r_squared = fit_stats$adj.r.squared
    )
})

readr::write_csv(
  prevalence_model_numeric,
  file.path(SUPP_OUT, "tables", "TableS_hypertension_prevalence_models_numeric.csv")
)

prevalence_model_display <- prevalence_model_numeric |>
  transmute(
    Model = .data$model,
    Predictor = .data$predictor,
    n = .data$n,
    B = fmt_num(.data$estimate, 3),
    `95% CI` = paste0(
      fmt_num(.data$conf_low, 3), " to ", fmt_num(.data$conf_high, 3)
    ),
    SE = fmt_num(.data$std_error, 3),
    p = fmt_p(.data$p_value),
    `R-squared` = fmt_num(.data$r_squared, 3),
    `Adjusted R-squared` = fmt_num(.data$adjusted_r_squared, 3)
  )

save_supp_table(
  prevalence_model_display,
  "TableS_hypertension_prevalence_models",
  "Recorded hypertension prevalence and practice age structure",
  paste(
    "B values are unstandardised percentage-point differences per one-unit",
    "increase in the predictor. The mutually adjusted model provides the",
    "conventional deprivation coefficient conditional on the percentage aged 75+.",
    "Models are ecological and descriptive; adjustment is not formal age standardisation."
  )
)

# ---- 6. Correlations with hypertension treatment-to-target -----------------

age_fit <- lm(hyp_prevalence ~ pct_75plus, data = supp, na.action = na.exclude)
supp$hyp_prev_residual <- as.numeric(residuals(age_fit))

correlation_variables <- c(
  hyp_prevalence = "Recorded hypertension prevalence, crude",
  hyp_prev_residual = "Recorded hypertension prevalence, age-structure adjusted",
  hyp_bp_recorded = "Recent BP recording among patients with hypertension",
  bp_recorded_45plus = "BP recording among adults aged 45+",
  bp_control_under80 = "BP control among patients aged under 80",
  qrisk_lipid_therapy = "QRISK lipid treatment"
)

correlations_numeric <- imap_dfr(correlation_variables, function(label, variable) {
  keep <- is.finite(supp[[variable]]) & is.finite(supp$hyp_treated_target)
  test <- cor.test(
    supp[[variable]][keep],
    supp$hyp_treated_target[keep],
    method = "pearson"
  )
  tibble(
    variable = variable,
    indicator = label,
    n = sum(keep),
    r = unname(test$estimate),
    conf_low = unname(test$conf.int[1]),
    conf_high = unname(test$conf.int[2]),
    p_value = test$p.value
  )
})

readr::write_csv(
  correlations_numeric,
  file.path(SUPP_OUT, "tables", "TableS_treatment_correlations_numeric.csv")
)

correlations_display <- correlations_numeric |>
  transmute(
    Indicator = .data$indicator,
    n = .data$n,
    `Pearson r (95% CI)` = fmt_est_ci(
      .data$r, .data$conf_low, .data$conf_high, 2
    ),
    p = fmt_p(.data$p_value)
  )

save_supp_table(
  correlations_display,
  "TableS_treatment_correlations",
  "Correlations with hypertension treatment-to-target",
  paste(
    "Pearson correlations use pairwise-complete observations in the 253-practice",
    "composite sample. Age-structure-adjusted prevalence is the residual from",
    "unweighted ordinary least-squares regression of recorded prevalence on the",
    "percentage aged 75 years and over; it is not formal age standardisation."
  )
)

crude_r <- correlations_numeric$r[
  correlations_numeric$variable == "hyp_prevalence"
]
warn_if_unexpected(round(crude_r, 2), -0.02, "Crude prevalence-treatment correlation")

