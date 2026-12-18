# Primary CVD analysis, tables and figures.
# Run through run_analysis.R --mode=full from the project.
# Read README.md before running. R >= 4.3; no Quarto required.

# ---- 1. Configuration --------------------------------------------------------
DATA_DIR <- getOption("cvd.data_dir", "data")
OUT <- getOption("cvd.primary_out", "outputs/primary")
WIDE <- file.path(DATA_DIR, "Copy of CVD fingertips data.xlsx")
LONG <- file.path(DATA_DIR, "CVD Raw data.xlsx")
DEP <- file.path(DATA_DIR, "practice_deprivation") # CSV despite no extension
# DEP also accepts a .csv, .rds or .xlsx file.
GRADIENT_SAMPLE <- "exclude_university" # alternative: "all_practices"
SII_PROPORTION_METHOD <- "logit" # alternative: "identity"
B <- 1000L
SEED <- 2026L
LE_MEDIAN_SE <- 0.5
RETENTION_THRESHOLD <- 0.80
RUN_BOOTSTRAP <- TRUE
STRICT_COUNTS <- TRUE
EXPORT_TIFF <- isTRUE(getOption("cvd.export_tiff", FALSE))
# Figure 1 intervals describe between-practice variation within each decile.

packages <- c("dplyr", "tidyr", "purrr", "readxl", "readr", "ggplot2",
              "patchwork", "gt", "broom", "PHEindicatormethods")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install required packages first: install.packages(c(",
                          paste(sprintf('"%s"', missing), collapse = ", "), "))")
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(ggplot2)
  library(patchwork); library(gt)
})
options(dplyr.summarise.inform = FALSE, scipen = 999)
stopifnot(GRADIENT_SAMPLE %in% c("exclude_university", "all_practices"), B >= 100,
          SII_PROPORTION_METHOD %in% c("identity", "logit"))
if (!all(file.exists(c(WIDE, LONG, DEP)))) {
  stop("Missing input files: ", paste(c(WIDE, LONG, DEP)[!file.exists(c(WIDE, LONG, DEP))], collapse = ", "))
}
for (sub in c("tables", "figures", "audit", "internal"))
  dir.create(file.path(OUT, sub), recursive = TRUE, showWarnings = FALSE)
csv <- function(x, name, folder = "tables")
  readr::write_csv(x, file.path(OUT, folder, paste0(name, ".csv")), na = "")
num <- function(x) suppressWarnings(as.numeric(x))
unique_key <- function(d, label) {
  if (anyNA(d$PRACTICE_CODE) || anyDuplicated(d$PRACTICE_CODE))
    stop(label, ": missing/duplicate practice codes; resolve before joining.")
  d
}
check_count <- function(observed, expected, label) {
  if (!isTRUE(all.equal(as.numeric(observed), as.numeric(expected)))) {
    msg <- paste(label, "observed", observed, "expected", expected,
                 "-- inspect inputs/exclusions; do not change scoring to force a match.")
    if (STRICT_COUNTS) stop(msg) else warning(msg)
  }
}

# ---- 2. Table and figure style -------------------------------------------
icb_cols <- c("NHS Surrey Heartlands ICB" = "steelblue", "NHS Sussex ICB" = "coral")
theme_cvd <- theme_minimal(base_size = 11) + theme(
  legend.position = "bottom", legend.title = element_blank(),
  plot.title.position = "plot",
  plot.title = element_text(face = "bold", margin = margin(b = 6)),
  plot.subtitle = element_text(margin = margin(b = 10)),
  axis.title = element_text(face = "plain"), panel.grid.minor = element_blank(),
  strip.text = element_text(face = "bold"), plot.caption = element_text(hjust = 0))
style_cvd_gt <- function(x) x |>
  tab_style(style = cell_text(weight = "bold"), locations = cells_column_labels()) |>
  opt_row_striping() |>
  tab_options(row.striping.background_color = "#f0f0f0", table.font.size = px(13),
              table.width = pct(100), heading.align = "left", source_notes.font.size = px(11))
save_table <- function(d, name, title, note = "") {
    current_notes <- getOption("cvd.manuscript_notes", character())
    note_id <- paste(strsplit(title, " ", fixed = TRUE)[[1]][1:2], collapse = " ")
    note_id <- sub("[.]$", "", note_id)
    if (note_id %in% names(current_notes)) note <- current_notes[[note_id]]

  csv(d, name)
  g <- gt(d) |> tab_header(title = title) |> tab_source_note(note) |> style_cvd_gt()
  gtsave(g, file.path(OUT, "tables", paste0(name, ".html")))
  gtsave(g, file.path(OUT, "tables", paste0(name, ".rtf")))
  invisible(g)
}
save_plot <- function(p, name, width = 11, height = 5) {
  ggsave(file.path(OUT, "figures", paste0(name, ".pdf")), p,
         width = width, height = height, device = "pdf", useDingbats = FALSE, bg = "white")
  ggsave(file.path(OUT, "figures", paste0(name, ".png")), p,
         width = width, height = height, dpi = 300, bg = "white")
  if (EXPORT_TIFF) ggsave(file.path(OUT, "figures", paste0(name, ".tiff")), p,
         width = width, height = height, dpi = 600, compression = "lzw", bg = "white")
  invisible(p)
}

# ---- 3. Read the input workbooks -----------------------------------
keys <- c("TYPE", "PRACTICE_CODE", "PRACTICE_NAME", "ICB_CODE", "ICB_NAME")
read_fixed <- function(sheet, skip, vars) {
  x <- readxl::read_excel(WIDE, sheet = sheet, col_names = FALSE, col_types = "text")
  if (ncol(x) != length(c(keys, vars))) stop("Unexpected columns in ", sheet)
  names(x) <- c(keys, vars)
  x <- x[-seq_len(skip), ] |> filter(TYPE == "GP") |>
    mutate(across(all_of(vars), num))
  unique_key(x, sheet)
}
y <- readxl::read_excel(WIDE, sheet = "Yellow", col_names = FALSE, col_types = "text")
yn <- as.character(unlist(y[2, ], use.names = FALSE)); yn[1:5] <- keys
yn[is.na(yn) | yn == ""] <- "unused"
names(y) <- make.unique(yn)
y <- y[-c(1, 2), ] |> filter(TYPE == "GP") |>
  transmute(PRACTICE_CODE, PRACTICE_NAME, ICB_NAME,
    hyp_prevalence = num(.data[["Hypertension: QOF prevalence"]]),
    bp_recorded_45plus = num(.data[["Patients (aged 45+ yrs), who have a record of blood pressure in the last 5 yrs (denominator incl. PCAs)"]]))
y <- unique_key(y, "Yellow")
o <- read_fixed("Orange", 2, c("bp_control_under80", "bp_control_over80",
  "hyp_bp_rec_female", "hyp_bp_rec_male", "hyp_bp_recorded", "hyp_treated_female",
  "hyp_treated_male", "hyp_treated_target", "qrisk_lipid_female", "qrisk_lipid_male",
  "qrisk_lipid_therapy", "ckd_lipid_female", "ckd_lipid_male", "ckd_lipid_therapy",
  "t1dm_bp_target", "t2dm_bp_target"))
b <- read_fixed("Blue", 2, c("stroke_prev", "diabetes_prev", "ckd_prev", "hf_prev",
                             "chd_prev", "af_prev", "le_female", "le_male"))
p <- read_fixed("Purple", 3, c("pct_carer", "pct_unemployed", "pct_asian", "pct_black",
  "pct_mixed", "pct_other_ethnicity", "pct_white", "pct_learning_disab", "pct_mental_health",
  "pct_under18", "pct_0to4", "pct_15plus", "pct_5to14", "pct_65plus", "pct_75plus",
  "pct_85plus", "pct_ltc", "imd_score_ft2", "imd_rank_ft"))
dep <- if (grepl("\\.rds$", DEP, ignore.case = TRUE)) readRDS(DEP) else
  if (grepl("\\.xlsx$", DEP, ignore.case = TRUE)) readxl::read_excel(DEP) else
    readr::read_csv(DEP, show_col_types = FALSE)
dep <- unique_key(dep, "Deprivation") |>
  select(PRACTICE_CODE, list_size, imd_mean, pct_top_quintile)
d <- y
for (part in list(o, b, p)) d <- left_join(d, select(part, -any_of(keys[keys != "PRACTICE_CODE"])),
                                         by = "PRACTICE_CODE")
d <- left_join(d, dep, by = "PRACTICE_CODE") |>
  mutate(le_sex_balanced = (le_female + le_male) / 2, le_gap = le_female - le_male,
         pct_nonwhite = pct_asian + pct_black + pct_mixed + pct_other_ethnicity)
stopifnot(all(is.finite(d$imd_mean)), all(is.finite(d$list_size)), all(d$list_size > 0),
          all(is.finite(d$le_female)), all(is.finite(d$le_male)),
          all(d$ICB_NAME %in% names(icb_cols)))
check_count(nrow(d), 254, "Descriptive practices")
check_count(sum(d$list_size), 3003422, "Registered patients")
check_count(sum(d$ICB_NAME == names(icb_cols)[1]), 98, "Surrey practices")
check_count(sum(d$ICB_NAME == names(icb_cols)[2]), 156, "Sussex practices")
university <- grepl("University of Sussex", d$PRACTICE_NAME, ignore.case = TRUE)
brighton <- grepl("Brighton Station", d$PRACTICE_NAME, ignore.case = TRUE)
check_count(sum(university), 1, "University exclusion")
check_count(sum(brighton), 1, "Brighton Station exclusion")
composite <- d[!university, ]
gradient <- if (GRADIENT_SAMPLE == "all_practices") d else composite
reg_vars <- c("hyp_treated_target", "bp_control_under80", "imd_mean", "list_size", "pct_ltc", "pct_75plus", "pct_nonwhite", "le_sex_balanced")
reg <- d[!university & !brighton & complete.cases(d[, reg_vars]), ]
check_count(nrow(composite), 253, "Composite practices")
check_count(nrow(reg), 249, "Regression practices")
csv(bind_rows(mutate(d, sample = "descriptive"), mutate(gradient, sample = "gradient"),
              mutate(composite, sample = "composite"), mutate(reg, sample = "regression")) |>
      select(sample, PRACTICE_CODE, PRACTICE_NAME), "sample_membership", "internal")
saveRDS(d, file.path(OUT, "internal", "cvd_data.rds"))
csv(tibble(file = c(WIDE, LONG, DEP), md5 = unname(tools::md5sum(c(WIDE, LONG, DEP)))),
    "input_checksums", "audit")


# ---- 4. Tables 1 and supplementary contextual/missingness tables ------------
main_labels <- c(list_size = "Practice list size", imd_mean = "IMD 2025 score",
  pct_top_quintile = "Patients living in Core20 areas (%)", pct_75plus = "Aged 75+ (%)",
  pct_nonwhite = "Non-White ethnic groups (%)", pct_ltc = "Reporting a long-standing health condition (%)",
  hyp_prevalence = "Recorded hypertension prevalence (%)", bp_control_under80 = "BP control under 80 (%)",
  hyp_treated_target = "Hypertension treated to target (%)", le_female = "Female life expectancy (years)",
  le_male = "Male life expectancy (years)", le_gap = "Female-minus-male LE gap (years)")
context_labels <- c(pct_mental_health = "Long-term mental health condition (%)",
  pct_carer = "Caring responsibilities (%)", pct_unemployed = "Unemployment (%)",
  pct_learning_disab = "Learning disability (%)", pct_asian = "Asian or Asian British (%)",
  pct_black = "Black ethnic groups (%)", pct_mixed = "Mixed or multiple ethnic groups (%)",
  pct_other_ethnicity = "Other ethnic group (%)", pct_65plus = "Aged 65+ (%)", pct_85plus = "Aged 85+ (%)")
med_iqr <- function(x, digits = 1) {
  if (!any(is.finite(x))) return("Not available")
  q <- quantile(x, c(.5, .25, .75), na.rm = TRUE)
  f <- formatC(q, digits = digits, format = "f", big.mark = ",")
  paste0(f[1], " (", f[2], "–", f[3], ")")
}
describe <- function(labels, counts = FALSE) {
  groups <- c(setNames(lapply(names(icb_cols), function(g) filter(d, ICB_NAME == g)), names(icb_cols)), list(Overall = d))
  out <- tibble(Characteristic = c(if (counts) c("Practices, n", "Registered patients, n"), unname(labels)))
  for (g in names(groups)) {
    x <- groups[[g]]
    vals <- vapply(names(labels), function(v) med_iqr(x[[v]], if (v == "list_size") 0 else 1), character(1))
    out[[g]] <- c(if (counts) format(c(nrow(x), sum(x$list_size)), big.mark = ",", trim = TRUE), vals)
  }
  out
}
note1 <- "Unweighted practice-level medians (IQR), except counts and population totals. IMD: Index of Multiple Deprivation; Core20: nationally most deprived 20% of LSOAs. Availability is reported separately; missing values are not zero."
save_table(describe(main_labels, TRUE), "Table1_characteristics", "Table 1. Practice and population characteristics", note1)
save_table(describe(context_labels), "TableS_context", "Additional population characteristics", note1)
availability <- bind_rows(lapply(c(names(icb_cols), "Overall"), function(g) {
  x <- if (g == "Overall") d else filter(d, ICB_NAME == g)
  tibble(group = g, variable = unique(c(names(main_labels), names(context_labels), "hyp_bp_recorded", "bp_recorded_45plus"))) |>
    mutate(n_total = nrow(x), n_available = vapply(variable, function(v) sum(is.finite(x[[v]])), integer(1)),
           n_missing = n_total - n_available)
}))
save_table(availability, "TableS_availability", "Indicator availability",
           "Missingness is calculated from source values. Suppression cannot be distinguished from other missingness without source metadata.")

# ---- 5. One decile/summary definition shared by Table 2 and Figure 1 ---------
deciles <- function(x) x |> arrange(imd_mean, PRACTICE_CODE) |>
  mutate(dep_decile = pmin(10L, ceiling(10 * cumsum(list_size) / sum(list_size))))
age_adjust <- function(x) {
  fit <- lm(hyp_prevalence ~ pct_75plus, data = x, na.action = na.exclude)
  ok <- complete.cases(x[, c("hyp_prevalence", "pct_75plus")])
  age_ref <- weighted.mean(x$pct_75plus[ok], x$list_size[ok])
  x$hyp_prev_residual <- as.numeric(residuals(fit))
  x$hyp_prev_display <- x$hyp_prev_residual + unname(coef(fit)[1] + coef(fit)[2] * age_ref)
  x
}
aggregate_deciles <- function(x, variable) x |>
  filter(is.finite(.data[[variable]])) |> group_by(dep_decile) |>
  summarise(n = n(), population = sum(list_size),
    value = weighted.mean(.data[[variable]], list_size),
    se = sqrt(weighted.mean((.data[[variable]] - value)^2, list_size) / n()), .groups = "drop") |>
  mutate(lower95 = value - 1.96 * se, upper95 = value + 1.96 * se, variable = variable)
gradient <- age_adjust(gradient) |> deciles()
outcome_labels <- c(le_sex_balanced = "Sex-balanced life expectancy (years)",
  hyp_prevalence = "Recorded hypertension prevalence, crude (pp)",
  hyp_prev_residual = "Recorded hypertension prevalence, age-structure adjusted (pp)",
  hyp_treated_target = "Hypertension treated to target (pp)")
plot_vars <- c("le_sex_balanced", "hyp_prevalence", "hyp_prev_display", "hyp_treated_target")
summaries <- bind_rows(lapply(unique(c(names(outcome_labels), plot_vars)), function(v) aggregate_deciles(gradient, v)))
csv(summaries, "Figure1_decile_estimates")
save_table(summaries, "TableS_deciles", "Population-weighted deprivation-decile estimates",
  paste("Sample:", GRADIENT_SAMPLE, ". Deciles are assigned by cumulative registered population; practices are not split. SE = sqrt(weighted within-decile variance / number of practices). Adjusted display values are residuals shifted to the fitted value at the population-weighted mean age structure, not formally age-standardised prevalence."))

# Save the complete PHEindicatormethods estimates before formatting.
pick_field <- function(x, aliases, description) {
  clean <- function(s) gsub("[^a-z0-9]", "", tolower(s))
  hit <- match(clean(aliases), clean(names(x))); hit <- hit[!is.na(hit)]
  if (!length(hit)) stop("Cannot identify ", description, " in phe_sii output. Columns: ",
                         paste(names(x), collapse = ", "), ". Inspect outputs/audit/SII_raw.rds.")
  as.numeric(x[[hit[1]]])[1]
}
sii_raw <- function(x, v) {
  a <- aggregate_deciles(deciles(x), v)
  use_logit <- SII_PROPORTION_METHOD == "logit" && v %in% c("hyp_prevalence", "hyp_treated_target")
  if (use_logit) {
    a <- mutate(a, across(c(value, lower95, upper95), ~ .x / 100))
    if (any(a$lower95 <= 0 | a$upper95 >= 1)) stop("Logit SII requires proportion intervals strictly inside (0,1).")
  }
  PHEindicatormethods::phe_sii(group_by(a, analysis_group = 1), quantile = dep_decile, population = population,
    value = value, lower_cl = lower95, upper_cl = upper95,
    value_type = if (use_logit) 2 else 0, transform = use_logit,
    multiplier = if (use_logit) 100 else 1, repetitions = 1000000,
    rii = v != "hyp_prev_residual", confidence = .95, type = "standard")
}
set.seed(SEED)
raw_sii <- setNames(lapply(names(outcome_labels), function(v) sii_raw(gradient, v)), names(outcome_labels))
saveRDS(raw_sii, file.path(OUT, "audit", "SII_raw.rds"))

format_sii <- function(r, v, n) {

  get_result <- function(aliases, description) {
    pick_field(
      x = r,
      aliases = aliases,
      description = description
    )
  }

  tibble(
    variable = v,
    n = n,

    sii = get_result(
      c("sii"),
      "SII estimate"
    ),

    sii_lo = get_result(
      c(
        "sii_lower95_0cl",
        "sii_lower95_0"
      ),
      "SII lower 95% confidence limit"
    ),

    sii_hi = get_result(
      c(
        "sii_upper95_0cl",
        "sii_upper95_0"
      ),
      "SII upper 95% confidence limit"
    ),

    rii = if (v == "hyp_prev_residual") {
      NA_real_
    } else {
      get_result(
        c("rii"),
        "RII estimate"
      )
    },

    rii_lo = if (v == "hyp_prev_residual") {
      NA_real_
    } else {
      get_result(
        c(
          "rii_lower95_0cl",
          "rii_lower95_0"
        ),
        "RII lower 95% confidence limit"
      )
    },

    rii_hi = if (v == "hyp_prev_residual") {
      NA_real_
    } else {
      get_result(
        c(
          "rii_upper95_0cl",
          "rii_upper95_0"
        ),
        "RII upper 95% confidence limit"
      )
    }
  )
}

# ---- Identity-versus-logit SII comparison -----------------------------

sii_raw_by_method <- function(x, variable, method) {

  stopifnot(method %in% c("identity", "logit"))

  decile_data <- aggregate_deciles(deciles(x), variable)

  use_logit <- method == "logit" &&
    variable %in% c("hyp_prevalence", "hyp_treated_target")

  if (use_logit) {

    # phe_sii() requires proportions and confidence limits between 0 and 1
    decile_data <- decile_data |>
      mutate(
        across(
          c(value, lower95, upper95),
          ~ .x / 100
        )
      )

    if (any(
      decile_data$lower95 <= 0 |
      decile_data$upper95 >= 1
    )) {
      stop(
        "Logit SII cannot be calculated for ",
        variable,
        ": one or more decile confidence limits fall outside (0, 1)."
      )
    }
  }

  PHEindicatormethods::phe_sii(
    group_by(decile_data, analysis_group = 1),
    quantile = dep_decile,
    population = population,
    value = value,
    lower_cl = lower95,
    upper_cl = upper95,
    value_type = if (use_logit) 2 else 0,
    transform = use_logit,
    multiplier = if (use_logit) 100 else 1,
    repetitions = 100000,
    rii = TRUE,
    confidence = 0.95,
    type = "standard"
  )
}


compare_sii_methods <- function(x = gradient) {

  comparison_variables <- c(
    "hyp_prevalence",
    "hyp_treated_target"
  )

  comparison_long <- bind_rows(
    lapply(c("identity", "logit"), function(method) {

      # Use the same starting seed for each method
      set.seed(SEED)

      bind_rows(
        lapply(comparison_variables, function(variable) {

          result <- sii_raw_by_method(
            x = x,
            variable = variable,
            method = method
          )

          format_sii(
            r = result,
            v = variable,
            n = sum(is.finite(x[[variable]]))
          ) |>
            mutate(method = method)
        })
      )
    })
  )

  comparison_numeric <- comparison_long |>
    select(
      variable,
      method,
      n,
      sii,
      sii_lo,
      sii_hi,
      rii,
      rii_lo,
      rii_hi
    ) |>
    pivot_wider(
      names_from = method,
      values_from = c(
        sii,
        sii_lo,
        sii_hi,
        rii,
        rii_lo,
        rii_hi
      ),
      names_glue = "{method}_{.value}"
    ) |>
    mutate(
      sii_difference = logit_sii - identity_sii,
      rii_difference = logit_rii - identity_rii
    )

  comparison_display <- comparison_numeric |>
    transmute(
      Outcome = recode(
        variable,
        hyp_prevalence =
          "Recorded hypertension prevalence",
        hyp_treated_target =
          "Hypertension treated to target"
      ),
      n,
      `Identity SII (95% CI)` = sprintf(
        "%.2f (%.2f to %.2f)",
        identity_sii,
        identity_sii_lo,
        identity_sii_hi
      ),
      `Logit SII (95% CI)` = sprintf(
        "%.2f (%.2f to %.2f)",
        logit_sii,
        logit_sii_lo,
        logit_sii_hi
      ),
      `Change in SII` = sprintf(
        "%+.2f",
        sii_difference
      ),
      `Identity RII (95% CI)` = sprintf(
        "%.3f (%.3f to %.3f)",
        identity_rii,
        identity_rii_lo,
        identity_rii_hi
      ),
      `Logit RII (95% CI)` = sprintf(
        "%.3f (%.3f to %.3f)",
        logit_rii,
        logit_rii_lo,
        logit_rii_hi
      ),
      `Change in RII` = sprintf(
        "%+.3f",
        rii_difference
      )
    )

  # Save both numerical and formatted results for checking
  csv(
    comparison_numeric,
    "SII_identity_vs_logit_numeric",
    "audit"
  )

  csv(
    comparison_display,
    "SII_identity_vs_logit_display",
    "audit"
  )

  cat(
    "\n\n",
    "IDENTITY-SCALE VERSUS LOGIT-SCALE SII/RII\n",
    "Positive differences mean logit minus identity.\n\n",
    sep = ""
  )

  print(
    comparison_display,
    n = Inf,
    width = Inf
  )

  invisible(
    list(
      numeric = comparison_numeric,
      display = comparison_display,
      long = comparison_long
    )
  )
}


sii_method_check <- compare_sii_methods()

sii <- bind_rows(lapply(names(outcome_labels), function(v)
  format_sii(raw_sii[[v]], v, sum(is.finite(gradient[[v]])))))
csv(sii, "Table2_numeric")
t2 <- sii |> transmute(Outcome = unname(outcome_labels[variable]), n,
  `SII (95% CI)` = sprintf("%.2f (%.2f to %.2f)", sii, sii_lo, sii_hi),
  `RII (95% CI)` = ifelse(is.na(rii), "Not applicable", sprintf("%.3f (%.3f to %.3f)", rii, rii_lo, rii_hi)))
save_table(t2, "Table2_inequalities", "Table 2. Principal deprivation inequalities",
  paste("SII: slope index of inequality, most minus least deprived; RII: relative index, most / least deprived. pp: percentage points. Hypertension age-structure adjustment uses residualisation on the proportion aged 75+; it is not formal age standardisation. RII is not applicable to zero-centred residuals. Proportion SII method:", SII_PROPORTION_METHOD, "; approximate decile SEs."))
# Compare estimates with and without the university practice.
sample_audit <- bind_rows(lapply(c("all_practices", "exclude_university"), function(s) {
  x <- age_adjust(if (s == "all_practices") d else composite)
  bind_rows(lapply(names(outcome_labels), function(v)
    format_sii(sii_raw(x, v), v, sum(is.finite(x[[v]]))))) |> mutate(sample = s)
}))
csv(sample_audit, "SII_sample_comparison", "audit")
# ---- 6. Main Figure 1 -------------------------------------------------------
one_gradient <- function(v, title, ylab) {
  a <- filter(summaries, variable == v)
  ggplot(a, aes(dep_decile, value)) +
    geom_errorbar(aes(ymin = lower95, ymax = upper95), width = .15, colour = "steelblue") +
    geom_line(colour = "steelblue", linewidth = .7) +
    geom_point(colour = "steelblue", size = 2) +
    scale_x_continuous(breaks = 1:10) +
    labs(title = title, subtitle = paste0("n = ", sum(a$n), " practices"),
         x = "Deprivation decile", y = ylab) + theme_cvd
}
pa <- one_gradient("le_sex_balanced", "Sex-balanced life expectancy", "Years")
pbdat <- filter(summaries, variable %in% c("hyp_prevalence", "hyp_prev_display")) |>
  mutate(series = ifelse(variable == "hyp_prevalence", "Crude", "Age-structure adjusted"))
pb <- ggplot(pbdat, aes(dep_decile, value, colour = series, shape = series, linetype = series)) +
  geom_errorbar(aes(ymin = lower95, ymax = upper95), width = .12, position = position_dodge(.16)) +
  geom_line(linewidth = .7, position = position_dodge(.16)) +
  geom_point(size = 2, position = position_dodge(.16)) +
  scale_colour_manual(values = c("Crude" = "steelblue", "Age-structure adjusted" = "coral")) +
  scale_x_continuous(breaks = 1:10) + labs(title = "Recorded hypertension prevalence",
    subtitle = paste0("n = ", sum(is.finite(gradient$hyp_prevalence)), " practices"),
    x = "Deprivation decile", y = "Prevalence / shifted residual (%)") + theme_cvd
pc <- one_gradient("hyp_treated_target", "Hypertension treated to target", "Treated to target (%)")
figure1 <- (pa | pb | pc) + plot_layout(guides = "collect") + plot_annotation(tag_levels = "A",
  caption = "1 = least deprived; 10 = most deprived. Population-weighted means with approximate 95% intervals.\nAdjusted prevalence is shifted for display; not formal age standardisation.") & theme(legend.position = "bottom")
save_plot(figure1, "Figure1_deprivation_gradients", 13, 5.2)

# ---- 7. Canonical classifier and Figure 2 -----------------------------------
base_vars <- c("hyp_treated_target", "hyp_bp_recorded", "bp_recorded_45plus")
morb_vars <- c("chd_prev", "stroke_prev", "hf_prev", "diabetes_prev")
quad_levels <- c("Priority desert", "Watch", "Maintain", "Investigate")
quad_cols <- c("Priority desert" = "#D55E00", "Watch" = "#E69F00",
               "Maintain" = "#009E73", "Investigate" = "#0072B2")
z <- function(x) as.numeric(scale(x))
quadrant <- function(prev, burden) {
  ph <- prev > median(prev, na.rm = TRUE); bh <- burden > median(burden, na.rm = TRUE)
  case_when(!ph & bh ~ "Priority desert", ph & bh ~ "Watch", ph & !bh ~ "Maintain",
            !ph & !bh ~ "Investigate", TRUE ~ NA_character_)
}
score <- function(x, prevention = base_vars, adjusted = TRUE) {
  le <- rowMeans(cbind(z(-x$le_female), z(-x$le_male)))
  m <- sapply(morb_vars, function(v) {
    a <- if (adjusted) residuals(lm(x[[v]] ~ x$pct_75plus, na.action = na.exclude)) else x[[v]]
    z(a)
  })
  x$prevention <- rowMeans(sapply(prevention, function(v) z(x[[v]])), na.rm = TRUE)
  x$burden <- rowMeans(cbind(le, m), na.rm = TRUE)
  if (any(!is.finite(x$prevention)) || any(!is.finite(x$burden))) stop("Unscorable practices")
  x$quadrant <- factor(quadrant(x$prevention, x$burden), levels = quad_levels)
  x$n_prevention_components <- rowSums(!is.na(x[, prevention]))
  x
}
classified <- score(composite)
qcounts <- count(classified, quadrant, .drop = FALSE)
csv(qcounts, "quadrant_counts", "audit")
for (i in seq_along(quad_levels)) check_count(qcounts$n[match(quad_levels[i], qcounts$quadrant)],
                                             c(64, 62, 64, 63)[i], quad_levels[i])
saveRDS(classified, file.path(OUT, "internal", "classified.rds"))
csv(select(classified, PRACTICE_CODE, quadrant, prevention, burden, n_prevention_components),
    "classification_membership", "internal")
legend_labels <- setNames(paste0(qcounts$quadrant, " (n = ", qcounts$n, ")"), qcounts$quadrant)
figure2 <- ggplot(classified, aes(prevention, burden, colour = quadrant)) +
  geom_vline(xintercept = median(classified$prevention), linetype = "dashed", colour = "grey50") +
  geom_hline(yintercept = median(classified$burden), linetype = "dashed", colour = "grey50") +
  geom_point(size = 2.5, alpha = .8) + scale_colour_manual(values = quad_cols, labels = legend_labels) +
  labs(title = "Burden and prevention performance", subtitle = "Relative within-region classification",
    x = "Prevention score (higher = stronger performance)", y = "Burden score (higher = greater burden)",
    caption = "Dashed lines mark sample medians. Three practices use one available prevention component.\nPractice names are omitted; classifications are signals for local enquiry, not quality judgements.") + theme_cvd
save_plot(figure2, "Figure2_burden_prevention", 9, 7)

# ---- 8. Treatment model, regression tables and diagnostics ------------------
model <- lm(hyp_treated_target ~ imd_mean + log(list_size) + pct_ltc, data = reg)
reg$residual <- residuals(model); reg$residual_z <- z(reg$residual)
flag <- function(rz) ifelse(rz >= 1.5, "Potential positive deviant",
                          ifelse(rz <= -1.5, "Support/review", "Broadly as expected"))
reg$flag <- flag(reg$residual_z)
flag_cols <- c("Potential positive deviant" = "#009E73", "Support/review" = "#D55E00",
               "Broadly as expected" = "grey65")
models_le <- list("Deprivation" = lm(le_sex_balanced ~ imd_mean, data = reg),
  "Plus age" = lm(le_sex_balanced ~ imd_mean + pct_75plus, data = reg),
  "Plus prevention" = lm(le_sex_balanced ~ imd_mean + pct_75plus + hyp_treated_target + bp_control_under80, data = reg))
save_table(bind_rows(lapply(names(models_le), function(nm) broom::glance(models_le[[nm]]) |> mutate(model = nm))),
  "TableS_LE_models", "Life-expectancy model summaries", "Common complete-case regression sample; coefficients are descriptive, not causal.")
coefs <- bind_rows(broom::tidy(model, conf.int = TRUE) |> mutate(model = "Treatment"),
                  broom::tidy(models_le[["Plus age"]], conf.int = TRUE) |> mutate(model = "Life expectancy"))
save_table(coefs, "TableS_model_coefficients", "Regression coefficients", "Unstandardised coefficients; model-specific units.")
diag <- broom::augment(model)
pdiag1 <- ggplot(diag, aes(.fitted, .resid)) + geom_point(colour = "steelblue", alpha = .7) +
  geom_hline(yintercept = 0, linetype = "dashed") + geom_smooth(method = "loess", se = FALSE, colour = "coral") +
  labs(title = "Residuals versus fitted", x = "Fitted treatment (%)", y = "Residual (pp)") + theme_cvd
pdiag2 <- ggplot(diag, aes(sample = .std.resid)) + stat_qq(colour = "steelblue") + stat_qq_line(colour = "coral") +
  labs(title = "Normal Q-Q", x = "Theoretical quantile", y = "Standardised residual") + theme_cvd
save_plot(pdiag1 | pdiag2, "FigureS_model_diagnostics", 10, 4.5)

# ---- 9. Long source: denominator integrity before measurement bootstrap -----
read_long <- function(sheet) {
  x <- readxl::read_excel(LONG, sheet = sheet)
  x |> filter(.data[["Area Type"]] == "GPs") |>
    transmute(PRACTICE_CODE = .data[["Area Code"]], indicator_id = num(.data[["Indicator ID"]]),
      indicator_name = .data[["Indicator Name"]], sex = .data[["Sex"]], period = as.character(.data[["Time period"]]),
      value = num(.data[["Value"]]), count = num(.data[["Count"]]), denominator = num(.data[["Denominator"]]))
}
long <- bind_rows(lapply(c("Yellow", "Orange", "Blue"), read_long))
id_map <- c(hyp_treated_target = 94140, hyp_bp_recorded = 94138, bp_recorded_45plus = 91262,
            qrisk_lipid_therapy = 94141, chd_prev = 273, stroke_prev = 212, hf_prev = 262, diabetes_prev = 241)
denoms <- long |> filter(PRACTICE_CODE %in% d$PRACTICE_CODE, sex == "Persons", indicator_id %in% id_map) |>
  mutate(variable = names(id_map)[match(indicator_id, id_map)])
duplicates <- denoms |> count(PRACTICE_CODE, variable) |> filter(n != 1)
if (nrow(duplicates)) stop("Repeated count/denominator rows. Select the matching source period explicitly.")
source_compare <- d |> select(PRACTICE_CODE, all_of(names(id_map))) |>
  pivot_longer(-PRACTICE_CODE, names_to = "variable", values_to = "wide_value") |>
  left_join(denoms, by = c("PRACTICE_CODE", "variable")) |>
  mutate(difference = value - wide_value,
    valid_binomial = is.finite(count) & is.finite(denominator) & denominator >= 1 & count >= 0 & count <= denominator,
    count_rate_difference = 100 * count / denominator - wide_value)
csv(source_compare, "bootstrap_source_checks", "internal")
if (any(abs(source_compare$difference) > .15, na.rm = TRUE))
  stop("Wide and long published values disagree by >0.15 pp. Inspect bootstrap_source_checks.csv; check periods/IDs.")
rate_discrepancies <- source_compare |> filter(valid_binomial, is.finite(wide_value), abs(count_rate_difference) > .15)
csv(rate_discrepancies, "count_rate_discrepancies", "internal")
if (nrow(rate_discrepancies)) warning(
  "Some published counts/denominators do not reproduce the published percentage. ",
  "Binomial bootstrap draws are centred on count/denominator, ",
  "not exactly the published percentage. Review count_rate_discrepancies.csv before finalising stability results.")
csv(distinct(denoms, variable, indicator_id, indicator_name, period), "TableS_indicator_sources")
draw_prop <- function(values, counts, denominators) {
  ok <- is.finite(values) & is.finite(counts) & is.finite(denominators) & denominators >= 1 &
    counts >= 0 & counts <= denominators
  out <- values # NA stays NA; observed values without valid sampling inputs stay fixed
  out[ok] <- 100 * rbinom(sum(ok), round(denominators[ok]), counts[ok] / denominators[ok]) / round(denominators[ok])
  out
}
den_wide <- denoms |> select(PRACTICE_CODE, variable, count, denominator) |>
  pivot_wider(names_from = variable, values_from = c(count, denominator), names_glue = "{variable}__{.value}")
expected_denom_cols <- as.vector(outer(c(base_vars, morb_vars), c("count", "denominator"), paste, sep = "__"))
if (!all(expected_denom_cols %in% names(den_wide))) stop("Missing component count/denominator columns in raw extract.")

# ---- 10. Both bootstraps and Main Figure 3 ----------------------------------
if (RUN_BOOTSTRAP) {
  set.seed(SEED + 1L)
  boot <- left_join(composite, den_wide, by = "PRACTICE_CODE")
  le_se <- LE_MEDIAN_SE * sqrt(median(boot$list_size) / boot$list_size)
  labels <- matrix(NA_character_, nrow(boot), B)
  for (j in seq_len(B)) {
    x <- boot
    # Female and male life-expectancy errors are sampled independently.
    x$le_female <- rnorm(nrow(x), x$le_female, le_se)
    x$le_male <- rnorm(nrow(x), x$le_male, le_se)
    for (v in c(base_vars, morb_vars)) x[[v]] <- draw_prop(x[[v]], x[[paste0(v, "__count")]], x[[paste0(v, "__denominator")]])
    labels[, j] <- as.character(score(x)$quadrant)
    if (j %% 100 == 0) message("Quadrant bootstrap: ", j, "/", B)
  }
  probs <- sapply(quad_levels, function(q) rowMeans(labels == q))
  baseline_labels <- as.character(classified$quadrant)
  retention <- probs[cbind(seq_len(nrow(boot)), match(baseline_labels, quad_levels))]
  stability <- tibble(PRACTICE_CODE = boot$PRACTICE_CODE, baseline = baseline_labels,
    retention = retention, modal = quad_levels[max.col(probs, ties.method = "first")],
    priority_probability = probs[, "Priority desert"])
  csv(stability, "classification_stability", "internal")
  counts <- colSums(labels == "Priority desert")
  count_summary <- tibble(baseline = sum(baseline_labels == "Priority desert"), replicates = B,
    median = median(counts), q1 = unname(quantile(counts, .25)), q3 = unname(quantile(counts, .75)),
    minimum = min(counts), maximum = max(counts),
    retained_80pct = sum(retention[baseline_labels == "Priority desert"] >= RETENTION_THRESHOLD),
    modal_priority = sum(stability$modal[baseline_labels == "Priority desert"] == "Priority desert"))
  save_table(count_summary, "TableS_classifier_stability", "Classification stability",
    "Measurement-error bootstrap; proportions sampled binomially; life-expectancy SE assumed from list size. Retention refers to the baseline category, not the modal-category probability.")
  csv(tibble(replicate = seq_len(B), count = counts), "bootstrap_priority_counts", "audit")
  set.seed(SEED + 2L)
  rb <- left_join(reg, den_wide, by = "PRACTICE_CODE")
  flags <- matrix(NA_character_, nrow(rb), B)
  for (j in seq_len(B)) {
    rb$y_boot <- draw_prop(rb$hyp_treated_target, rb$hyp_treated_target__count, rb$hyp_treated_target__denominator)
    fit <- lm(y_boot ~ imd_mean + log(list_size) + pct_ltc, data = rb)
    flags[, j] <- flag(z(residuals(fit)))
  }
  reg$flag_retention <- rowMeans(flags == matrix(reg$flag, nrow(reg), B))
  csv(select(reg, PRACTICE_CODE, flag, residual, residual_z, flag_retention), "flag_stability", "internal")
  flag_summary <- reg |> group_by(flag) |> summarise(n = n(),
    retained_80pct = sum(flag_retention >= RETENTION_THRESHOLD), median_retention = median(flag_retention), .groups = "drop")
  save_table(flag_summary, "TableS_flag_stability", "Learning and support signal stability",
             "Treatment count/denominator bootstrap; model refitted in every replicate; residual z thresholds +/-1.5.")
  f3a <- ggplot(tibble(count = counts), aes(count)) + geom_histogram(binwidth = 1, fill = "steelblue", colour = "white") +
    geom_vline(xintercept = sum(baseline_labels == "Priority desert"), colour = "coral", linetype = "dashed") +
    labs(title = "Priority-desert count", x = "Practices classified as priority deserts", y = "Bootstrap replicates") + theme_cvd
  pd <- filter(stability, baseline == "Priority desert") |> arrange(retention) |> mutate(rank = row_number())
  f3b <- ggplot(pd, aes(rank, retention)) + geom_hline(yintercept = RETENTION_THRESHOLD, linetype = "dashed", colour = "grey50") +
    geom_point(colour = "steelblue", size = 1.8) + scale_y_continuous(limits = c(0, 1), labels = scales::label_percent()) +
    labs(title = "Priority-desert retention", x = "Baseline priority deserts, ranked", y = "Replicates retaining classification") + theme_cvd
  rr <- arrange(reg, residual_z) |> mutate(rank = row_number())
  f3c <- ggplot(rr, aes(rank, residual_z, colour = flag)) + geom_hline(yintercept = c(-1.5, 1.5), linetype = "dashed", colour = "grey50") +
    geom_point(size = 1.8) + scale_colour_manual(values = flag_cols) +
    labs(title = "Context-adjusted signals", x = "Practices, ranked by residual", y = "Treatment residual z score") + theme_cvd
  figure3 <- (f3a | f3b | f3c) + plot_layout(guides = "collect") + plot_annotation(tag_levels = "A",
    caption = "Panels A-B: measurement-error bootstrap. Panel C: baseline treatment-model residual signals; not causal effects.\nPotential learning/support signals require local validation; bootstrap retention is reported separately.") & theme(legend.position = "bottom")
  save_plot(figure3, "Figure3_stability_and_learning", 13, 5.2)
  saveRDS(list(quadrant = labels, flags = flags, seed = SEED, B = B), file.path(OUT, "internal", "bootstrap_draws.rds"))
}


# Table S7: practice characteristics and outcomes by deprivation decile

# Check that each practice has one classification.
stopifnot(!anyDuplicated(classified$PRACTICE_CODE))

s2_data <- gradient |>
  dplyr::select(
    PRACTICE_CODE, dep_decile, list_size, imd_mean,
    le_sex_balanced, hyp_treated_target, pct_top_quintile
  ) |>
  dplyr::left_join(
    classified |>
      dplyr::select(PRACTICE_CODE, quadrant),
    by = "PRACTICE_CODE"
  )

# Require a classification for every included practice.
if (anyNA(s2_data$quadrant)) {
  stop(
    "Some gradient practices have no quadrant classification. ",
    "Check that GRADIENT_SAMPLE is 'exclude_university'."
  )
}

weighted_mean_available <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (!any(keep)) return(NA_real_)
  weighted.mean(x[keep], w[keep])
}

# Retain unrounded estimates for reproducibility
table_s2_numeric <- s2_data |>
  dplyr::group_by(dep_decile) |>
  dplyr::summarise(
    n_practices = dplyr::n(),
    mean_imd = weighted_mean_available(imd_mean, list_size),
    life_expectancy = weighted_mean_available(
      le_sex_balanced, list_size
    ),
    n_treatment = sum(is.finite(hyp_treated_target)),
    treatment = weighted_mean_available(
      hyp_treated_target, list_size
    ),
    core20_median = median(pct_top_quintile, na.rm = TRUE),
    priority_deserts = sum(quadrant == "Priority desert"),
    .groups = "drop"
  ) |>
  dplyr::arrange(dep_decile)

readr::write_csv(
  table_s2_numeric,
  file.path(OUT, "tables", "TableS2_decile_summary_numeric.csv")
)

# Format the publication table
one_decimal <- function(x) {
  formatC(round(x, 1), format = "f", digits = 1)
}

table_s2 <- table_s2_numeric |>
  dplyr::transmute(
    Decile = dep_decile,
    `Practices, n` = n_practices,
    `Mean IMD` = one_decimal(mean_imd),
    `Sex-balanced LE, years` = one_decimal(life_expectancy),
    `Treatment data, n` = n_treatment,
    `Hypertension treated, %` = one_decimal(treatment),
    `Core20 median, %` = one_decimal(core20_median),
    `Priority deserts, n` = priority_deserts
  )

save_table(
  table_s2,
  "TableS2_decile_summary",
  "Table S2. Practice characteristics and outcomes by deprivation decile",
  paste(
    "Decile 1 = least deprived; decile 10 = most deprived.",
    "Practices were ranked by mean IMD and grouped using cumulative",
    "registered population; practices were not split across boundaries.",
    "Mean IMD, sex-balanced life expectancy and hypertension treatment",
    "are weighted by practice list size.",
    "Treatment estimates include only practices with available values",
    "and are not pooled hypertension-denominator achievement rates.",
    "Core20 exposure is the unweighted median practice percentage of",
    "registered patients living in the nationally most deprived 20% of LSOAs.",
    "Priority-desert counts use the primary quadrant classification.",
    "University of Sussex is excluded.",
    "IMD = Index of Multiple Deprivation; LE = life expectancy."
  )
)

print(table_s2)
# ---- 11. Supporting empirical displays -------------------------------------
scatter_data <- gradient |> select(ICB_NAME, imd_mean, all_of(c("le_sex_balanced", "hyp_prevalence", "hyp_treated_target"))) |>
  pivot_longer(-c(ICB_NAME, imd_mean), names_to = "outcome", values_to = "value")
scatter <- ggplot(scatter_data, aes(imd_mean, value, colour = ICB_NAME)) + geom_point(alpha = .7) +
  geom_smooth(method = "lm", se = TRUE, colour = "grey30") + scale_colour_manual(values = icb_cols) +
  facet_wrap(~outcome, scales = "free_y", labeller = as_labeller(gsub("(pp)", "(%)", outcome_labels, fixed = TRUE))) +
  labs(x = "Practice mean IMD score", y = NULL, title = "Practice-level deprivation gradients") + theme_cvd
save_plot(scatter, "FigureS_practice_gradients", 12, 5)
corvars <- c(base_vars, "qrisk_lipid_therapy", "bp_control_under80", morb_vars, "le_sex_balanced")
cm <- cor(composite[, corvars], use = "pairwise.complete.obs")
ct <- as.data.frame(as.table(cm)); names(ct) <- c("indicator1", "indicator2", "r")
save_table(ct, "TableS_correlations", "Indicator correlation matrix", "Pearson correlations; pairwise complete observations.")
save_plot(ggplot(ct, aes(indicator1, indicator2, fill = r)) + geom_tile() +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", limits = c(-1, 1)) +
  coord_equal() + labs(x = NULL, y = NULL, title = "Indicator correlations") + theme_cvd +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)), "FigureS_correlations", 10, 9)
kappa <- function(a, b) {
  t <- table(factor(a, levels = quad_levels), factor(b, levels = quad_levels)); n <- sum(t)
  po <- sum(diag(t)) / n; pe <- sum(rowSums(t) * colSums(t)) / n^2
  (po - pe) / (1 - pe)
}
variants <- list("QRISK added" = score(composite, c(base_vars, "qrisk_lipid_therapy")),
  "Unadjusted morbidity" = score(composite, adjusted = FALSE),
  "Complete prevention components" = score(composite[complete.cases(composite[, base_vars]), ]))
sens <- bind_rows(lapply(names(variants), function(nm) {
  a <- variants[[nm]]; ref <- classified$quadrant[match(a$PRACTICE_CODE, classified$PRACTICE_CODE)]
  tibble(specification = nm, n = nrow(a), priority_deserts = sum(a$quadrant == "Priority desert"),
    kappa = kappa(ref, a$quadrant), removed_from_priority = sum(ref == "Priority desert" & a$quadrant != "Priority desert"),
    added_to_priority = sum(ref != "Priority desert" & a$quadrant == "Priority desert"))
}))
save_table(sens, "TableS_composite_sensitivity", "Composite sensitivity analyses",
  "Scores and median thresholds are re-estimated within each sensitivity sample. Complete-component restriction is supplementary, not a replacement for the primary classifier.")
thresholds <- tibble(definition = c("Residual z >= 1.5", "Residual z <= -1.5", "Top residual decile", "Bottom residual decile"),
  n = c(sum(reg$residual_z >= 1.5), sum(reg$residual_z <= -1.5),
        sum(reg$residual >= quantile(reg$residual, .9)), sum(reg$residual <= quantile(reg$residual, .1))))
save_table(thresholds, "TableS_residual_thresholds", "Residual threshold sensitivity")
capture.output(sessionInfo(), file = file.path(OUT, "audit", "sessionInfo.txt"))
saveRDS(list(gradient_sample = GRADIENT_SAMPLE, sii_method = SII_PROPORTION_METHOD, seed = SEED, B = B,
  le_se_at_median = LE_MEDIAN_SE, retention_threshold = RETENTION_THRESHOLD), file.path(OUT, "audit", "configuration.rds"))
message("Finished. Review outputs/audit and all figures before using in the manuscript.")

