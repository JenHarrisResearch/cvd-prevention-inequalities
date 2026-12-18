# Publication tables and figures from saved analysis results.
# HTML and RTF tables use base R or gt.

run_cvd_revision_exports <- function(input_dir = NULL,
    checks_dir = "revision_checks_R", output_dir = "revision_tables_figures",
    table_engine = c("auto", "gt", "base"), export_tiff = TRUE) {
  table_engine <- match.arg(table_engine)
  if (is.null(input_dir)) {
    candidates <- c("outputs", "outputs+validation", "analysis_work")
    ok <- file.exists(file.path(candidates, "internal", "classified.rds"))
    if (!any(ok)) stop("Set input_dir to the folder containing internal/classified.rds.")
    input_dir <- candidates[which(ok)[1L]]
  }
  required <- c("01_targeting_comparison", "02_age_adjustment_sensitivity",
    "03_composite_membership_overlap", "05_treatment_coefficients",
    "05_treatment_practice_diagnostics", "06_treatment_model_sensitivity",
    "07_treatment_leave_one_out_runs", "07_treatment_leave_one_out_retention",
    "08_residual_threshold_sensitivity", "09_priority_bootstrap_scenarios",
    "10_flag_bootstrap_scenarios", "11_priority_followup_stability",
    "11_candidate_followup_stability")
  paths <- file.path(checks_dir, paste0(required, ".csv"))
  if (!all(file.exists(paths))) stop("Missing sensitivity result files: ",
    paste(basename(paths[!file.exists(paths)]), collapse = ", "),
    ". Run run_analysis.R --mode=sensitivities, or set checks_dir to a completed sensitivity folder.")
  inpath <- normalizePath(input_dir, mustWork = TRUE)
  checkpath <- normalizePath(checks_dir, mustWork = TRUE)
  outpath <- normalizePath(output_dir, mustWork = FALSE)
  if (outpath %in% c(inpath, checkpath)) stop("Use a separate output_dir.")
  td <- file.path(output_dir, "tables"); fd <- file.path(output_dir, "figures")
  dir.create(td, recursive = TRUE, showWarnings = FALSE)
  dir.create(fd, recursive = TRUE, showWarnings = FALSE)
  read_csv <- function(path) read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  get_check <- function(name) read_csv(file.path(checks_dir, paste0(name, ".csv")))
  get_original <- function(path) read_csv(file.path(input_dir, path))
  d <- readRDS(file.path(input_dir, "internal", "classified.rds")); class(d) <- "data.frame"
  flags <- get_original("internal/flag_stability.csv")
  stability <- get_original("internal/classification_stability.csv")
  counts <- get_original("audit/bootstrap_priority_counts.csv")$count
  diag <- get_check("05_treatment_practice_diagnostics")
  stopifnot(!anyDuplicated(d$PRACTICE_CODE), !anyDuplicated(flags$PRACTICE_CODE),
    !anyDuplicated(stability$PRACTICE_CODE), !anyDuplicated(diag$PRACTICE_CODE))
  # Check practice identifiers before joining the panel datasets.
  stopifnot(setequal(stability$PRACTICE_CODE, d$PRACTICE_CODE),
    setequal(diag$PRACTICE_CODE, flags$PRACTICE_CODE))
  m <- match(flags$PRACTICE_CODE, diag$PRACTICE_CODE)
  stopifnot(identical(flags$flag, diag$flag[m]),
    max(abs(flags$residual_z - diag$residual_z[m])) < 1e-8)
  priority_label <- "Priority desert" # Original data label retained internally.
  primary <- d$quadrant == priority_label
  stopifnot(nrow(d) == 253L, sum(primary) == 64L, length(counts) == 1000L,
    all(is.finite(counts)), all(counts == as.integer(counts)),
    nrow(flags) == 249L,
    sum(flags$flag == "Potential positive deviant") == 14L,
    sum(flags$flag == "Support/review") == 13L)

  fmt <- function(x, digits = 2) ifelse(is.na(x), "Not available",
    formatC(x, format = "f", digits = digits))
  interval <- function(lo, hi, digits = 2) paste0(fmt(lo, digits), " to ", fmt(hi, digits))
  estimate <- function(b, lo, hi, digits = 2)
    paste0(fmt(b, digits), " (", interval(lo, hi, digits), ")")
  html_escape <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  rtf_escape <- function(x) vapply(as.character(x), function(s) {
    paste(vapply(utf8ToInt(enc2utf8(s)), function(n) {
      if (n == 92L) "\\\\" else if (n == 123L) "\\{" else if (n == 125L) "\\}"
      else if (n == 10L) "\\line " else if (n > 127L) paste0("\\u", if(n > 32767) n-65536 else n, "?")
      else intToUtf8(n)
    }, character(1)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  use_gt <- table_engine != "base" && requireNamespace("gt", quietly = TRUE)
  if (table_engine == "gt" && !use_gt) stop("Install gt or use table_engine = 'auto'.")
  captions <- character(); table_objects <- list()
  save_table <- function(x, name, title, note, widths = NULL) {
    current_notes <- getOption("cvd.manuscript_notes", character())
    note_id <- paste(strsplit(title, " ", fixed = TRUE)[[1]][1:2], collapse = " ")
    note_id <- sub("[.]$", "", note_id)
    if (note_id %in% names(current_notes)) note <- current_notes[[note_id]]

    write.csv(x, file.path(td, paste0(name, ".csv")), row.names = FALSE, na = "")
    if (use_gt) {
      g <- gt::gt(x) |>
        gt::tab_header(title = title) |>
        gt::tab_source_note(note) |>
        gt::tab_style(style = gt::cell_text(weight = "bold"),
          locations = gt::cells_column_labels()) |>
        gt::opt_row_striping() |>
        gt::tab_options(row.striping.background_color = "#f0f0f0",
          table.font.names = c("Arial", "Helvetica", "sans-serif"),
          table.font.size = gt::px(13), table.width = gt::pct(100),
          heading.align = "left", source_notes.font.size = gt::px(11))
      gt::gtsave(g, file.path(td, paste0(name, ".html")))
      gt::gtsave(g, file.path(td, paste0(name, ".rtf")))
      table_objects[[name]] <<- g
    } else {
      hrow <- function(v, tag = "td") paste0("<tr>", paste0("<", tag, ">",
        html_escape(as.character(v)), "</", tag, ">", collapse = ""), "</tr>")
      h <- c('<!doctype html><html lang="en"><meta charset="utf-8">',
        '<style>body{font-family:Arial,Helvetica,sans-serif;margin:28px}table{border-collapse:collapse;width:100%;font-size:13px;border-top:2px solid #888;border-bottom:2px solid #888}caption{text-align:left;font-size:17px;padding:10px 0}th,td{padding:8px 7px;text-align:left;vertical-align:top}th{font-weight:bold;border-bottom:1px solid #999}tbody tr:nth-child(even){background:#f0f0f0}.note{font-size:11px;margin-top:8px}</style><table>',
        paste0("<caption>", html_escape(title), "</caption><thead>"),
        hrow(names(x), "th"), "</thead><tbody>",
        vapply(seq_len(nrow(x)), function(i) hrow(unlist(x[i,], use.names = FALSE)), character(1)),
        paste0("</tbody></table><p class='note'>", html_escape(note), "</p></html>"))
      writeLines(h, file.path(td, paste0(name, ".html")), useBytes = TRUE)
      # Landscape A4, repeating header; column widths supplied as relative weights.
      if (is.null(widths)) widths <- rep(1, ncol(x))
      edges <- round(cumsum(widths/sum(widths))*14500)
      row <- function(v, header = FALSE, stripe = FALSE) {
        defs <- paste0(if(stripe) "\\clcbpat1" else "", "\\cellx", edges, collapse = "")
        cells <- paste0("\\intbl ", if(header) "\\b " else "\\b0 ", rtf_escape(v), "\\cell ", collapse = "")
        paste0("{\\trowd\\trgaph85", if(header) "\\trhdr" else "", "\\trkeep ", defs, "\n", cells, "\\row}\n")
      }
      rt <- c('{\\rtf1\\ansi\\deff0{\\fonttbl{\\f0 Arial;}}{\\colortbl;\\red240\\green240\\blue240;}\\paperw16838\\paperh11906\\landscape\\margl1000\\margr1000\\margt850\\margb850\\f0\\fs20',
        paste0("\\pard\\keepn\\b\\fs26 ", rtf_escape(title), "\\b0\\fs20\\par"),
        row(names(x), TRUE),
        vapply(seq_len(nrow(x)), function(i) row(unlist(x[i,], use.names = FALSE), stripe = i%%2L == 0L), character(1)),
        paste0("\\pard\\fs17\\sa100 ", rtf_escape(note), "\\par}"))
      writeLines(rt, file.path(td, paste0(name, ".rtf")), useBytes = TRUE)
      table_objects[[name]] <<- x
    }
    captions <<- c(captions, title, note, "")
  }

  # Format supplementary tables from the numerical exports.
  original_table <- function(name) {
    path <- file.path(input_dir, "tables", paste0(name,".csv"))
    if (!file.exists(path)) stop("Missing original table export: ",path,
      ". Keep the original tables/ folder alongside internal/ and audit/.")
    read_csv(path)
  }
  fmt_p <- function(x) ifelse(is.na(x),"Not available",
    ifelse(x<.001,"<0.001",fmt(x,3)))

  a <- original_table("TableS_Core20_distribution")
  # Keep the saved display precision, including 0.22% for median exposure.
  x <- a
  names(x) <- c("Measure","Result")
  save_table(x,"TableS4_Core20","Table S4. Core20 exposure and masked-pocket classification",
    paste("Analysis uses the 253-practice composite sample. Core20 exposure is the percentage of registered patients living in the nationally most deprived 20% of LSOAs.",
      "The less deprived half contains the first 126 practices ranked by population-weighted mean IMD, with practice code breaking ties.",
      "Masked-pocket practices are in this half and have Core20 exposure of at least 5%. Percentages of practices use all 253 as denominator. The analysis is exploratory."),c(3,2))

  a <- original_table("TableS_contextual_need_by_IMD_numeric")
  x <- data.frame(a$outcome,a$model,a$n,estimate(a$estimate,a$conf_low,a$conf_high),
    fmt(a$std_error),fmt_p(a$p_value),check.names=FALSE)
  names(x) <- c("Outcome","Model","n","Difference per 10-point higher mean IMD (95% CI)","SE","p")
  save_table(x,"TableS5_contextual_need_IMD","Table S5. Associations between mean deprivation and contextual need",
    paste("Unweighted practice-level OLS models in the 253-practice composite sample. Adjusted models include the percentage aged 75 years and over.",
      "Differences and SEs are in percentage points per 10-point higher mean IMD score. Adjustment is partial and ecological. SE = standard error. These analyses are exploratory; no adjustment was made for multiple comparisons."),c(3,1.8,.5,2.8,.6,.7))

  a <- original_table("TableS_contextual_need_by_priority_numeric")
  x <- data.frame(a$outcome,a$n_priority,a$priority_median_iqr,a$n_other,a$other_median_iqr,
    estimate(a$estimate,a$conf_low,a$conf_high),fmt_p(a$p_value),check.names=FALSE)
  names(x) <- c("Outcome","Priority settings, n","Priority settings, median (IQR)",
    "Other practices, n","Other practices, median (IQR)","Age-adjusted difference (95% CI)","p")
  save_table(x,"TableS6_contextual_need_priority","Table S6. Contextual need by priority-setting classification",
    paste("Descriptive values are unweighted practice-level medians (IQR). Adjusted differences are OLS coefficients for priority settings versus other practices, adjusted for the percentage aged 75 years and over.",
      "Positive differences indicate higher values in priority settings. Differences are in percentage points. Classifications are relative signals for local enquiry. These analyses are exploratory; no adjustment was made for multiple comparisons."),c(2.9,.8,1.5,.8,1.5,1.8,.6))

  a <- original_table("TableS2_decile_summary_numeric")
  x <- data.frame(a$dep_decile,a$n_practices,fmt(a$mean_imd,1),fmt(a$life_expectancy,1),
    a$n_treatment,fmt(a$treatment,1),fmt(a$core20_median,1),a$priority_deserts,check.names=FALSE)
  names(x) <- c("Decile","Practices, n","Mean IMD","Sex-balanced LE, years",
    "Treatment data, n","Hypertension treated, %","Core20 median, %","Priority settings, n")
  stopifnot(sum(a$n_practices)==253L,sum(a$n_treatment)==250L,sum(a$priority_deserts)==64L)
  save_table(x,"TableS7_deprivation_deciles","Table S7. Practice characteristics and outcomes by deprivation decile",
    paste("Decile 1 = least deprived; decile 10 = most deprived. Practices were ranked by mean IMD and grouped using cumulative registered population; whole practices were retained, so patient groups are not exactly equal in size.",
      "Mean IMD, sex-balanced life expectancy and hypertension treatment are weighted by practice list size. Treatment estimates include available values and are not pooled hypertension-denominator rates.",
      "Core20 exposure is the unweighted median practice percentage living in nationally defined most deprived neighbourhoods. Priority counts use the primary classification. University of Sussex is excluded. LE = life expectancy."),c(.6,.8,.8,1.3,1,1.3,1,1))

  a <- original_table("TableS_hypertension_prevalence_models_numeric")
  x <- data.frame(a$model,a$predictor,a$n,fmt(a$estimate,3),interval(a$conf_low,a$conf_high,3),
    fmt(a$std_error,3),fmt_p(a$p_value),fmt(a$r_squared,3),fmt(a$adjusted_r_squared,3),check.names=FALSE)
  names(x) <- c("Model","Predictor","n","B","95% CI","SE","p","R\u00b2","Adjusted R\u00b2")
  save_table(x,"TableS8a_prevalence_age_structure","Table S8a. Recorded hypertension prevalence and practice age structure",
    paste("B values are unstandardised percentage-point differences per one-unit increase in the predictor.",
      "For mean IMD this is per one IMD point; Table S8b reports per 10 IMD points. The mutually adjusted model estimates the deprivation coefficient conditional on the percentage aged 75 years and over.",
      "Models are ecological and descriptive. This is partial adjustment, not formal age standardisation or a measure of under-detection. SE = standard error."),c(2.2,1.6,.45,.7,1.7,.65,.7,.65,.9))

  a <- original_table("TableS_treatment_correlations_numeric")
  x <- data.frame(a$indicator,a$n,estimate(a$r,a$conf_low,a$conf_high),fmt_p(a$p_value),check.names=FALSE)
  names(x) <- c("Indicator","n","Pearson r (95% CI)","p")
  save_table(x,"TableS9_treatment_correlations","Table S9. Correlations with hypertension treatment-to-target",
    paste("Pearson correlations use pairwise-complete observations in the 253-practice composite sample.",
      "Partially age-adjusted prevalence is the residual from unweighted OLS regression of recorded prevalence on the percentage aged 75 years and over; it is not formal age standardisation.",
      "BP recording, BP control and lipid therapy describe different prevention processes."),c(4,.6,2,.7))

  a <- original_table("TableS_LE_models")
  model_order <- c("Deprivation","Plus age","Plus prevention")
  a <- a[match(model_order,a$model),]
  stopifnot(nrow(a)==3L,!anyNA(a$model),all(a$nobs==249L))
  delta <- c(NA,diff(a$r.squared))
  df_change <- c(NA,-diff(a$df.residual))
  f_change <- c(NA,((head(a$deviance,-1)-tail(a$deviance,-1))/df_change[-1])/
    (tail(a$deviance,-1)/tail(a$df.residual,-1)))
  p_change <- c(NA,pf(f_change[-1],df_change[-1],a$df.residual[-1],lower.tail=FALSE))
  dash <- function(v,digits) ifelse(is.na(v),"-",fmt(v,digits))
  x <- data.frame(c("Deprivation","Plus age","Plus BP management"),a$nobs,
    fmt(a$r.squared,3),fmt(a$adj.r.squared,3),dash(delta,3),dash(f_change,2),
    ifelse(is.na(p_change),"-",fmt_p(p_change)),check.names=FALSE)
  names(x) <- c("Model","n","R\u00b2","Adjusted R\u00b2","\u0394R\u00b2","F change","p")
  save_table(x,"TableS10a_LE_sequential_models","Table S10a. Sequential models for sex-balanced life expectancy",
    paste("Model 1: mean IMD. Model 2: Model 1 plus percentage aged 75 years and over. Model 3: Model 2 plus treatment-to-target and BP control under age 80.",
      "All models use the same 249 practices with complete data. F-change tests compare each model with its predecessor, with degrees of freedom 1,246 and 2,244, respectively.",
      "F changes are calculated from the saved residual sums of squares and degrees of freedom; primary models are not refitted."),c(2.4,.6,.7,1,.8,1,.8))

  a <- original_table("TableS_model_coefficients")
  a <- a[order(match(a$model,c("Life expectancy","Treatment")),seq_len(nrow(a))),]
  predictors <- c("(Intercept)"="Intercept",imd_mean="Mean IMD score",pct_75plus="Aged 75+, %",
    "log(list_size)"="Natural log of list size",pct_ltc="Long-term condition, %")
  stopifnot(!anyNA(predictors[a$term]))
  x <- data.frame(ifelse(a$model=="Life expectancy","LE, Model 2","Treatment"),
    unname(predictors[a$term]),fmt(a$estimate,3),interval(a$conf.low,a$conf.high,3),
    fmt(a$std.error,3),ifelse(a$term=="(Intercept)","-",fmt_p(a$p.value)),check.names=FALSE)
  names(x) <- c("Outcome/model","Predictor","B","95% CI","SE","p")
  save_table(x,"TableS10b_model_coefficients","Table S10b. Regression model coefficients",
    paste("IMD is the mean score, not rank; higher scores indicate greater deprivation. B = unstandardised coefficient; SE = standard error.",
      "Coefficients are in years for life expectancy and percentage points for treatment-to-target. Mean IMD coefficients are per one IMD point; percentage covariates are per one percentage point.",
      "The estimated difference per doubling of list size is B multiplied by ln(2). Both models use n = 249. Intercept p values are omitted."),c(1.6,2.6,1,2.2,.8,.8))

  # Calculate retention summaries from the primary 1,000-replicate results.
  selected <- stability$baseline==priority_label
  x <- data.frame(sum(selected),length(counts),
    paste0(median(counts)," (",quantile(counts,.25,names=FALSE)," to ",quantile(counts,.75,names=FALSE),")"),
    paste0(min(counts)," to ",max(counts)),sum(stability$retention[selected]>=.8),
    sum(stability$modal[selected]==priority_label),check.names=FALSE)
  names(x) <- c("Baseline priority settings","Replicates","Median count (IQR)","Count range",
    "Retained in \u226580% of replicates","Modal classification retained")
  stopifnot(x[[1]]==64L,x[[5]]==49L,x[[6]]==63L)
  save_table(x,"TableS12a_primary_priority_stability","Table S12a. Stability of priority-setting classification",
    paste("Retention is the proportion of replicates retaining the baseline category; the modal classification is the most frequent category across replicates.",
      "Both reported practice counts refer to the original 64 priorities. Proportions were sampled binomially using available counts and denominators.",
      "Life-expectancy errors use an assumed list-size-based SE (median 0.5 years). Missing component values remain missing. Where published percentages differ from count/denominator ratios, draws are centred on the latter; results are conditional on that specification.",
      "These are the original 1,000-replicate results, summarised directly from the saved practice-level classifications and counts."),c(1.4,.8,1.5,1.2,1.8,1.7))

  levels <- c("Broadly as expected","Potential positive deviant","Support/review")
  x <- do.call(rbind,lapply(levels,function(label) {
    v <- flags$flag_retention[flags$flag==label]
    data.frame(Classification=if(label=="Potential positive deviant") "Potential learning candidate" else label,
      n=length(v),retained=sum(v>=.8),median=fmt(100*median(v),1),check.names=FALSE)
  }))
  names(x) <- c("Baseline classification","Practices, n","Retained in \u226580% of replicates, n","Median retention, %")
  stopifnot(identical(x[[2]],c(222L,14L,13L)),identical(x[[3]],c(208L,6L,9L)))
  save_table(x,"TableS12b_primary_flag_stability","Table S12b. Stability of adjusted treatment classifications",
    paste("The original treatment model was refitted in each of 1,000 count/denominator bootstrap replicates.",
      "Residual-z thresholds were +1.5 and -1.5. Retention refers to each practice's original baseline classification.",
      "Potential learning candidates are the original potential positive-deviance flags. The 5,000-replicate model/centre sensitivity analyses are reported separately in Table S12d."),c(2.5,1,2.5,1.8))

  # Table S8b: coefficient scaled explicitly to 10 IMD points, not an SII.
  a <- get_check("02_age_adjustment_sensitivity")
  x <- data.frame(a$model, a$n,
    estimate(10*a$imd_coefficient, 10*a$ci_low, 10*a$ci_high),
    interval(10*a$hc3_ci_low, 10*a$hc3_ci_high), fmt(a$r_squared, 3), check.names = FALSE)
  names(x) <- c("Age specification", "n", "IMD coefficient per 10 points (95% CI), pp", "HC3 95% CI, pp", "R\u00b2")
  save_table(x, "TableS8b_age_adjustment", "Table S8b. Exploratory sensitivity to partial age adjustment",
    paste("Unweighted practice-level OLS models of recorded hypertension prevalence. Each adjusted model also includes mean IMD.",
      "Older bands are 65-74, 75-84 and 85+ years; the final model also includes under-18s, omitting ages 18-64.",
      "The mutually exclusive older bands are derived from cumulative percentages. Coefficients are pp per 10 IMD points;",
      "Table S8a uses pp per one IMD point. These are partial ecological adjustments, not SII estimates, formal age standardisation or measures of under-detection."), c(3,.45,2.6,2, .6))

  a <- get_check("05_treatment_coefficients")
  lab <- c("(Intercept)"="Intercept", imd_mean="Mean IMD score", log_list_size="Natural log of list size", pct_ltc="Long-term-condition prevalence, %")
  x <- data.frame(unname(lab[a$term]), fmt(a$coefficient,3), interval(a$ci_low,a$ci_high,3),
    interval(a$hc3_ci_low,a$hc3_ci_high,3), check.names=FALSE)
  names(x) <- c("Predictor", "Coefficient", "Conventional 95% CI", "HC3 robust 95% CI")
  model_summary <- get_check("06_treatment_model_sensitivity")
  save_table(x, "TableS10c_robust_intervals", "Table S10c. Treatment model with robust coefficient intervals",
    paste0("n = ", nrow(flags), "; R\u00b2 = ", fmt(model_summary$r_squared[model_summary$model=="Original model"],3),
      ". Coefficients are pp per one predictor unit; list size uses the natural logarithm. HC3 intervals change coefficient uncertainty, not fitted values, residuals or baseline flags."), c(2.8,1,2,2))

  a <- model_summary
  x <- data.frame(a$model, fmt(a$r_squared,3), a$learning_n,a$learning_shared,a$support_n,a$support_shared,check.names=FALSE)
  names(x) <- c("Specification", "R\u00b2", "Learning, n", "Original 14 retained", "Support, n", "Original 13 retained")
  loo <- get_check("07_treatment_leave_one_out_runs")
  lr <- get_check("07_treatment_leave_one_out_retention")
  lr <- lr$baseline_flag_fraction[lr$baseline_flag!="Broadly as expected"]
  save_table(x,"TableS10d_model_sensitivity","Table S10d. Exploratory treatment-model specification sensitivity",
    paste0("All models use the same 249 practices and +/-1.5 residual-z thresholds. 'Retained' denotes overlap with original baseline flags, not bootstrap stability. ",
      "Across leave-one-practice-out fits, original candidates retain their flags in ",fmt(100*min(lr),1),"%-",fmt(100*max(lr),1),
      "% of fits in which they remain included. The IMD coefficient per 10 points ranges from ",fmt(10*min(loo$imd_coefficient))," to ",fmt(10*max(loo$imd_coefficient))," pp."), c(3.5,.5,.9,1.3,.9,1.3))

  a <- get_check("03_composite_membership_overlap")
  x <- data.frame(a$specification,a$priority_n,paste0(a$shared_priority_n," (",fmt(a$baseline_retained_pct,1),"%)"),a$removed_n,a$added_n,fmt(a$jaccard,3),check.names=FALSE)
  names(x) <- c("Specification","Priority, n","Original 64 retained","Removed","Added","Jaccard")
  save_table(x,"TableS11b_priority_overlap","Table S11b. Overlap in individual priority membership",
    "Jaccard overlap is the intersection divided by the union of priority sets. Detailed age adjustment applies under-18, 65-74, 75-84 and 85+ proportions to each morbidity component. Scores and median thresholds are recalculated within each sensitivity sample. Similar totals do not imply identical selections.",c(3.4,.8,1.5,.7,.7,.8))

  a <- get_check("09_priority_bootstrap_scenarios")
  pr <- get_check("11_priority_followup_stability")
  centre <- function(v) ifelse(v=="count_ratio","Count/denominator","Published rate")
  x <- data.frame(centre(a$centre),fmt(a$median_le_se,2),a$sex_error_correlation,
    paste0(fmt(a$median_count,0)," (",fmt(a$q1,0)," to ",fmt(a$q3,0),")"),a$retained_80pct,a$modal_priority,check.names=FALSE)
  names(x) <- c("Resampling centre","Median LE SE, years","Sex-error correlation","Median count (IQR)","Retained in \u226580%, n","Modal priority, n")
  save_table(x,"TableS12c_priority_uncertainty","Table S12c. Priority classification under alternative uncertainty assumptions",
    paste0("Each scenario uses ",paste(unique(a$replicates),collapse="/")," replicates. Retention and modal counts concern the original 64 priorities. The same ",
      sum(pr$retained_80_all_scenarios)," priorities retain classification in at least 80% of replicates in every scenario. LE = life expectancy; SE = standard error. ",
      "Assumed median SEs are illustrative, retain list-size scaling and are not empirical estimates. Female/male errors have correlation 0 or 1. Primary Table S12a uses the original 1,000 replicates."),c(1.7,1,1.2,1.5,1.3,1.2))

  a <- get_check("10_flag_bootstrap_scenarios")
  a <- a[a$flag!="Broadly as expected",]
  fs <- get_check("11_candidate_followup_stability")
  stable_learning <- sum(fs$baseline_flag=="Potential positive deviant" & fs$retained_80_all_scenarios)
  stable_support <- sum(fs$baseline_flag=="Support/review" & fs$retained_80_all_scenarios)
  x <- data.frame(paste(centre(a$centre),a$model,sep="; "),
    ifelse(a$flag=="Potential positive deviant","Learning","Support"),a$n,a$retained_80pct,fmt(100*a$median_retention,1),check.names=FALSE)
  names(x) <- c("Resampling centre and model","Signal","Baseline n","Retained in \u226580%, n","Median retention, %")
  save_table(x,"TableS12d_flag_uncertainty","Table S12d. Stability of learning and support flags under alternative models",
    paste0("Each configuration uses ",paste(unique(a$replicates),collapse="/")," refitted treatment models. Each row uses that specification's own baseline flags. ",
      "Across all eight configurations, ",stable_learning," of the original 14 learning candidates and ",stable_support,
      " of the original 13 support candidates have their original flag with at least 80% probability. That across-configuration result is calculated separately at practice level. Conditional retention does not validate care quality."),c(4.3,.8,.7,1.2,1.2))

  a <- get_check("08_residual_threshold_sensitivity")
  x <- data.frame(fmt(a$threshold,2),a$learning_n,a$support_n,check.names=FALSE)
  names(x) <- c("Absolute residual-z threshold","Learning candidates, n","Support candidates, n")
  save_table(x,"TableS13b_residual_thresholds","Table S13b. Alternative residual-z thresholds",
    "Residuals from the original 249-practice model are divided by their sample standard deviation. The primary absolute threshold is 1.50. These exploratory thresholds are not confidence limits, clinical cut-offs or significance tests.",c(2,2,2))

  a <- get_check("01_targeting_comparison")
  x <- data.frame(a$rule,a$shared_with_framework,paste0(a$framework_only," (",fmt(a$framework_only_pct,1),"%)"),a$comparator_only,check.names=FALSE)
  names(x) <- c("Rule selecting 64 practices","Shared framework priorities","Framework priorities outside selection","Comparator-only practices")
  save_table(x,"TableS15_targeting_comparison","Table S15. Comparison with single-indicator targeting",
    "Common sample of 250 practices with treatment data, including all 64 framework priorities. Equal practice numbers do not imply equal population sizes or resource requirements. Practice code breaks ranking ties; none crosses a selection boundary. The 63-practice quartile selections have the same overlaps. This assesses differences in selection, not clinical superiority.",c(2.7,1.7,2.4,1.7))

  # Figures use the primary 1,000-replicate results.
  blue <- "#4682B4"; coral <- "#FF7F50"; grey <- "#888888"
  qlevels <- c(priority_label,"Watch","Maintain","Investigate")
  qcol <- setNames(c("#D55E00","#E69F00","#009E73","#0072B2"),qlevels)
  fcol <- c("Potential positive deviant"="#009E73","Support/review"="#D55E00","Broadly as expected"="grey65")
  plot_style <- function() par(family="sans",las=1,bty="l",cex=.95,cex.axis=.86,
    cex.lab=.98,cex.main=1,font.main=2,col.axis="#333333",col.lab="#333333",tcl=-.25)
  graphics_records <- list()
  save_figure <- function(name,w,h,draw) {
    device <- function(ext) {
      path <- file.path(fd,paste0(name,".",ext))
      if(file.exists(path)) stop("Figure already exists; use a new output folder: ",path)
      before <- unname(grDevices::dev.cur())
      opened <- NA_integer_
      on.exit({
        if(!is.na(opened) && opened %in% grDevices::dev.list())
          grDevices::dev.off(which=opened)
      },add=TRUE)
      if(ext=="pdf") {
        # The standard PDF device does not depend on the Cairo/X11 libraries.
        grDevices::pdf(path,width=w,height=h,family="Helvetica",useDingbats=FALSE,bg="white")
        engine <- "standard PDF"
      } else {
        args <- list(filename=path,width=w,height=h,units="in",
                     res=if(ext=="png") 300 else 600,bg="white")
        if(identical(unname(Sys.info()["sysname"]),"Darwin")) {
          # Use native macOS bitmap graphics, without probing Cairo/X11.
          args$type <- "quartz"
          engine <- "Quartz"
        } else {
          # Let R choose the platform's configured bitmap device.
          engine <- getOption("bitmapType","platform default")
          if(ext=="tiff") args$compression <- "lzw"
        }
        do.call(if(ext=="png") grDevices::png else grDevices::tiff,args)
      }
      current <- unname(grDevices::dev.cur())
      if(current==before || current==1L)
        stop("Graphics device did not open for ",path,". No figure was produced.")
      opened <- current
      plot_style();draw()
      grDevices::dev.off(which=opened)
      opened <- NA_integer_
      if(!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size<8L)
        stop("Graphics device did not create a non-empty file: ",path)
      signature <- readBin(path,what="raw",n=8L)
      valid <- if(ext=="png") identical(signature,as.raw(c(137,80,78,71,13,10,26,10))) else
        if(ext=="pdf") identical(signature[1:4],charToRaw("%PDF")) else
          identical(signature[1:2],charToRaw("II")) || identical(signature[1:2],charToRaw("MM"))
      if(!valid) stop("Unexpected graphics file signature: ",path)
      graphics_records[[length(graphics_records)+1L]] <<-
        data.frame(figure=name,format=ext,device=engine,bytes=file.info(path)$size,
                   file=basename(path),stringsAsFactors=FALSE)
    }
    device("pdf");device("png");if(export_tiff) device("tiff")
  }
  fcaps <- character()
  cap <- function(title,text) fcaps <<- c(fcaps,title,text,"")

  # Use the 253-practice sample and ranked-half rule from Table S4.
  core <- d[is.finite(d$imd_mean)&is.finite(d$pct_top_quintile),]
  core <- core[order(core$imd_mean,core$PRACTICE_CODE),]
  half <- floor(nrow(core)/2)
  core$less_deprived_half <- seq_len(nrow(core))<=half
  core$masked_pocket <- core$less_deprived_half & core$pct_top_quintile>=5
  cut <- mean(core$imd_mean[c(half,half+1L)])
  boundary_tie <- core$imd_mean[half]==core$imd_mean[half+1L]
  write.csv(core[c("PRACTICE_CODE","imd_mean","pct_top_quintile","less_deprived_half","masked_pocket")],file.path(fd,"FigureS1_membership.csv"),row.names=FALSE)
  save_figure("FigureS1_Core20",9,6.4,function(){
    par(mar=c(5,5,2,1),oma=c(2.2,0,0,0))
    icbs <- sort(unique(core$ICB_NAME)); icols <- setNames(c(blue,coral),icbs)
    plot(core$imd_mean,core$pct_top_quintile,pch=16,col=adjustcolor(icols[core$ICB_NAME],alpha.f=.75),
      xlab="Mean IMD 2025 score (higher = greater deprivation)",
      ylab="Registered patients living in Core20 neighbourhoods (%)",ylim=c(0,max(core$pct_top_quintile)*1.06))
    abline(v=cut,h=5,lty=2,col=grey)
    with(core[core$masked_pocket,],points(imd_mean,pct_top_quintile,pch=1,cex=1.7,lwd=1.2))
    legend("topleft",legend=gsub("NHS | ICB","",icbs),pch=16,col=icols,bty="n",cex=.85)
    mtext(paste0("n = ",nrow(core),"; lower-ranked half = ",half," practices; circles mark ",sum(core$masked_pocket)," masked-pocket practices."),side=1,outer=TRUE,line=.6,cex=.8)
  })
  cap("Figure S1. Mean practice deprivation and Core20 exposure",
    paste0("Same ",nrow(core),"-practice sample as Table S4. Practices are ranked by mean IMD, with practice code breaking ties. The first ",half,
      " form the less deprived half. The vertical line is the boundary between the two ranked halves (IMD ",fmt(cut,2),
      "); the horizontal line marks 5% Core20 exposure. Open rings identify the ",sum(core$masked_pocket)," practices meeting both criteria. ",
      if(boundary_tie) "There is a tie at the boundary; ranked membership, shown by the rings, takes precedence over position on the line. " else "",
      "Core20 denotes nationally defined most deprived neighbourhoods. Colours identify integrated care boards. This is an exploratory classification."))

  save_figure("Figure2_burden_prevention",9,7,function(){
    par(mar=c(5,5,1,1),oma=c(3.4,0,0,0))
    plot(d$prevention,d$burden,type="n",xlab="Recorded BP prevention score (higher = stronger performance)",
      ylab="Population-health burden score (higher = greater burden)")
    abline(v=median(d$prevention),h=median(d$burden),lty=2,col=grey)
    for(q in qlevels) {s<-d$quadrant==q;points(d$prevention[s],d$burden[s],pch=16,col=adjustcolor(qcol[q],.8),cex=.85)}
    labs <- paste0(c("Priority settings","Watch","Maintain","Investigate")," (n = ",sapply(qlevels,function(q)sum(d$quadrant==q)),")")
    par(xpd=NA);legend("bottom",inset=c(0,-.24),legend=labs,col=qcol,pch=16,bty="n",ncol=2,cex=.88)
  })
  cap("Figure 2. Cardiovascular burden and prevention performance",
    paste0("Original primary scores and classifications for ",nrow(d)," practices. Dashed lines mark sample medians. Priority settings have higher burden and lower prevention scores. ",
      "Three practices have one available prevention component. The recorded BP prevention score combines treatment attainment and BP-recording measures, rather than directly measuring access or care quality. Classifications are signals for local enquiry. Sensitivity analyses are reported separately in Tables S11b and S12c."))

  pd <- stability[stability$baseline==priority_label,]
  pd <- pd[order(pd$retention,pd$PRACTICE_CODE),]
  rr <- flags[order(flags$residual_z,flags$PRACTICE_CODE),]
  breaks <- seq(min(counts)-.5,max(counts)+.5,by=1)
  h <- hist(counts,breaks=breaks,plot=FALSE,right=FALSE)
  stopifnot(sum(h$counts)==length(counts))
  save_figure("Figure3_stability_and_learning",13.5,5.6,function(){
    par(mfrow=c(1,3),mar=c(5,4.5,3,1),oma=c(3.6,0,0,0),cex=.9)
    hist(counts,breaks=breaks,right=FALSE,col=blue,border="white",main="A  Priority count",xlab="Priority practices per replicate",ylab="Replicates")
    abline(v=sum(primary),col=coral,lty=2,lwd=1.3)
    plot(seq_len(nrow(pd)),pd$retention,pch=16,col=blue,cex=.8,ylim=c(0,1.02),
      xlab="Baseline priorities, ranked",ylab="Fraction retaining classification",main="B  Individual priority retention")
    abline(h=.8,col=grey,lty=2)
    plot(seq_len(nrow(rr)),rr$residual_z,pch=16,col=fcol[rr$flag],cex=.72,
      xlab="Practices, ranked by residual",ylab="Treatment residual z score",main="C  Exploratory treatment signals")
    abline(h=c(-1.5,1.5),col=grey,lty=2)
    legend("bottomright",legend=c("Potential learning (14)","Support/review (13)","Broadly as expected"),
      col=fcol[c("Potential positive deviant","Support/review","Broadly as expected")],pch=16,bty="n",cex=.74)
    mtext("A-B: original 1,000-replicate bootstrap. C: original baseline flags; stability is reported separately.",side=1,outer=TRUE,line=1,cex=.85)
  })
  cap("Figure 3. Classification stability and adjusted hypertension treatment performance",
    paste0("A: number of priority settings in the original ",length(counts)," bootstrap replicates. Median ",median(counts),"; IQR ",
      quantile(counts,.25,names=FALSE)," to ",quantile(counts,.75,names=FALSE),"; range ",min(counts)," to ",max(counts),
      ". The dashed line marks 64 baseline priorities. B: retention among the 64 original priorities; ",sum(pd$retention>=.8),
      " have retention at least 80%. C: all original baseline residual-z flags from the 249-practice treatment model, with thresholds +/-1.5. All 14 learning and 13 support/review candidates remain shown. ",
      "In the original bootstrap, ",sum(flags$flag=="Potential positive deviant" & flags$flag_retention>=.8)," learning and ",sum(flags$flag=="Support/review" & flags$flag_retention>=.8),
      " support candidates retain their flag in at least 80% of replicates. Additional sensitivity results are in Tables S12c-d. All signals require local validation."))

  reg <- d[match(diag$PRACTICE_CODE,d$PRACTICE_CODE),]
  stopifnot(!anyNA(reg$PRACTICE_CODE))
  fit <- lm(hyp_treated_target~imd_mean+log(list_size)+pct_ltc,data=reg)
  stopifnot(max(abs(fitted(fit)-diag$fitted))<1e-8,
    max(abs(residuals(fit)-diag$residual))<1e-8)
  n <- nobs(fit); p <- fit$rank
  save_figure("FigureS4_treatment_diagnostics",10.5,8.5,function(){
    par(mfrow=c(2,2),mar=c(4.8,5,3,1),oma=c(1.7,0,0,0))
    plot(fitted(fit),residuals(fit),pch=16,col=adjustcolor(blue,.7),cex=.75,
      xlab="Fitted treatment attainment (%)",ylab="Residual (pp)",main="A  Residuals and binned means")
    abline(h=0,col=grey,lty=2)
    o <- order(fitted(fit)); groups <- ceiling(seq_along(o)/(length(o)/10))
    bm <- aggregate(cbind(fitted=fitted(fit)[o],residual=residuals(fit)[o]),list(bin=groups),mean)
    lines(bm$fitted,bm$residual,col=coral,lwd=1.4,type="b",pch=16,cex=.65)
    qqnorm(rstandard(fit),pch=16,col=blue,cex=.7,main="B  Residual distribution",
      xlab="Normal quantile",ylab="Internally studentised residual")
    qqline(rstandard(fit),col=coral,lwd=1.2)
    plot(seq_len(n),cooks.distance(fit),type="h",col=blue,
      xlab="Practice index",ylab="Cook's distance",main="C  Influence")
    abline(h=4/n,col=coral,lty=2)
    plot(hatvalues(fit),rstudent(fit),pch=16,col=blue,cex=.7,
      xlab="Leverage",ylab="Externally studentised residual",main="D  Leverage and residual size")
    abline(v=2*p/n,h=c(-3,3),col=grey,lty=2)
    mtext("Screening lines identify observations for review; they do not imply automatic exclusion.",side=1,outer=TRUE,line=.3,cex=.85)
  })
  cap("Figure S4. Hypertension treatment model diagnostics",
    paste0("Original model: treatment-to-target ~ mean IMD + natural log of list size + long-term-condition prevalence; n = ",n,
      ". A: residuals and ten equal-count binned means. B: normal Q-Q plot of internally studentised residuals. C: Cook's distance, with 4/n screening line. D: leverage and externally studentised residuals; lines at leverage 2p/n and residuals +/-3, where p includes the intercept. ",
      "Studentised diagnostic residuals differ from the residual z scores used for candidate flags. Screening rules identify observations for review, not automatic exclusions."))

  audit <- data.frame(item=c("S1 sample","S1 less-deprived half","S1 masked pockets","Figure 2 primary priorities",
    "Figure 3 bootstrap replicates","Figure 3 histogram observations","Figure 3 priorities retained >=80%",
    "Figure 3 baseline learning flags","Figure 3 baseline support flags","Figure S4 model n"),
    observed=c(nrow(core),half,sum(core$masked_pocket),sum(primary),length(counts),sum(h$counts),
      sum(pd$retention>=.8),sum(flags$flag=="Potential positive deviant"),sum(flags$flag=="Support/review"),n),
    expected=c(253,126,3,64,1000,1000,49,14,13,249))
  audit$pass <- audit$observed==audit$expected
  write.csv(audit,file.path(output_dir,"figure_checks.csv"),row.names=FALSE)
  if(!all(audit$pass)) warning("One or more figure checks differ from the current manuscript; inspect figure_checks.csv.")
  writeLines(captions,file.path(output_dir,"table_notes.txt"),useBytes=TRUE)
  current_notes <- getOption("cvd.manuscript_notes", character())
  figure_ids <- c("Figure S1", "Figure 2", "Figure 3", "Figure S4")
  if (all(figure_ids %in% names(current_notes)))
    fcaps <- vapply(figure_ids, function(id) paste(id, current_notes[[id]]), character(1))
  writeLines(fcaps,file.path(output_dir,"figure_captions.txt"),useBytes=TRUE)
  graphics_report <- do.call(rbind,graphics_records)
  stopifnot(nrow(graphics_report)==if(export_tiff) 12L else 8L)
  write.csv(graphics_report,file.path(output_dir,"graphics_devices.csv"),row.names=FALSE)
  capture.output(sessionInfo(),file=file.path(output_dir,"sessionInfo.txt"))
  message("Created ",length(table_objects)," tables and four figures in ",normalizePath(output_dir),
    ". Table engine: ",if(use_gt) "gt" else "base R (matching striped style)",".")
  invisible(list(tables=table_objects,figure_checks=audit))
}
