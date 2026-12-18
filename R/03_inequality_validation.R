# Inequality validation, called by run_analysis.R --mode=full.
# Requires PHEindicatormethods 2.1.1, dplyr and ggplot2.
local({
  suppressPackageStartupMessages({
    library(PHEindicatormethods)
    library(dplyr)
    library(ggplot2)
  })
  stopifnot(as.character(packageVersion("PHEindicatormethods")) == "2.1.1")
  # Use the primary analysis output folder.
  publication_out <- if (exists("OUT", inherits = TRUE)) get("OUT", inherits = TRUE) else "outputs"
  if (!is.character(publication_out) || length(publication_out) != 1L) {
    stop("OUT must be a single folder path.")
  }
  input <- file.path(publication_out, "tables", "Figure1_decile_estimates.csv")
  saved_file <- file.path(publication_out, "tables", "Table2_numeric.csv")
  required_files <- c(input, saved_file)
  if (!all(file.exists(required_files))) {
    stop(
      "Cannot find saved publication outputs from working directory ", getwd(), ".\n",
      "Open CVD_analysis.Rproj and run this file from the project folder.\n",
      "Missing files: ", paste(required_files[!file.exists(required_files)], collapse = ", "),
      ".\nIf the files have not been generated, run run_analysis.R --mode=full first."
    )
  }
  validation_out <- file.path(publication_out, "validation")
  dir.create(validation_out, recursive = TRUE, showWarnings = FALSE)
  deciles <- read.csv(input)
  saved <- read.csv(saved_file)
  variables <- c("le_sex_balanced", "hyp_prevalence", "hyp_prev_residual", "hyp_treated_target")
  labels <- c("Sex-balanced life expectancy, years", "Recorded hypertension prevalence, crude, pp",
              "Recorded hypertension prevalence, age-structure adjusted, pp", "Hypertension treated to target, pp")
  seed <- 2026L
  repetitions <- 1000000L # Same number of repetitions as the primary analysis.

  run_sii <- function(variable, use_logit) {
    d <- deciles[deciles$variable == variable, ]
    d <- d[order(d$dep_decile), ]
    stopifnot(nrow(d) == 10L, identical(d$dep_decile, 1:10),
              sum(d$n) == if (variable == "hyp_treated_target") 250 else 253,
              all(is.finite(d$value)), all(d$population > 0), all(d$se > 0))
    if (use_logit) {
      d <- mutate(d, value = value / 100, lower95 = lower95 / 100, upper95 = upper95 / 100)
      stopifnot(all(d$lower95 > 0), all(d$upper95 < 1))
      result <- phe_sii(d, dep_decile, population, value = value,
                        lower_cl = lower95, upper_cl = upper95,
                        value_type = 2, transform = TRUE, multiplier = 100,
                        repetitions = repetitions, rii = TRUE, intercept = TRUE)
    } else {
      result <- phe_sii(d, dep_decile, population, value = value,
                        lower_cl = lower95, upper_cl = upper95,
                        value_type = 0, transform = FALSE, multiplier = 1,
                        repetitions = repetitions, rii = variable != "hyp_prev_residual", intercept = TRUE)
    }
    # Version 2.1.1 uses different CI suffixes for transformed and untransformed fits.
    names(result) <- sub("95_0cl$", "95_0", names(result))
    result$variable <- variable
    result$model_scale <- if (use_logit) "logit" else "identity"
    result$practice_n <- sum(d$n)
    result
  }

  set.seed(seed)
  main <- bind_rows(lapply(variables, function(v) run_sii(v, v %in% c("hyp_prevalence", "hyp_treated_target"))))
  set.seed(seed)
  identity <- bind_rows(lapply(variables, function(v) run_sii(v, FALSE)))
  # Identify the SII method used in the saved estimates.
  saved_order <- match(variables, saved$variable)
  stopifnot(!anyNA(saved_order), all(saved$n[saved_order] == main$practice_n))
  point_check <- data.frame(
    variable = variables,
    saved_sii = saved$sii[saved_order],
    logit_main_sii = main$sii,
    identity_sii = identity$sii,
    saved_rii = saved$rii[saved_order],
    logit_main_rii = main$rii,
    identity_rii = identity$rii
  )
  main_matches <- max(abs(point_check$saved_sii - point_check$logit_main_sii)) < 1e-9
  identity_matches <- max(abs(point_check$saved_sii - point_check$identity_sii)) < 1e-9
  if (!main_matches && !identity_matches) {
    stop("The saved Table2_numeric.csv matches neither fitted specification. Check the decile inputs before using these results.")
  }
  message("Saved point estimates match the ", if (main_matches) "logit main" else "identity",
          " specification. New main results use logit for the two proportions.")
  write.csv(point_check, file.path(validation_out, "saved_point_estimate_check.csv"), row.names = FALSE)
  saveRDS(list(main = main, identity = identity, seed = seed, repetitions = repetitions), file.path(validation_out, "inequality_models.rds"))
  write.csv(main, file.path(validation_out, "Table2_full_PHE_output.csv"), row.names = FALSE)
  write.csv(identity, file.path(validation_out, "identity_sensitivity_full.csv"), row.names = FALSE)

  ci_field <- function(data, prefix) {
    name <- grep(paste0("^", prefix), names(data), value = TRUE)
    stopifnot(length(name) == 1L)
    data[[name]]
  }
  table2 <- data.frame(
    Outcome = labels, n = main$practice_n,
    SII = sprintf("%.2f (%.2f to %.2f)", main$sii, ci_field(main, "sii_lower"), ci_field(main, "sii_upper")),
    RII = sprintf("%.3f (%.3f to %.3f)", main$rii, ci_field(main, "rii_lower"), ci_field(main, "rii_upper")),
    check.names = FALSE
  )
  table2$RII[main$variable == "hyp_prev_residual"] <- "Not applicable"
  write.csv(table2, file.path(validation_out, "Table2_final.csv"), row.names = FALSE)
  print(table2, row.names = FALSE)

  # Inspect the model on cumulative population ranks, using the saved decile inputs.
  plot_data <- list()
  plot_fits <- list()
  plot_labels <- c("Sex-balanced life expectancy (years)", "Recorded hypertension prevalence (%)",
                   "Age-structure-adjusted prevalence (residual pp)", "Hypertension treated to target (%)")
  for (i in seq_along(variables)) {
    d <- deciles[deciles$variable == variables[i], ]
    d <- d[order(d$dep_decile), ]
    d$rank <- (cumsum(d$population) - d$population / 2) / sum(d$population)
    d$weight <- d$population / sum(d$population)
    is_proportion <- variables[i] %in% c("hyp_prevalence", "hyp_treated_target")
    d$response <- if (is_proportion) qlogis(d$value / 100) else d$value
    fit <- lm(response ~ rank, weights = weight, data = d)
    ranks <- data.frame(rank = seq(0, 1, length.out = 201))
    values <- predict(fit, ranks)
    ranks$value <- if (is_proportion) 100 * plogis(values) else as.numeric(values)
    ranks$Outcome <- d$Outcome <- factor(plot_labels[i], levels = plot_labels)
    plot_data[[i]] <- d
    plot_fits[[i]] <- ranks
  }
  fit_plot <- ggplot(bind_rows(plot_data), aes(rank, value)) +
    geom_errorbar(aes(ymin = lower95, ymax = upper95), width = 0.009, colour = "#8a9fac") +
    geom_point(colour = "#215e87", size = 1.6) +
    geom_line(data = bind_rows(plot_fits), colour = "#b7472a", linewidth = 0.6) +
    facet_wrap(~Outcome, scales = "free_y", ncol = 2) +
    labs(x = "Cumulative registered population rank\n0 = least deprived; 1 = most deprived", y = NULL,
         caption = "Points and intervals are saved decile estimates. Curves are the fitted inequality models.\nAdjusted prevalence is displayed as residual percentage points.") +
    theme_bw(base_size = 10) + theme(strip.text = element_text(size = 9), panel.grid.minor = element_blank())
  ggsave(file.path(validation_out, "inequality_model_fit_check.png"), fit_plot, width = 10, height = 6, dpi = 300)
  ggsave(file.path(validation_out, "inequality_model_fit_check.pdf"), fit_plot, width = 10, height = 6)
  writeLines(capture.output(sessionInfo()), file.path(validation_out, "inequality_sessionInfo.txt"))
  write.csv(data.frame(file = input, md5 = unname(tools::md5sum(input)), seed = seed,
                       repetitions = repetitions, package = as.character(packageVersion("PHEindicatormethods"))),
            file.path(validation_out, "inequality_run_record.csv"), row.names = FALSE)
})
