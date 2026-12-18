# CVD sensitivity analyses using saved primary datasets.
# Called by run_analysis.R --mode=sensitivities or --mode=full.

run_cvd_revision_checks <- function(input_dir = NULL, output_dir = "revision_checks_R",
                                    B = 5000L, seed = 20261113L) {
  if (is.null(input_dir)) {
    candidates <- c("outputs", "outputs+validation", "analysis_work")
    good <- vapply(candidates, function(p) file.exists(file.path(p, "internal", "classified.rds")), logical(1))
    if (!any(good)) stop("Set input_dir to the folder containing internal/classified.rds.")
    input_dir <- candidates[which(good)[1]]
  }
  if (normalizePath(input_dir, mustWork = TRUE) == normalizePath(output_dir, mustWork = FALSE))
    stop("output_dir must differ from input_dir.")
  stopifnot(length(B) == 1L, is.finite(B), B >= 1000, B == as.integer(B))
  B <- as.integer(B)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  get_csv <- function(path) read.csv(file.path(input_dir, path), stringsAsFactors = FALSE, check.names = FALSE)
  write_csv <- function(x, name) write.csv(x, file.path(output_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  base_df <- function(path) { x <- readRDS(file.path(input_dir, path)); class(x) <- "data.frame"; x }
  d <- base_df("internal/cvd_data.rds")
  cdata <- base_df("internal/classified.rds")
  saved_flags <- get_csv("internal/flag_stability.csv")
  reg <- d[match(saved_flags$PRACTICE_CODE, d$PRACTICE_CODE), , drop = FALSE]
  stopifnot(nrow(d) == 254L, sum(d$list_size) == 3003422,
            nrow(cdata) == 253L, nrow(reg) == 249L,
            !anyDuplicated(d$PRACTICE_CODE), !anyNA(reg$PRACTICE_CODE))
  add_age <- function(x) {
    x$pct_65to74 <- x$pct_65plus - x$pct_75plus
    x$pct_75to84 <- x$pct_75plus - x$pct_85plus
    x$pct_18to64 <- 100 - x$pct_under18 - x$pct_65plus
    x$log_list_size <- log(x$list_size)
    stopifnot(all(x[c("pct_65to74", "pct_75to84", "pct_18to64")] >= 0))
    x
  }
  cdata <- add_age(cdata); reg <- add_age(reg)
  z <- function(x) as.numeric(scale(x))
  age <- c("pct_under18", "pct_65to74", "pct_75to84", "pct_85plus")
  base <- c("imd_mean", "log_list_size", "pct_ltc")
  prevention_vars <- c("hyp_treated_target", "hyp_bp_recorded", "bp_recorded_45plus")
  morbidity_vars <- c("chd_prev", "stroke_prev", "hf_prev", "diabetes_prev")
  categories <- c("Priority desert", "Watch", "Maintain", "Investigate")
  signal <- function(x, threshold = 1.5) ifelse(x >= threshold, "Potential positive deviant",
    ifelse(x <= -threshold, "Support/review", "Broadly as expected"))
  score <- function(x, age_terms = "pct_75plus", prev = prevention_vars) {
    le <- rowMeans(cbind(z(-x$le_female), z(-x$le_male)))
    morbidity <- sapply(morbidity_vars, function(v) {
      y <- if (length(age_terms)) residuals(lm(reformulate(age_terms, v), data = x)) else x[[v]]
      z(y)
    })
    p <- rowMeans(sapply(prev, function(v) z(x[[v]])), na.rm = TRUE)
    burden <- rowMeans(cbind(le, morbidity))
    ph <- p > median(p); bh <- burden > median(burden)
    label <- ifelse(!ph & bh, categories[1], ifelse(ph & bh, categories[2], ifelse(ph & !bh, categories[3], categories[4])))
    list(label = label, prevention = p, burden = burden)
  }
  baseline_score <- score(cdata)
  stopifnot(identical(baseline_score$label, as.character(cdata$quadrant)),
            max(abs(baseline_score$prevention - cdata$prevention)) < 1e-9,
            max(abs(baseline_score$burden - cdata$burden)) < 1e-9)
  priority <- cdata$PRACTICE_CODE[cdata$quadrant == "Priority desert"]
  stopifnot(length(priority) == 64L)

  # 1. Equal-size targeting comparisons and quartile sensitivity.
  common <- cdata[is.finite(cdata$hyp_treated_target), , drop = FALSE]
  stopifnot(nrow(common) == 250L, all(priority %in% common$PRACTICE_CODE))
  compare <- function(variable, decreasing, k, label) {
    rank <- if (decreasing) order(-common[[variable]], common$PRACTICE_CODE) else order(common[[variable]], common$PRACTICE_CODE)
    selected <- common$PRACTICE_CODE[rank[seq_len(k)]]
    data.frame(rule = label, eligible_n = nrow(common), selected_n = k,
      shared_with_framework = length(intersect(selected, priority)), framework_only = length(setdiff(priority, selected)),
      comparator_only = length(setdiff(selected, priority)),
      framework_only_pct = 100 * length(setdiff(priority, selected))/length(priority),
      jaccard = length(intersect(selected, priority))/length(union(selected, priority)),
      last_selected_value = common[[variable]][rank[k]], next_value = common[[variable]][rank[k+1]])
  }
  targeting <- rbind(compare("imd_mean", TRUE, 64L, "Deprivation only"),
                     compare("hyp_treated_target", FALSE, 64L, "Treatment-to-target only"))
  stopifnot(identical(targeting$shared_with_framework, c(40L, 35L)))
  write_csv(targeting, "01_targeting_comparison")
  write_csv(rbind(compare("imd_mean", TRUE, ceiling(nrow(common)/4), "Deprivation quartile"),
    compare("hyp_treated_target", FALSE, ceiling(nrow(common)/4), "Treatment quartile")), "01_targeting_quartile_sensitivity")
  membership <- common[c("PRACTICE_CODE", "PRACTICE_NAME", "list_size", "imd_mean", "hyp_treated_target", "quadrant")]
  membership$framework_priority <- membership$PRACTICE_CODE %in% priority
  membership$deprivation_only <- membership$PRACTICE_CODE %in% common$PRACTICE_CODE[order(-common$imd_mean, common$PRACTICE_CODE)[1:64]]
  membership$treatment_only <- membership$PRACTICE_CODE %in% common$PRACTICE_CODE[order(common$hyp_treated_target, common$PRACTICE_CODE)[1:64]]
  write_csv(membership, "01_targeting_membership")

  # 2. Partial age adjustment. These are regression coefficients, not SII.
  hc3 <- function(fit) {
    X <- model.matrix(fit); bread <- solve(crossprod(X))
    u <- residuals(fit)/(1-hatvalues(fit))
    bread %*% crossprod(X, X * as.numeric(u^2)) %*% bread
  }
  age_specs <- list(Crude = character(), `Original 75+ adjustment` = "pct_75plus",
    `Older age bands` = c("pct_65to74", "pct_75to84", "pct_85plus"),
    `Under 18 and older age bands` = age)
  age_results <- do.call(rbind, lapply(names(age_specs), function(label) {
    f <- lm(reformulate(c("imd_mean", age_specs[[label]]), "hyp_prevalence"), data = cdata)
    ci <- confint(f)["imd_mean", ]; se <- sqrt(diag(hc3(f)))["imd_mean"]; q <- qt(.975, df.residual(f))
    data.frame(model = label, n = nobs(f), imd_coefficient = coef(f)["imd_mean"],
      ci_low = ci[1], ci_high = ci[2], hc3_ci_low = coef(f)["imd_mean"]-q*se,
      hc3_ci_high = coef(f)["imd_mean"]+q*se, r_squared = summary(f)$r.squared, row.names = NULL)
  }))
  stopifnot(abs(age_results$imd_coefficient[2] - .1102958024906128) < 1e-9)
  write_csv(age_results, "02_age_adjustment_sensitivity")
  alt_specs <- list(`QRISK added` = list(cdata, "pct_75plus", c(prevention_vars, "qrisk_lipid_therapy")),
    `Unadjusted morbidity` = list(cdata, character(), prevention_vars),
    `Detailed age adjustment of morbidity` = list(cdata, age, prevention_vars),
    `Complete prevention components` = list(cdata[complete.cases(cdata[prevention_vars]), ], "pct_75plus", prevention_vars))
  overlaps <- do.call(rbind, lapply(names(alt_specs), function(label) {
    a <- alt_specs[[label]]; s <- score(a[[1]], a[[2]], a[[3]])
    alt <- a[[1]]$PRACTICE_CODE[s$label == "Priority desert"]
    data.frame(specification = label, n = nrow(a[[1]]), priority_n = length(alt),
      shared_priority_n = length(intersect(priority, alt)), removed_n = length(setdiff(priority, alt)),
      added_n = length(setdiff(alt, priority)), baseline_retained_pct = 100*length(intersect(priority, alt))/64,
      jaccard = length(intersect(priority, alt))/length(union(priority, alt)))
  }))
  stopifnot(identical(overlaps$shared_priority_n, c(56L,48L,62L,64L)))
  write_csv(overlaps, "03_composite_membership_overlap")

  # 3. Summarise primary bootstrap retention at practice level.
  st <- get_csv("internal/classification_stability.csv")
  counts <- get_csv("audit/bootstrap_priority_counts.csv")$count
  baseline_labels <- st$baseline
  selected <- baseline_labels == "Priority desert"
  corrected <- data.frame(baseline = sum(selected), replicates = length(counts), median = median(counts),
    q1 = unname(quantile(counts,.25)), q3 = unname(quantile(counts,.75)), minimum = min(counts), maximum = max(counts),
    retained_80pct = sum(st$retention[selected] >= .8), modal_priority = sum(st$modal[selected] == "Priority desert"))
  stopifnot(corrected$retained_80pct == 49L, corrected$modal_priority == 63L)
  write_csv(corrected, "04_classifier_stability_corrected")

  # 4. Original treatment model, diagnostics, covariate and threshold checks.
  fit <- lm(reformulate(base, "hyp_treated_target"), data = reg)
  residual_z <- z(residuals(fit)); baseline_flags <- signal(residual_z)
  stopifnot(max(abs(residuals(fit)-saved_flags$residual)) < 1e-9,
            identical(baseline_flags, saved_flags$flag))
  ci <- confint(fit); se_rob <- sqrt(diag(hc3(fit))); q <- qt(.975, df.residual(fit))
  write_csv(data.frame(term = names(coef(fit)), coefficient = coef(fit), se = sqrt(diag(vcov(fit))),
    ci_low = ci[,1], ci_high = ci[,2], hc3_se = se_rob, hc3_ci_low = coef(fit)-q*se_rob,
    hc3_ci_high = coef(fit)+q*se_rob, row.names = NULL), "05_treatment_coefficients")
  n <- nrow(reg); p <- length(coef(fit))
  diagnostic <- reg[c("PRACTICE_CODE", "PRACTICE_NAME", "hyp_treated_target")]
  diagnostic$fitted <- fitted(fit); diagnostic$residual <- residuals(fit); diagnostic$residual_z <- residual_z
  diagnostic$leverage <- hatvalues(fit); diagnostic$cooks_distance <- cooks.distance(fit)
  diagnostic$externally_studentised_residual <- rstudent(fit); diagnostic$flag <- baseline_flags
  write_csv(diagnostic, "05_treatment_practice_diagnostics")
  vif <- vapply(base, function(v) 1/(1-summary(lm(reformulate(setdiff(base,v), v), data=reg))$r.squared), numeric(1))
  write_csv(data.frame(term = names(vif), vif = as.numeric(vif)), "05_treatment_vif")
  auxiliary <- lm(I(residuals(fit)^2) ~ model.matrix(fit)[,-1])
  bp <- n * summary(auxiliary)$r.squared
  reset <- lm(reg$hyp_treated_target ~ model.matrix(fit)[,-1] + I(fitted(fit)^2) + I(fitted(fit)^3))
  reset_f <- ((deviance(fit)-deviance(reset))/2)/(deviance(reset)/df.residual(reset))
  write_csv(data.frame(n=n,r_squared=summary(fit)$r.squared,residual_sd=sd(residuals(fit)),
    bp_lm=bp,bp_p=pchisq(bp,length(base),lower.tail=FALSE),reset_f=reset_f,
    reset_p=pf(reset_f,2,df.residual(reset),lower.tail=FALSE),
    cook_over_4n=sum(cooks.distance(fit)>4/n),high_leverage=sum(hatvalues(fit)>2*p/n),
    external_student_over_3=sum(abs(rstudent(fit))>3)), "05_treatment_diagnostic_summary")
  reg$imd_squared <- (reg$imd_mean-mean(reg$imd_mean))^2
  specs <- list(`Original model`=base, `Add age 75+`=c(base,"pct_75plus"),
    `Add detailed age`=c(base,age), `Add ethnic composition`=c(base,"pct_nonwhite"),
    `Add detailed age and ethnic composition`=c(base,age,"pct_nonwhite"), `Add quadratic IMD`=c(base,"imd_squared"))
  flag_counts <- function(current, baseline=baseline_flags) {
    out <- c()
    for (lab in c("Potential positive deviant","Support/review")) {
      key <- if(lab=="Potential positive deviant") "learning" else "support"
      out[paste0(key,"_n")] <- sum(current==lab)
      out[paste0(key,"_shared")] <- sum(current==lab & baseline==lab)
      out[paste0(key,"_removed")] <- sum(current!=lab & baseline==lab)
      out[paste0(key,"_added")] <- sum(current==lab & baseline!=lab)
    }
    out
  }
  models <- lapply(specs, function(terms) lm(reformulate(terms,"hyp_treated_target"), data=reg))
  model_results <- do.call(rbind,lapply(names(models),function(label) {
    f <- models[[label]]
    data.frame(model=label,n=nobs(f),r_squared=summary(f)$r.squared,
      adjusted_r_squared=summary(f)$adj.r.squared,imd_coefficient=coef(f)["imd_mean"],
      as.list(flag_counts(signal(z(residuals(f))))),row.names=NULL)
  }))
  write_csv(model_results,"06_treatment_model_sensitivity")
  loo_fractions <- numeric(n); loo <- vector("list",n)
  for(i in seq_len(n)) {
    f <- lm(reformulate(base,"hyp_treated_target"),data=reg[-i,])
    labels <- signal(z(residuals(f)))
    loo_fractions[-i] <- loo_fractions[-i] + as.integer(labels==baseline_flags[-i])
    loo[[i]] <- data.frame(omitted_practice=reg$PRACTICE_CODE[i],imd_coefficient=coef(f)["imd_mean"],
      any_label_changed=sum(labels!=baseline_flags[-i]),row.names=NULL)
  }
  write_csv(do.call(rbind,loo),"07_treatment_leave_one_out_runs")
  write_csv(data.frame(PRACTICE_CODE=reg$PRACTICE_CODE,baseline_flag=baseline_flags,
    baseline_flag_fraction=loo_fractions/(n-1)),"07_treatment_leave_one_out_retention")
  write_csv(do.call(rbind,lapply(c(1,1.25,1.5,1.75,2),function(tau)
    data.frame(threshold=tau,as.list(flag_counts(signal(residual_z,tau)))))),"08_residual_threshold_sensitivity")
  pdf(file.path(output_dir,"treatment_diagnostics.pdf"),width=10,height=8)
  par(mfrow=c(2,2),mar=c(4,4,2,1));plot(fit,which=c(1,2,4,5),ask=FALSE);dev.off()

  # 5. Sensitivity to measurement-error assumptions.
  audit <- get_csv("internal/bootstrap_source_checks.csv")
  stopifnot(!anyDuplicated(paste(audit$PRACTICE_CODE,audit$variable)))
  components <- c(prevention_vars,morbidity_vars)
  row_z <- function(x) {
    e <- sweep(x,1,rowMeans(x,na.rm=TRUE),"-")
    scale <- sqrt(rowSums(e^2,na.rm=TRUE)/(rowSums(is.finite(x))-1))
    sweep(e,1,scale,"/")
  }
  N <- nrow(cdata); set.seed(seed+71L)
  zf <- matrix(rnorm(B*N),B,N); zm <- matrix(rnorm(B*N),B,N)
  le_scale <- sqrt(median(cdata$list_size)/cdata$list_size)
  X_age <- model.matrix(~pct_75plus,cdata)
  projection <- solve(crossprod(X_age),t(X_age))
  reg_index <- match(reg$PRACTICE_CODE,cdata$PRACTICE_CODE)
  priority_results <- priority_practices <- priority_counts <- flag_results <- flag_practices <- list()
  for (centre in c("count_ratio","published_rate")) {
    set.seed(seed+19L)
    draws <- setNames(vector("list",length(components)),components)
    for(v in components) {
      src <- audit[match(paste(cdata$PRACTICE_CODE,v),paste(audit$PRACTICE_CODE,audit$variable)),]
      observed <- cdata[[v]]; den <- src$denominator; count <- src$count
      valid <- is.finite(observed)&is.finite(den)&is.finite(count)&den>=1&count>=0&count<=den
      m <- matrix(rep(observed,each=B),B,N)
      prob <- if(centre=="count_ratio") count[valid]/den[valid] else observed[valid]/100
      nn <- round(den[valid])
      m[,valid] <- matrix(100*rbinom(B*sum(valid),rep(nn,each=B),rep(prob,each=B))/rep(nn,each=B),B,sum(valid))
      draws[[v]] <- m
    }
    prev_z <- lapply(draws[prevention_vars],row_z)
    prev_sum <- Reduce(`+`,lapply(prev_z,function(m){m[is.na(m)]<-0;m}))
    available <- Reduce(`+`,lapply(prev_z,is.finite))
    prev <- prev_sum/available
    ph <- prev > apply(prev,1,median)
    morbidity_sum <- Reduce(`+`,lapply(draws[morbidity_vars],function(m) row_z(m-(m%*%t(projection))%*%t(X_age))))
    for(setting in list(c(.25,0),c(.5,0),c(1,0),c(.5,1))) {
      le_se <- setting[1]; rho <- setting[2]
      female <- sweep(sweep(zf,2,le_se*le_scale,"*"),2,cdata$le_female,"+")
      male <- sweep(sweep(if(rho==0) zm else zf,2,le_se*le_scale,"*"),2,cdata$le_male,"+")
      life <- (row_z(-female)+row_z(-male))/2
      burden <- (life+morbidity_sum)/5
      bh <- burden > apply(burden,1,median)
      labs <- matrix(ifelse(!ph&bh,1L,ifelse(ph&bh,2L,ifelse(ph&!bh,3L,4L))),B,N)
      # Validate a vectorised replicate against the canonical single-replicate scorer.
      example <- cdata
      for(v in components) example[[v]] <- draws[[v]][1,]
      example$le_female <- female[1,];example$le_male <- male[1,]
      stopifnot(identical(score(example)$label,categories[labs[1,]]))
      probs <- sapply(1:4,function(k) colMeans(labs==k))
      retention <- probs[cbind(seq_len(N),match(as.character(cdata$quadrant),categories))]
      counts_new <- rowSums(labs==1L); selected <- cdata$quadrant=="Priority desert"
      scenario <- paste0(centre,"_SE",le_se,"_sexrho",rho)
      priority_results[[scenario]] <- data.frame(scenario=scenario,centre=centre,median_le_se=le_se,
        sex_error_correlation=rho,replicates=B,median_count=median(counts_new),q1=unname(quantile(counts_new,.25)),
        q3=unname(quantile(counts_new,.75)),count_p025=unname(quantile(counts_new,.025)),
        count_p975=unname(quantile(counts_new,.975)),retained_80pct=sum(retention[selected]>=.8),
        modal_priority=sum(max.col(probs,ties.method="first")[selected]==1L))
      priority_practices[[scenario]] <- data.frame(scenario=scenario,PRACTICE_CODE=cdata$PRACTICE_CODE,
        baseline=as.character(cdata$quadrant),retention=retention,priority_probability=probs[,1],
        retention_mc_se=sqrt(retention*(1-retention)/B))
      priority_counts[[scenario]] <- data.frame(scenario=scenario,replicate=seq_len(B),priority_count=counts_new)
    }
    y <- draws$hyp_treated_target[,reg_index,drop=FALSE]
    for(label in c("Original model","Add detailed age","Add ethnic composition","Add detailed age and ethnic composition")) {
      f <- models[[label]]; X <- model.matrix(f); pinv <- solve(crossprod(X),t(X))
      e <- y-(y%*%t(pinv))%*%t(X); zz <- row_z(e)
      lab <- matrix(signal(zz),B,n)
      baseline_model <- signal(z(residuals(f)))
      retention <- colMeans(lab==matrix(rep(baseline_model,each=B),B,n))
      for(cat in c("Potential positive deviant","Support/review","Broadly as expected")) {
        sel <- baseline_model==cat;key<-paste(centre,label,cat)
        flag_results[[key]] <- data.frame(centre=centre,model=label,flag=cat,n=sum(sel),replicates=B,
          retained_80pct=sum(retention[sel]>=.8),median_retention=median(retention[sel]))
      }
      flag_practices[[paste(centre,label)]] <- data.frame(centre=centre,model=label,PRACTICE_CODE=reg$PRACTICE_CODE,
        baseline_flag=baseline_model,flag_retention=retention,
        learning_probability=colMeans(lab=="Potential positive deviant"),support_probability=colMeans(lab=="Support/review"))
    }
    message("Finished uncertainty scenarios centred on ",centre)
  }
  priority_results <- do.call(rbind,priority_results);priority_practices<-do.call(rbind,priority_practices)
  flag_results<-do.call(rbind,flag_results);flag_practices<-do.call(rbind,flag_practices)
  write_csv(priority_results,"09_priority_bootstrap_scenarios")
  write_csv(priority_practices,"09_priority_bootstrap_practices")
  write_csv(do.call(rbind,priority_counts),"09_priority_bootstrap_counts")
  write_csv(flag_results,"10_flag_bootstrap_scenarios");write_csv(flag_practices,"10_flag_bootstrap_practices")
  selected <- priority_practices[priority_practices$baseline=="Priority desert",]
  prange <- aggregate(retention~PRACTICE_CODE,selected,function(x)c(min=min(x),max=max(x)))
  priorities <- data.frame(PRACTICE_CODE=prange$PRACTICE_CODE,min_retention=prange$retention[,"min"],max_retention=prange$retention[,"max"])
  priorities$retained_80_all_scenarios <- priorities$min_retention>=.8
  write_csv(priorities,"11_priority_followup_stability")
  candidate <- reg[c("PRACTICE_CODE","PRACTICE_NAME")];candidate$baseline_flag<-baseline_flags
  candidate$min_learning_probability <- vapply(candidate$PRACTICE_CODE,function(id) min(flag_practices$learning_probability[flag_practices$PRACTICE_CODE==id]),numeric(1))
  candidate$min_support_probability <- vapply(candidate$PRACTICE_CODE,function(id) min(flag_practices$support_probability[flag_practices$PRACTICE_CODE==id]),numeric(1))
  candidate$retained_80_all_scenarios <- ifelse(candidate$baseline_flag=="Potential positive deviant",candidate$min_learning_probability>=.8,
    ifelse(candidate$baseline_flag=="Support/review",candidate$min_support_probability>=.8,FALSE))
  candidate <- candidate[candidate$baseline_flag!="Broadly as expected",]
  write_csv(candidate,"11_candidate_followup_stability")
  saveRDS(list(seed=seed,replicates=B,priority=priority_results,flags=flag_results,
    formulas=lapply(models,function(f) paste(deparse(formula(f)),collapse=" ")),
    sessionInfo=sessionInfo()),file.path(output_dir,"run_record.rds"))
  capture.output(sessionInfo(),file=file.path(output_dir,"sessionInfo.txt"))
  writeLines(c(paste("Replicates:",B),paste("Seed:",seed),
    "Sensitivity analyses use the saved primary practice datasets.",
    "These analyses are exploratory; primary estimates are retained separately.",
    "SII estimates were not recalculated; the original PHEindicatormethods estimates are retained."),file.path(output_dir,"run_notes.txt"))
  print(targeting);print(age_results);print(priority_results,row.names=FALSE)
  message("Checks complete. Results written to ",normalizePath(output_dir))
  invisible(list(targeting=targeting,age=age_results,models=model_results,priority=priority_results,flags=flag_results))
}
