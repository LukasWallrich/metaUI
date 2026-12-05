# Parity of metaui_model() rows with the explicit string rows they replace, for the three
# custom models of the Coles et al. (2019) worked example. Run from the package root:
#   Rscript validation/model-constructor/compare.R
suppressPackageStartupMessages({library(dplyr)})
pkgload::load_all(".", quiet = TRUE)
coles <- read.csv("inst/extdata/coles2019.csv") |>
  mutate(paq = factor(paq, c("no", "yes"), c("Emotional experience", "Affective judgement")),
    file_drawer = factor(file_drawer, c("no", "yes"), c("Published", "Unpublished")),
    proc_aware = factor(proc_aware, c("no", "yes"), c("Unaware", "Aware")),
    w_v_b = factor(w_v_b, c("between", "within"), c("Between-subjects", "Within-subjects")))
d <- suppressMessages(prepare_data(coles, study_label = "study_id", es_id = "es_id", es_field = "yi", variance = "vi",
  es_type = "SMD", direction = "positive",
  filters = c("Outcome type" = "paq", "Procedure" = "proc", "Stimulus" = "stim", "Participant awareness" = "proc_aware",
    "Publication status" = "file_drawer", "Design" = "w_v_b", "Year" = "year")))
correlation_dependent <- 0.8  # as labels_and_options.R sets it in the app
primary_name <- "Correlated-Effects RVE (Coles et al., 2019)"
old <- dplyr::bind_rows(
  tibble::tibble(name = primary_name, aggregated = FALSE,
    es = "as.numeric(mod$reg_table$b.r)", LCL = "mod$reg_table$CI.L", UCL = "mod$reg_table$CI.U", k = "sum(mod$k)",
    LCL90 = "mod$reg_table$b.r - qt(.95, mod$reg_table$dfs) * mod$reg_table$SE",
    UCL90 = "mod$reg_table$b.r + qt(.95, mod$reg_table$dfs) * mod$reg_table$SE",
    interval_type = "95% CI (cluster-robust, large-sample)",
    code = paste0('robumeta::robu(metaUI__effect_size ~ 1, data = df, ',
      'studynum = metaUI__study_id, var.eff.size = metaUI__variance, ',
      'modelweights = "CORR", small = FALSE, rho = correlation_dependent)')),
  tibble::tibble(name = "CHE Multilevel Model + CR2", aggregated = FALSE,
    es = "as.numeric(mod$b)", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k",
    LCL90 = "predict(mod, level = 90)$ci.lb", UCL90 = "predict(mod, level = 90)$ci.ub",
    interval_type = "95% CI (CR2 cluster-robust)",
    code = paste0('metafor::robust(metafor::rma.mv(yi = metaUI__effect_size, ',
      'V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id, ',
      'obs = metaUI__effect_id, rho = correlation_dependent, data = df), ',
      'random = ~ 1 | metaUI__study_id / metaUI__effect_id, ',
      'test = "t", dfs = "contain", data = df, method = "REML"), ',
      'cluster = df$metaUI__study_id, clubSandwich = TRUE)')),
  tibble::tibble(name = "Trim-and-fill (BHHR unweighted, r = .5)", aggregated = FALSE,
    es = "as.numeric(mod$b)", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k - mod$k0",
    LCL90 = "predict(mod, level = 90)$ci.lb", UCL90 = "predict(mod, level = 90)$ci.ub",
    interval_type = "95% CI (model-based, BHHR study composites)",
    code = paste0('local({ agg <- metafor::aggregate.escalc(',
      'metafor::escalc(yi = metaUI__effect_size, vi = metaUI__variance, data = df), ',
      'cluster = metaUI__study_id, rho = 0.5, struct = "CS", weighted = FALSE); ',
      'metafor::trimfill(metafor::rma(yi = yi, vi = vi, data = agg, method = "REML")) })')))

# New interface: the chunks proposed for the manuscript.
coles_primary <- metaui_model(primary_name, extract = "robu",
  fit = robumeta::robu(metaUI__effect_size ~ 1, data = df,
    studynum = metaUI__study_id, var.eff.size = metaUI__variance,
    modelweights = "CORR", small = FALSE, rho = correlation_dependent),
  interval_type = "95% CI (cluster-robust, large-sample)")
che_cr2_row <- metaui_model("CHE Multilevel Model + CR2", extract = "rma",
  fit = metafor::robust(
    metafor::rma.mv(yi = metaUI__effect_size,
      V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id,
                         obs = metaUI__effect_id, rho = correlation_dependent, data = df),
      random = ~ 1 | metaUI__study_id / metaUI__effect_id,
      test = "t", dfs = "contain", data = df, method = "REML"),
    cluster = df$metaUI__study_id, clubSandwich = TRUE),
  interval_type = "95% CI (CR2 cluster-robust)")
bhhr_tf_row <- metaui_model("Trim-and-fill (BHHR unweighted, r = .5)",
  fit = {
    agg <- metafor::aggregate.escalc(
      metafor::escalc(yi = metaUI__effect_size, vi = metaUI__variance, data = df),
      cluster = metaUI__study_id, rho = 0.5, struct = "CS", weighted = FALSE)
    metafor::trimfill(metafor::rma(yi = yi, vi = vi, data = agg, method = "REML"))
  },
  extract = "rma", k = mod$k - mod$k0,  # count observed studies only
  interval_type = "95% CI (model-based, BHHR study composites)")
new <- dplyr::bind_rows(coles_primary, che_cr2_row, bhhr_tf_row)

cols <- c("Model", "es", "LCL", "UCL", "k", "k_unit", "LCL90", "UCL90", "interval_type", "status", "PI_LCL", "PI_UCL", "tau")
selections <- list(full = d,
  uc4 = d[d[["metaUI__filter_Outcome type"]] == "Emotional experience" & d[["metaUI__filter_Publication status"]] == "Published", ],
  affective = d[d[["metaUI__filter_Outcome type"]] == "Affective judgement", ])
for (s in names(selections)) for (agg in c("unweighted", "gls")) {
  a <- metaUI_fit_models(selections[[s]], old, .8, agg)$table[cols]
  b <- metaUI_fit_models(selections[[s]], new, .8, agg)$table[cols]
  cat(sprintf("%-9s %-10s identical: %s\n", s, agg, identical(a, b)))
  if (s != "affective" || agg == "unweighted") print(b[c("Model", "es", "LCL", "UCL", "LCL90", "UCL90", "k", "k_unit")], digits = 7, row.names = FALSE)
  for (bound in c(.1, .2, .3)) {
    ea <- metaUI_interval_assessment(a, bound, "SMD"); eb <- metaUI_interval_assessment(b, bound, "SMD")
    if (!identical(ea, eb)) cat("  equivalence differs at", bound, "\n")
  }
  if (s == "uc4" && agg == "unweighted") print(metaUI_interval_assessment(b, .2, "SMD")[c("Model", "assessment", "interval")], row.names = FALSE)
}
cat("Roles (NA = custom):", vapply(1:3, function(i) metaUI_model_role(new[i, ], NA_character_), ""), "\n")
# Moderator analysis: the CHE + CR2 row as primary is extended directly; the RVE primary falls back to CHE.
for (i in 1:2) {
  for (tab in list(old, new)) {
    expr <- metaUI_moderator_code(tab$code[i], ~ `metaUI__filter_Outcome type`)
    cat(tab$name[i], "-> extendable:", !is.null(expr), "\n")
  }
}
mod_old <- metaUI_moderator_fit(d, "metaUI__filter_Outcome type", list(name = old$name[2], code = old$code[2]), .8)
mod_new <- metaUI_moderator_fit(d, "metaUI__filter_Outcome type", list(name = new$name[2], code = new$code[2]), .8)
cat("CHE+CR2 as primary: working =", mod_new$working, "; identical to old:", isTRUE(all.equal(mod_old[c("working", "method", "levels", "omnibus")], mod_new[c("working", "method", "levels", "omnibus")])), "\n")
print(mod_new$levels)
rve_new <- metaUI_moderator_fit(d, "metaUI__filter_Outcome type", list(name = new$name[1], code = new$code[1]), .8)
cat("RVE primary: working =", rve_new$working, "\n")
