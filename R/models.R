#' Default models
#'
#' The models that a generated app compares unless the authors choose others: a random-effects
#' multilevel model and robust variance estimation for the average effect, and trim-and-fill,
#' p-uniform*, a selection model and PET-PEESE to explore publication bias. Each is a
#' [metaui_model()] row, so authors can filter them by `name`, combine them with their own
#' models through [dplyr::bind_rows()], and read their code by printing this function.
#'
#' @param one_effect_per_study If `TRUE`, the multilevel model and robust variance estimation
#'   are replaced by one standard random-effects model (`metafor::rma.uni`, REML, Hartung-Knapp
#'   interval). [generate_shiny()] uses this when every study in the data has one effect, and refuses it
#'   for data in which a study has several effects.
#' @return A model table (class `metaui_models`) with one row per model.
#' @export
#' @examples
#' models <- metaui_default_models()
#' models$name
#' # Keep the average-effect models only, and add your own model first
#' mine <- metaui_model("Random-effects model (REML)", extract = "rma",
#'   fit = metafor::rma(yi = metaUI__effect_size, vi = metaUI__variance, data = df),
#'   interval_type = "95% confidence interval (Wald)")
#' models <- dplyr::bind_rows(mine, dplyr::filter(models, !aggregated))
#' if (exists("app_data")) {
#'   generate_shiny(app_data, dataset_name = "Your meta-analysis", models = models,
#'     primary_model = "Random-effects model (REML)")
#' }
metaui_default_models <- function(one_effect_per_study = FALSE) {
  # With one effect per study, the multilevel model is the standard random-effects model and
  # RVE adds little, so one random-effects row replaces both.
  average <- if (isTRUE(one_effect_per_study)) {
    metaui_model("Random-Effects Model",
      fit = metaUI_univariate(df$metaUI__effect_size, df$metaUI__se, method = "REML"),
      extract = "rma")
  } else dplyr::bind_rows(
    metaui_model("Random-Effects Multilevel Model", fit = metaUI_multilevel_fit(df), extract = "rma"),
    metaui_model("Robust Variance Estimation", fit = metaUI_rve_fit(df), extract = "robu")
  )
  # The bias models use one row per study. Their 90% intervals serve only the equivalence
  # assessment (two one-sided tests at .05).
  dplyr::bind_rows(average,
    metaui_model("Trim-and-fill", aggregated = TRUE, fit = metaUI_trimfill(df),
      extract = "rma", k = mod$k - mod$k0),
    metaui_model("P-uniform star", aggregated = TRUE,
      fit = puniform::puni_star(yi = df$metaUI__effect_size, vi = df$metaUI__variance,
        alpha = .05, side = "right", method = "ML", boot = FALSE),
      es = mod$est, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k,
      LCL90 = metaUI_puni_star_interval(mod, df)[1], UCL90 = metaUI_puni_star_interval(mod, df)[2]),
    metaui_model("Hedges-Vevea Selection Model", aggregated = TRUE,
      fit = weightr::weightfunct(df$metaUI__effect_size, df$metaUI__variance, steps = c(0.025, 1), fe = FALSE),
      es = as.numeric(mod$output_adj$par[2]), LCL = mod$ci.lb_adj[2], UCL = mod$ci.ub_adj[2], k = mod$k,
      LCL90 = mod$output_adj$par[2] - qnorm(.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(.975)),
      UCL90 = mod$output_adj$par[2] + qnorm(.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(.975))),
    # P-curve estimates are off by default. They are Cohen's d (SMD data only), signed by the
    # declared direction, not by another model. Fisher's z is about d/2, so a d estimate reads
    # as roughly double next to Fisher's z estimates. To add them:
    # metaui_model("P-Curve (first value)", fit = metaUI_pcurve_fit(df, "first"),
    #   es = mod$dEstimate, LCL = NA, UCL = NA, k = mod$kAnalyzed)
    metaui_model("Precision Effect Test", aggregated = TRUE,
      fit = lm(metaUI__effect_size ~ sqrt(metaUI__variance), data = df, weights = 1 / metaUI__variance),
      es = as.numeric(mod$coefficients[1]), LCL = confint(mod)[1, 1], UCL = confint(mod)[1, 2], k = mod$df + 2,
      LCL90 = confint(mod, level = .9)[1, 1], UCL90 = confint(mod, level = .9)[1, 2]),
    metaui_model("Precision Effect Estimate using Standard Error", aggregated = TRUE,
      fit = lm(metaUI__effect_size ~ metaUI__variance, data = df, weights = 1 / metaUI__variance),
      es = as.numeric(mod$coefficients[1]), LCL = confint(mod)[1, 1], UCL = confint(mod)[1, 2], k = mod$df + 2,
      LCL90 = confint(mod, level = .9)[1, 1], UCL90 = confint(mod, level = .9)[1, 2])
  )
}
