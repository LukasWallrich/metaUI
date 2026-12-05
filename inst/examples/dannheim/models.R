# GPL-3-or-later; trusted editable R; standalone specifications.
# The default models of metaUI, followed by the source's reference analysis.

# The models the app compares, one metaui_model() call each. The app fits each model to `df`,
# the visitor's selection (mapped columns carry the metaUI__ prefix; aggregated = TRUE gives one
# row per study), and reads the estimate, 95% interval (LCL, UCL), count (k) and 90% interval
# (LCL90, UCL90, for the equivalence assessment) from the fitted object `mod`.
# extract = "rma" or "robu" reads them as for an intercept-only metafor or robumeta model
# (metaUI_extract_presets in analysis.R); fields named after it replace the preset's code.
# LCL90 = NA, UCL90 = NA leaves a model out of the equivalence assessment. Shared settings such
# as correlation_dependent are in labels_and_options.R. Define helper functions above
# models_to_run; metaui_model() is defined in analysis.R.

models_to_run <- dplyr::bind_rows(
  metaui_model("Random-Effects Multilevel Model",
    fit = metaUI_multilevel_fit(df),
    extract = "rma"),

  metaui_model("Robust Variance Estimation",
    fit = metaUI_rve_fit(df),
    extract = "robu"),

  metaui_model("Trim-and-fill", aggregated = TRUE,
    fit = metaUI_trimfill(df),
    extract = "rma", k = mod$k - mod$k0),

  metaui_model("P-uniform star", aggregated = TRUE,
    fit = puniform::puni_star(
      yi = df$metaUI__effect_size,
      vi = df$metaUI__variance,
      alpha = 0.05,
      side = "right",
      method = "ML",
      boot = FALSE
    ),
    es = mod$est,
    LCL = mod$ci.lb,
    UCL = mod$ci.ub,
    k = mod$k,
    LCL90 = metaUI_puni_star_interval(mod, df)[1],
    UCL90 = metaUI_puni_star_interval(mod, df)[2]),

  metaui_model("Hedges-Vevea Selection Model", aggregated = TRUE,
    fit = weightr::weightfunct(
      df$metaUI__effect_size,
      df$metaUI__variance,
      steps = c(0.025, 1),
      fe = FALSE
    ),
    es = as.numeric(mod$output_adj$par[2]),
    LCL = mod$ci.lb_adj[2],
    UCL = mod$ci.ub_adj[2],
    k = mod$k,
    LCL90 = mod$output_adj$par[2] -
      qnorm(0.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2])/(2 * qnorm(0.975)),
    UCL90 = mod$output_adj$par[2] +
      qnorm(0.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2])/(2 * qnorm(0.975))),

  metaui_model("Precision Effect Test", aggregated = TRUE,
    fit = lm(
      metaUI__effect_size ~ sqrt(metaUI__variance),
      data = df,
      weights = 1/metaUI__variance
    ),
    es = as.numeric(mod$coefficients[1]),
    LCL = confint(mod)[1, 1],
    UCL = confint(mod)[1, 2],
    k = mod$df + 2,
    LCL90 = confint(mod, level = 0.9)[1, 1],
    UCL90 = confint(mod, level = 0.9)[1, 2]),

  metaui_model("Precision Effect Estimate using Standard Error", aggregated = TRUE,
    fit = lm(
      metaUI__effect_size ~ metaUI__variance,
      data = df,
      weights = 1/metaUI__variance
    ),
    es = as.numeric(mod$coefficients[1]),
    LCL = confint(mod)[1, 1],
    UCL = confint(mod)[1, 2],
    k = mod$df + 2,
    LCL90 = confint(mod, level = 0.9)[1, 1],
    UCL90 = confint(mod, level = 0.9)[1, 2]),

  # Source methodological reference on rounded extracted g/SE; GPL-3-or-later.
  # One author-composited effect per study, no averaging across outcome pools.
  metaui_model("Source-reference: REML / Hartung-Knapp (rounded inputs)",
    fit = {
      if (anyDuplicated(df$metaUI__study_id)) stop("Source-reference requires one effect per independent study.")
      metaUI_univariate(
        df$metaUI__effect_size,
        df$metaUI__se,
        method = "REML"
      )
    },
    extract = "rma",
    interval_type = "Confidence interval",
    description = "The source's reference analysis: one effect per study, REML with Hartung-Knapp intervals, on the rounded inputs.")
)
