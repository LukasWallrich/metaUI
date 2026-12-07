test_that("metaui_model() captures code, expands presets and rejects bad definitions", {
  rho <- .3
  m <- metaui_model("CHE", extract = "rma",
    fit = metafor::rma.mv(metaUI__effect_size, V = metaUI_che_vcov(df), random = ~ 1 | metaUI__study_id, data = df, rho = correlation_dependent, other = !!rho))
  expect_s3_class(m, "metaui_models")
  expect_true(grepl("rho = correlation_dependent", m$code, fixed = TRUE) && grepl("other = 0.3", m$code, fixed = TRUE))
  block <- eval(parse(text = 'metaui_model("Block", fit = {\n  agg <- helper(df)  # a comment\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}, extract = "rma")', keep.source = FALSE))
  expect_identical(c(block$code, metaUI:::metaUI_format_code(str2lang(m$code))),
    c("{\n  agg <- helper(df)\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}", m$code))
  rma <- metaui_model("a", fit = f(df), extract = "rma")
  expect_identical(unlist(rma[c("es", "LCL", "UCL", "k", "LCL90", "UCL90")], use.names = FALSE),
    c("mod$b", "mod$ci.lb", "mod$ci.ub", "mod$k", "predict(mod, level = 90)$ci.lb", "predict(mod, level = 90)$ci.ub"))
  expect_identical(c(metaui_model("b", fit = f(df), extract = "robu")$k, metaui_model("c", fit = f(df), extract = "rma", k = mod$k - mod$k0)$k), c("sum(mod$k)", "mod$k - mod$k0"))
  expect_true(all(is.na(unlist(metaui_model("d", fit = f(df), extract = "rma", LCL90 = NA, UCL90 = NA)[c("LCL90", "UCL90")]))))
  expect_true(all(is.na(unlist(metaui_model("e", fit = f(df), es = mod$est, LCL = NA, UCL = NA_real_, k = mod$k)[c("LCL", "UCL", "LCL90", "UCL90")]))))
  defs <- metaui_default_models()
  expect_s3_class(dplyr::bind_rows(defs[1, ], dplyr::filter(defs, aggregated)), "metaui_models")
  expect_identical(metaui_default_models(one_effect_per_study = TRUE)$code[1], metaUI:::metaUI_code_random)
  expect_error(metaui_model("a", fit = "metaUI_multilevel_fit(df)", extract = "rma"), "not a string")
  expect_error(metaui_model("a", fit = f(df), es = mod$b), "Give LCL, UCL, k")
  expect_error(metaui_model("a", fit = f(df), extract = "lm"), "extract must be")
  expect_error(metaui_model("a", fit = f(df), extract = "rma", LCL90 = NA), "both of its limits")
  expect_error(metaui_model("a", fit = f(!!function(x) x), extract = "rma"), "cannot be written back")
})

test_that("metaUI_models_code() round-trips models.R with comments, presets and escaping preserved", {
  script <- tempfile(fileext = ".R"); on.exit(unlink(script)); rho <- .3
  writeLines(c("models <- dplyr::bind_rows(",
    "  metaui_model(\"Block\", fit = {", "    agg <- helper(df)  # study composites", "    metafor::rma(yi = yi, vi = vi, data = agg)", "  }, extract = \"rma\"),",
    "  metaui_model(\"Call\", fit = metafor::rma(yi = metaUI__effect_size, # effects", "      vi = metaUI__variance, data = df), extract = \"rma\"),",
    "  metaui_model(\"Injected\", fit = f(df, rho = !!rho), # dropped on !!", "    extract = \"rma\"))"), script)
  env <- new.env(); env$metaui_model <- metaui_model; env$rho <- rho; sys.source(script, env, keep.source = TRUE)
  expect_identical(env$models$code, c(
    "{\n  agg <- helper(df)  # study composites\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}",
    "metafor::rma(yi = metaUI__effect_size, # effects\n    vi = metaUI__variance, data = df)", "f(df, rho = 0.3)"))
  text <- metaUI:::metaUI_models_code(env$models); writeLines(text, script)
  again <- new.env(); again$metaui_model <- metaui_model; sys.source(script, again, keep.source = TRUE)
  expect_identical(again$models_to_run, env$models)
  expect_identical(metaUI:::metaUI_models_code(again$models_to_run), text)
  plain <- new.env(); plain$metaui_model <- metaui_model; sys.source(script, plain, keep.source = FALSE)
  expect_identical(lapply(plain$models_to_run$code, str2lang), lapply(env$models$code, str2lang))
  full <- dplyr::bind_rows(metaui_default_models(),
    metaui_model("m \"quoted\" \\ name", fit = if (grepl("^\\s*$", x) && 'a' != "b") stop("blank") else fit(df),
      extract = "rma", k = mod$k - mod$k0, LCL90 = NA, UCL90 = NA, interval_type = "95% \"CI\"", description = "A \\ backslash"),
    metaUI:::metaUI_bayesian_spec(list(tau_scale = .25, max_studies = 50)))
  full_text <- metaUI:::metaUI_models_code(full)
  expect_true(!grepl("extract", full_text, fixed = TRUE) && grepl("fit = metaUI_bayesian_fit(df, tau_scale = 0.25, max_studies = 50)", full_text, fixed = TRUE))
  eval(parse(text = full_text), plain); expect_identical(plain$models_to_run, full)
})

test_that("generate_shiny() accepts only metaui_model() rows, app-ready files and compatible data", {
  d <- prepared()
  tbl <- tibble::tibble(name = "Old", aggregated = FALSE, code = "metaUI_multilevel_fit(df)", es = "mod$b", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k")
  expect_error(generate_shiny(d, "Old", models = tbl, launch_app = FALSE), "must be built with metaui_model")
  expect_error(generate_shiny(d, "Twice", models = dplyr::bind_rows(metaui_default_models()[1, ], metaui_default_models()[1, ]), launch_app = FALSE), "names must be unique")
  file <- tempfile(fileext = ".R"); on.exit(unlink(file))
  writeLines("models_to_run <- metaUI::metaui_default_models()", file)
  expect_error(generate_shiny(d, "Prefixed", models = file, launch_app = FALSE), "metaUI::.*without metaUI")
  writeLines("models_to_run <- dplyr::bind_rows(metaui_default_models())", file)
  expect_error(generate_shiny(d, "Defaults", models = file, launch_app = FALSE), "metaui_default_models")
  writeLines("# deliberately no models_to_run", file)
  had_prev <- exists("models_to_run", envir = globalenv(), inherits = FALSE)
  prev <- if (had_prev) get("models_to_run", envir = globalenv(), inherits = FALSE)
  on.exit(if (had_prev) assign("models_to_run", prev, envir = globalenv()) else if (exists("models_to_run", envir = globalenv(), inherits = FALSE)) rm("models_to_run", envir = globalenv()), add = TRUE)
  assign("models_to_run", metaui_default_models(), envir = globalenv())
  expect_error(generate_shiny(d, "Stale", models = file, launch_app = FALSE), "does not create")
  expect_error(generate_shiny(d, "Nested", models = metaui_default_models(one_effect_per_study = TRUE), launch_app = FALSE), "treats effects as independent")
})

test_that("custom models run through the server with primary headline, moderator and models.R rebuild", {
  skip_on_cran(); skip_without_app_packages()
  fixture_env <- new.env(); sys.source(test_path("fixtures", "webr-hybrid-chain.R"), fixture_env)
  hybrid <- fixture_env$webr_hybrid_chain; environment(hybrid) <- asNamespace("shiny")
  local_mocked_bindings(hybrid_chain = hybrid, .package = "shiny")
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  d <- prepared(transform(fixture(), region = factor(rep(c("West", "East"), each = 8))), filters = c(Region = "region"))
  models <- dplyr::bind_rows(
    metaui_model("CHE + CR2", extract = "rma",
      fit = metafor::robust(metafor::rma.mv(yi = metaUI__effect_size,
        V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id, rho = correlation_dependent, data = df),
        random = ~ 1 | metaUI__study_id / metaUI__effect_id, test = "t", dfs = "contain", data = df, method = "ML"),
        cluster = df$metaUI__study_id, clubSandwich = TRUE),
      interval_type = "95% CI (CR2 cluster-robust)"),
    dplyr::filter(metaui_default_models(), name %in% c("Random-Effects Multilevel Model", "Trim-and-fill")))
  suppressMessages(generate_shiny(d, "Constructor", models = models, primary_model = "CHE + CR2",
    options = list(correlation_dependent = .5, opening_results = FALSE), save_to_folder = root, launch_app = FALSE))
  expect_identical(jsonlite::read_json(file.path(root, "validation.json"))$primary_model, "CHE + CR2")
  text <- readLines(file.path(root, "models.R"))
  expect_true(any(grepl("rho = correlation_dependent", text, fixed = TRUE)))
  env <- local_app(root)
  expect_identical(list(env$models_to_run, env$correlation_dependent), list(models, .5))
  shiny::testServer(env$server, {
    expect_error(output$effectestimate, class = "shiny.silent.error")
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    tbl <- estimatesfiltered()
    expect_identical(tbl$status, rep("ok", 3))
    expect_identical(tbl$interval_type, c("95% CI (CR2 cluster-robust)", rep("Confidence interval (coverage model-dependent)", 2)))
    headline <- as.character(output$primary_estimate$html)
    expect_match(headline, metaUI:::metaUI_minus(formatC(tbl$es[1], format = "f", digits = 2)), fixed = TRUE)
    expect_match(headline, '95% CI (CR2 cluster-robust) <span class="metaui-ci-nowrap">[', fixed = TRUE)
    expect_match(output$effectestimate, '<tbody><tr class="metaui-primary-row"><td>CHE + CR2', fixed = TRUE)
    # Moderator analysis extends the primary (ML) model, not the default REML one.
    session$setInputs(moderator = "metaUI__filter_Region")
    ext <- function(method) metafor::rma.mv(metaUI__effect_size, V = metafor::vcalc(metaUI__variance, cluster = metaUI__study_id,
      obs = metaUI__effect_id, rho = .5, data = d), mods = ~ metaUI__filter_Region, random = ~ 1 | metaUI__study_id/metaUI__effect_id,
      data = d, test = "t", dfs = "contain", method = method)
    ml <- ext("ML"); reml <- ext("REML")
    expect_equal(moderator_fit()$levels, c("East", "West"))
    expect_equal(moderator_fit()$b, c(ml$b[1], sum(ml$b)), tolerance = 1e-6)
    expect_gt(abs(sum(ml$b) - sum(reml$b)), 1e-4)
    # Study D alone (2 effects, 1 study): multilevel succeeds, primary CHE + CR2 fails and is never substituted.
    session$setInputs(outliers_z_scores = d$metaUI__es_z[7] + c(-.01, .01), go = 2)
    expect_identical(estimatesfiltered()$status[1:2], c("failed", "ok"))
    gap <- as.character(output$primary_estimate$html)
    expect_true(grepl("Not estimated for this selection: ", gap, fixed = TRUE) &&
      grepl("does not substitute another model", gap, fixed = TRUE) && !grepl("CI\u00a0[", gap, fixed = TRUE))
    session$setInputs(outliers_z_scores = c(9, 10), go = 3)
    expect_error(output$effectestimate, class = "shiny.silent.error")
    expect_match(as.character(output$primary_estimate$html), "No effects match this selection", fixed = TRUE)
  })
  # Author files and helpers added to models.R survive an in-place rebuild.
  writeLines("# hand edit", file.path(root, "author.R"))
  edited <- c("p <- 42", "my_fit <- function(df) metafor::rma(df$metaUI__effect_size, df$metaUI__variance)",
    sub("^models_to_run <- dplyr::bind_rows\\($",
      "models_to_run <- dplyr::bind_rows(metaui_model(\"Helper\", fit = my_fit(df), extract = \"rma\", interval_type = \"95% CI\"),", text))
  writeLines(edited, file.path(root, "models.R"))
  suppressMessages(generate_shiny(d, "Constructor", models = file.path(root, "models.R"), save_to_folder = root,
    launch_app = FALSE, options = list(opening_results = FALSE)))
  expect_identical(readLines(file.path(root, "author.R")), "# hand edit")
  env2 <- local_app(root)
  expect_identical(list(env2$models_to_run$name[1], env2$p, env2$metaUI_fit_models(env2$metaUI__df, env2$models_to_run[1, ])$table$status), list("Helper", 42, "ok"))
})
