test_that("metaui_model() captures fit code unevaluated, with symbols, braces and injected values", {
  rho <- .3
  m <- metaui_model("CHE", extract = "rma",
    fit = metafor::rma.mv(metaUI__effect_size, V = metaUI_che_vcov(df), random = ~ 1 | metaUI__study_id,
      data = df, rho = correlation_dependent, other = !!rho))
  expect_s3_class(m, "metaui_models")
  expect_identical(nrow(m), 1L)
  # Shared settings stay symbols, resolved when the app fits the model; !! inserts a value.
  expect_match(m$code, "rho = correlation_dependent", fixed = TRUE)
  expect_match(m$code, "other = 0.3", fixed = TRUE)
  expect_false(grepl("rho\\b", gsub("rho = ", "", m$code)))
  # Without the author's source text, code is stored in canonical form.
  block <- eval(parse(text = 'metaui_model("Block", fit = {\n  agg <- helper(df)  # a comment\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}, extract = "rma")',
    keep.source = FALSE))
  expect_identical(block$code, "{\n  agg <- helper(df)\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}")
  # The canonical text is a fixed point: parsing and formatting it again gives the same text.
  for (code in c(m$code, block$code, metaui_default_models()$code))
    expect_identical(metaUI:::metaUI_format_code(str2lang(code)), code)
})

test_that("comments in fit code survive when R kept the author's source", {
  script <- tempfile(fileext = ".R"); on.exit(unlink(script))
  rho <- .3
  writeLines(c(
    "models <- dplyr::bind_rows(",
    "  metaui_model(\"Block\",",
    "    fit = {",
    "      agg <- helper(df)  # study composites",
    "      metafor::rma(yi = yi, vi = vi, data = agg)",
    "    },",
    "    extract = \"rma\"),",
    "  metaui_model(\"Call\", fit = metafor::rma(yi = metaUI__effect_size, # effects",
    "      vi = metaUI__variance, data = df), extract = \"rma\"),",
    "  metaui_model(\"Injected\", fit = f(df, rho = !!rho), # not kept: !! changes the code",
    "    extract = \"rma\"))"), script)
  env <- new.env(); env$metaui_model <- metaui_model; env$rho <- rho
  sys.source(script, env, keep.source = TRUE)
  expect_identical(env$models$code[1:2], c(
    "{\n  agg <- helper(df)  # study composites\n  metafor::rma(yi = yi, vi = vi, data = agg)\n}",
    "metafor::rma(yi = metaUI__effect_size, # effects\n    vi = metaUI__variance, data = df)"))
  expect_identical(env$models$code[3], "f(df, rho = 0.3)")
  # models.R keeps them, and sourcing it again gives the same rows and the same text.
  text <- metaUI:::metaUI_models_code(env$models)
  writeLines(text, script)
  again <- new.env(); again$metaui_model <- metaui_model
  sys.source(script, again, keep.source = TRUE)
  expect_identical(again$models_to_run, env$models)
  expect_identical(metaUI:::metaUI_models_code(again$models_to_run), text)
  # The app reads models.R without the source: the same models, without comments.
  plain <- new.env(); plain$metaui_model <- metaui_model
  sys.source(script, plain, keep.source = FALSE)
  expect_identical(lapply(plain$models_to_run$code, str2lang), lapply(env$models$code, str2lang))
})

test_that("extraction presets expand to the default expressions and accept overrides", {
  rma <- metaui_model("a", fit = f(df), extract = "rma")
  expect_identical(unlist(rma[c("es", "LCL", "UCL", "k", "LCL90", "UCL90")], use.names = FALSE),
    c("mod$b", "mod$ci.lb", "mod$ci.ub", "mod$k", "predict(mod, level = 90)$ci.lb", "predict(mod, level = 90)$ci.ub"))
  robu <- metaui_model("b", fit = f(df), extract = "robu")
  expect_identical(robu$k, "sum(mod$k)")
  expect_identical(robu$LCL90, "mod$reg_table$b.r - qt(0.95, mod$reg_table$dfs) * mod$reg_table$SE")
  tf <- metaui_model("c", fit = f(df), extract = "rma", k = mod$k - mod$k0)
  expect_identical(tf$k, "mod$k - mod$k0")
  expect_identical(tf$es, "mod$b")
  # An explicit missing 90% interval keeps its meaning: the row is not assessed for equivalence.
  none <- metaui_model("d", fit = f(df), extract = "rma", LCL90 = NA, UCL90 = NA)
  expect_true(is.na(none$LCL90) && is.na(none$UCL90))
  # Without a preset, nothing is filled in by class: no 90% interval unless given.
  explicit <- metaui_model("e", fit = f(df), es = mod$est, LCL = NA, UCL = NA_real_, k = mod$k)
  expect_true(all(is.na(unlist(explicit[c("LCL", "UCL", "LCL90", "UCL90")]))))
})

test_that("metaui_model() rejects strings, incomplete fields and unknown presets", {
  expect_error(metaui_model("a", fit = "metaUI_multilevel_fit(df)", extract = "rma"), "not a string")
  expect_error(metaui_model("a", fit = f(df), extract = "rma", k = "mod$k"), "k must be R code, not a string")
  expect_error(metaui_model("a", fit = f(df), es = mod$b), "Give LCL, UCL, k")
  expect_error(metaui_model("a", fit = f(df), extract = "lm"), "extract must be")
  expect_error(metaui_model("a", fit = f(df), extract = "rma", LCL90 = NA), "both of its limits")
  expect_error(metaui_model("a", fit = f(df), es = mod$b, LCL = 1, UCL = 2, k = 3, UCL90 = 4), "LCL90 and UCL90 together")
  expect_error(metaui_model("a", extract = "rma"), "fit is missing")
  expect_error(metaui_model("", fit = f(df), extract = "rma"), "name must be")
  expect_error(metaui_model("a", fit = f(df), extract = "rma", aggregated = NA), "aggregated")
  expect_error(metaui_model("a", fit = f(df), extract = "rma", interval_type = ""), "interval_type")
  expect_error(metaui_model("a", fit = f(!!function(x) x), extract = "rma"), "cannot be written back")
})

test_that("default models keep their roles, extraction and order", {
  m <- metaui_default_models()
  expect_identical(m$name, c("Random-Effects Multilevel Model", "Robust Variance Estimation", "Trim-and-fill", "P-uniform star",
    "Hedges-Vevea Selection Model", "Precision Effect Test", "Precision Effect Estimate using Standard Error"))
  roles <- vapply(seq_len(nrow(m)), function(i) metaUI:::metaUI_model_role(m[i, ], NA_character_), character(1))
  expect_identical(roles, m$name)
  one <- metaui_default_models(one_effect_per_study = TRUE)
  expect_identical(one$code[1], metaUI:::metaUI_code_random)
  expect_identical(one$name[-1], m$name[-(1:2)])
  expect_identical(m$code[1:2], c(metaUI:::metaUI_code_multilevel, metaUI:::metaUI_code_rve))
  # Rows still filter and combine as tables, keeping the class that generate_shiny() requires.
  expect_s3_class(dplyr::bind_rows(m[1, ], dplyr::filter(m, aggregated)), "metaui_models")
})

test_that("generated models.R writes every field out and round-trips to the same table", {
  m <- dplyr::bind_rows(metaui_default_models(),
    metaui_model("Trimmed", fit = { x <- 1; f(df, x) }, extract = "rma", k = mod$k - mod$k0, LCL90 = NA, UCL90 = NA,
      interval_type = "95% CI", description = "Text."),
    metaui_default_models(one_effect_per_study = TRUE)[1, ],
    metaUI:::metaUI_bayesian_spec(list(tau_scale = .25, max_studies = 50)))
  text <- metaUI:::metaUI_models_code(m)
  expect_match(text, "es = mod$b, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k - mod$k0,\n    interval_type", fixed = TRUE)
  expect_match(text, "fit = metaUI_bayesian_fit(df, tau_scale = 0.25, max_studies = 50)", fixed = TRUE)
  expect_false(grepl("extract", text, fixed = TRUE))  # presets are written out
  env <- new.env(); env$metaui_model <- metaui_model
  eval(parse(text = text), env)
  expect_identical(env$models_to_run, m)
  # Quotes and backslashes in names, labels and code survive the round trip.
  x <- metaui_model("m \"quoted\" \\ name", fit = if (grepl("^\\s*$", x) && 'a' != "b") stop("blank") else fit(df),
    extract = "rma", interval_type = "95% \"CI\"", description = "A \\ backslash")
  eval(parse(text = metaUI:::metaUI_models_code(x)), env)
  expect_identical(env$models_to_run, x)
})

test_that("generate_shiny() accepts only metaui_model() rows and app-ready model files", {
  d <- prepared()
  table <- tibble::tibble(name = "Old", aggregated = FALSE, code = "metaUI_multilevel_fit(df)", es = "mod$b",
    LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k")
  expect_error(generate_shiny(d, "Old", models = table, launch_app = FALSE), "must be built with metaui_model")
  twice <- dplyr::bind_rows(metaui_default_models()[1, ], metaui_default_models()[1, ])
  expect_error(generate_shiny(d, "Twice", models = twice, launch_app = FALSE), "names must be unique")
  file <- tempfile(fileext = ".R"); on.exit(unlink(file))
  writeLines("models_to_run <- metaUI::metaui_default_models()", file)
  expect_error(generate_shiny(d, "Prefixed", models = file, launch_app = FALSE), "metaUI::.*without metaUI")
  writeLines("models_to_run <- dplyr::bind_rows(metaui_default_models())", file)
  expect_error(generate_shiny(d, "Defaults", models = file, launch_app = FALSE), "metaui_default_models")
  # A file without models_to_run is refused, even when the session holds a stale one.
  writeLines("# deliberately no models_to_run", file)
  previous <- get0("models_to_run", envir = globalenv(), inherits = FALSE)
  on.exit(if (is.null(previous)) rm("models_to_run", envir = globalenv()) else assign("models_to_run", previous, envir = globalenv()), add = TRUE)
  assign("models_to_run", metaui_default_models(), envir = globalenv())
  expect_error(generate_shiny(d, "Stale", models = file, launch_app = FALSE), "does not create")
  # The plain random-effects model cannot take several effects per study.
  expect_error(generate_shiny(d, "Nested", models = metaui_default_models(one_effect_per_study = TRUE), launch_app = FALSE), "treats effects as independent")
})

test_that("an app built from metaui_model() rows rebuilds from its own models.R with helpers", {
  skip_on_cran() # builds an app; CI runs it
  skip_without_app_packages()
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE))
  d <- prepared(transform(fixture(), region = rep(c("West", "East"), each = 8)), filters = c(Region = "region"))
  models <- dplyr::bind_rows(
    metaui_model("CHE + CR2", extract = "rma",
      fit = metafor::robust(metafor::rma.mv(yi = metaUI__effect_size,
        V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id, obs = metaUI__effect_id,
          rho = correlation_dependent, data = df),
        random = ~ 1 | metaUI__study_id / metaUI__effect_id, test = "t", dfs = "contain", data = df, method = "ML"),
        cluster = df$metaUI__study_id, clubSandwich = TRUE),
      interval_type = "95% CI (CR2 cluster-robust)"),
    dplyr::filter(metaui_default_models(), name %in% c("Random-Effects Multilevel Model", "Trim-and-fill")))
  suppressMessages(generate_shiny(d, "Constructor", models = models, primary_model = "CHE + CR2",
    options = list(correlation_dependent = .5), save_to_folder = root, launch_app = FALSE))
  expect_identical(jsonlite::read_json(file.path(root, "validation.json"))$primary_model, "CHE + CR2")
  text <- readLines(file.path(root, "models.R"))
  expect_true(any(grepl("UCL = mod$ci.ub, k = mod$k - mod$k0", text, fixed = TRUE)))
  expect_true(any(grepl("rho = correlation_dependent", text, fixed = TRUE)))
  wd <- getwd(); on.exit(setwd(wd), add = TRUE); setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  expect_identical(env$models_to_run, models)
  expect_identical(env$correlation_dependent, .5)
  # Default rows keep the default interval label and caching rules; the custom row has its own label.
  table <- env$metaUI_fit_models(env$metaUI__df, env$models_to_run, env$correlation_dependent, "unweighted")$table
  expect_identical(table$status, rep("ok", 3))
  expect_identical(table$interval_type, c("95% CI (CR2 cluster-robust)", rep("Confidence interval (coverage model-dependent)", 2)))
  expect_true(any(grepl('known_interval_models <- c("Random-Effects Multilevel Model", "Trim-and-fill")',
    readLines("server.R"), fixed = TRUE)))
  # The primary CHE + CR2 model stays a direct rma.mv call that the moderator analysis extends.
  expect_false(is.null(env$metaUI_moderator_code(env$models_to_run$code[1], ~ metaUI__filter_Region)))
  # The Summary headline gives the primary model's estimate with its own interval label; the table lists it first.
  shiny::testServer(env$server, {
    do.call(session$setInputs, default_inputs(env))
    session$setInputs(go = 1)
    primary <- estimatesfiltered()[estimatesfiltered()$Model == "CHE + CR2", ]
    headline <- as.character(output$primary_estimate$html)
    expect_match(headline, metaUI:::metaUI_minus(formatC(primary$es, format = "f", digits = 2)), fixed = TRUE)
    expect_match(headline, "95%\u00a0CI\u00a0(CR2\u00a0cluster-robust)\u00a0[", fixed = TRUE)
    expect_match(output$effectestimate, '<tbody><tr class="metaui-primary-row"><td>CHE + CR2', fixed = TRUE)
    # The moderator analysis extends the primary (ML) model, not the default REML one.
    session$setInputs(moderator = "metaUI__filter_Region")
    extended <- function(method) metafor::rma.mv(metaUI__effect_size, V = metafor::vcalc(metaUI__variance, cluster = metaUI__study_id,
      obs = metaUI__effect_id, rho = .5, data = d), mods = ~ metaUI__filter_Region, random = ~ 1 | metaUI__study_id/metaUI__effect_id,
      data = d, test = "t", dfs = "contain", method = method)
    ml <- extended("ML"); reml <- extended("REML")
    expect_equal(moderator_fit()$levels, c("East", "West"))
    expect_equal(moderator_fit()$b, c(ml$b[1], sum(ml$b)), tolerance = 1e-6)
    expect_gt(abs(sum(ml$b) - sum(reml$b)), 1e-4)
  })
  setwd(wd)
  # A helper and a variable above models_to_run survive a rebuild; the app's own setup does not overwrite them.
  edited <- c("p <- 42", "my_fit <- function(df) metafor::rma(df$metaUI__effect_size, df$metaUI__variance)",
    sub("^models_to_run <- dplyr::bind_rows\\($",
      "models_to_run <- dplyr::bind_rows(metaui_model(\"Helper\", fit = my_fit(df), extract = \"rma\", interval_type = \"95% CI\"),", text))
  writeLines(edited, file.path(root, "models.R"))
  suppressMessages(generate_shiny(d, "Constructor", models = file.path(root, "models.R"), save_to_folder = root, launch_app = FALSE))
  setwd(root)
  env <- new.env(parent = globalenv()); sys.source("global.R", env)
  expect_identical(env$models_to_run$name[1], "Helper")
  expect_identical(env$p, 42)
  expect_identical(env$metaUI_fit_models(env$metaUI__df, env$models_to_run[1, ])$table$status, "ok")
})
