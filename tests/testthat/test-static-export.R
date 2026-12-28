# Static (shinylive) export. The full export downloads ~100 MB, so it runs only with METAUI_TEST_SHINYLIVE=1.

test_that("export_static() writes a static site with the bridge and notices", {
  skip_on_cran()
  skip_if(Sys.getenv("METAUI_TEST_SHINYLIVE") != "1", "Set METAUI_TEST_SHINYLIVE=1 to run the shinylive export")
  skip_if_not_installed("shinylive")
  skip_without_app_packages()
  app <- tempfile(); site <- tempfile(); one_step <- tempfile(); editable <- tempfile()
  on.exit(unlink(c(app, site, one_step, editable), recursive = TRUE), add = TRUE)
  generate_shiny(prepared(), "Static export fixture", save_to_folder = app, launch_app = FALSE,
    study_info = data.frame(study = LETTERS[1:8], title = paste("Paper", 1:8)))
  before <- tools::md5sum(file.path(app, c("www/metaui.js", "ui.R")))
  out <- export_static(app, site, subdir = "fixture")
  expect_true(all(file.exists(file.path(out, c("index.html", "app.json", "STATIC-NOTICE.md", "bundled-packages.csv", "metaui-preview/index.html")))))
  expect_true(file.exists(file.path(site, "shinylive-sw.js")) && identical(tools::md5sum(file.path(app, c("www/metaui.js", "ui.R"))), before))
  files <- jsonlite::read_json(file.path(out, "app.json"))
  expect_match(Filter(function(f) f$name == "www/metaui.js", files)[[1]]$content, "Static hosting (shinylive)", fixed = TRUE)
  # webR starts from the study details formatted at build, not from the native opening results.
  expect_true("study_details.rds" %in% vapply(files, `[[`, "", "name") && !"opening_results.rds" %in% vapply(files, `[[`, "", "name"))
  expect_false("deploy_packages.R" %in% vapply(files, `[[`, "", "name"))
  expect_true(all(c("metafor", "shiny", "bslib") %in% utils::read.csv(file.path(out, "bundled-packages.csv"))$package))
  expect_silent(parse(text = Filter(function(f) f$name == "ui.R", files)[[1]]$content))
  expect_error(export_static(app, site, subdir = "fixture"), "Destination exists")
  result <- generate_shiny(prepared(), "One-step static fixture", save_to_folder = editable, static_folder = one_step)
  expect_true(identical(result, normalizePath(one_step)) && all(file.exists(file.path(result, c("app.json", "index.html", "metaui-preview/provenance.json")))))
})

test_that("export_static(), generate_shiny() and build_app() enforce destination safety before writing", {
  root <- tempfile(); dir.create(root); on.exit(unlink(root, recursive = TRUE))
  app <- file.path(root, "app")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(generate_shiny(NULL, "Static", save_to_folder = app, static_folder = file.path(root, "site")), "requires the shinylive package")
  local_mocked_bindings(requireNamespace = function(...) TRUE, .package = "base")
  for (site in c(app, file.path(app, "site"), root))
    expect_error(generate_shiny(NULL, "Static", save_to_folder = app, static_folder = site), "separate from save_to_folder")
  expect_error(generate_shiny(NULL, "Static", static_folder = ""), "nonempty scalar string")
  local_mocked_bindings(fetch_study_metadata = function(...) stop("lookup ran"), .package = "metaUI")
  expect_error(build_app(list(schema_version = 2, data = "missing.csv", output = app, dataset_name = "Early",
    static_folder = file.path(app, "site"), study_info = list(cache = file.path(root, "cache.csv")))), "separate from save_to_folder")
  expect_length(list.files(root), 0)
  skip_if_not_installed("shinylive")
  dir.create(file.path(app, "www"), recursive = TRUE)
  for (f in c("global.R", "ui.R", "server.R", "www/metaui.js")) writeLines("", file.path(app, f))
  site <- file.path(root, "site")
  expect_error(export_static(tempdir(), tempfile()), "created by generate_shiny")
  for (dest in list(app, file.path(app, "site"), root)) expect_error(export_static(app, dest, overwrite = TRUE), "separate from app_dir")
  dir.create(site); writeLines("keep", file.path(site, "keep.txt"))
  for (subdir in c("../outside", ".", "/absolute")) expect_error(export_static(app, site, subdir = subdir, overwrite = TRUE), "strictly inside dest_dir")
  local_mocked_bindings(export = function(...) stop("simulated download failure"), .package = "shinylive")
  expect_error(export_static(app, site, overwrite = TRUE, precompute = FALSE), "empty or previous-export folder")
  writeLines("", file.path(site, "shinylive-sw.js"))
  expect_error(export_static(app, site, overwrite = TRUE, precompute = FALSE), "simulated download failure")
  expect_true(identical(readLines(file.path(site, "keep.txt")), "keep") && file.exists(file.path(app, "global.R")))
})

test_that("a package missing from the local library is named when shinylive's export stops", {
  skip_if_not_installed("shinylive")
  local_mocked_bindings(export = function(...) utils::packageDescription("metaUInotinstalled")$Repository, .package = "shinylive")
  expect_error(suppressWarnings(static_shinylive_export("app", "site", "")), 'install.packages("metaUInotinstalled")', fixed = TRUE)
  # Other failures keep their own message.
  local_mocked_bindings(export = function(...) stop("simulated download failure"), .package = "shinylive")
  expect_error(static_shinylive_export("app", "site", ""), "simulated download failure")
})

test_that("the static bundle leaves out the native comparison table, so webR fits it", {
  skip_on_cran()
  skip_if_not_installed("shinylive")
  skip_without_app_packages()
  x <- fixture(); x$alt <- x$yi * .9
  d <- prepared(x, alternatives = list(Corrected = list(es_field = "alt", variance = "vi", es_type = "SMD", justification = "x")))
  app <- build_fixture_app(d, "Static comparison")
  expect_s3_class(readRDS(file.path(app, "opening_results.rds"))$comparison$table, "data.frame")
  bundle <- tempfile("metaui-bundle-"); on.exit(unlink(c(bundle, file.path(tempdir(), "site-cmp")), recursive = TRUE), add = TRUE)
  # Stops at the shinylive step with a copy of the folder it would bundle.
  local_mocked_bindings(export = function(appdir, ...) { dir.create(bundle); file.copy(list.files(appdir, full.names = TRUE), bundle, recursive = TRUE); stop("bundled") }, .package = "shinylive")
  expect_error(export_static(app, file.path(tempdir(), "site-cmp")), "bundled")
  expect_false(file.exists(file.path(bundle, "opening_results.rds")))
  env <- local_app(bundle)
  shiny::testServer(env$server, {
    expect_length(comparison_store$entries, 0L)
    do.call(session$setInputs, default_inputs(env)); session$setInputs(go = 1)
    table <- computations_comparison()
    corrected <- table[table$computation == "Corrected", , drop = FALSE]
    expect_identical(corrected$Model, comparison_models$name)
    expect_identical(corrected$status, c("ok", "ok"))
    expect_identical(corrected$cache_hit, c(FALSE, FALSE))
  })
})

test_that("copyleft packages get exact-version source links", {
  bundled <- data.frame(package = c("gpl", "lgpl", "mit", "httpuv"), version = c(rep("1.2.3", 3), "1.6.6.9000"),
    license = c("GPL (>= 2)", "LGPL-2.1", "MIT", "GPL (>= 2)"))
  plan <- metaUI:::static_source_plan(bundled, "9.8.7", "6.5.4")
  expect_equal(vapply(plan, `[[`, "", "package"), c("gpl", "lgpl", "httpuv", "R", "webR"))
  expect_equal(plan[[1]]$urls, c("https://cloud.r-project.org/src/contrib/gpl_1.2.3.tar.gz", "https://cloud.r-project.org/src/contrib/Archive/gpl/gpl_1.2.3.tar.gz"))
  expect_equal(plan[[3]]$urls, "https://github.com/r-wasm/httpuv/archive/5558cf7aa7dbc840ce2e2c52ed9e473075f002a3.tar.gz")
  expect_equal(plan[[4]]$urls, "https://cloud.r-project.org/src/base/R-9/R-9.8.7.tar.gz")
  expect_equal(plan[[5]]$urls, "https://github.com/r-wasm/webr/archive/refs/tags/v6.5.4.tar.gz")
})

test_that("the static runtime starts, recovers and downloads without a browser", {
  node <- Sys.which("node"); skip_if(!nzchar(node), "Node.js is needed for browser-free JavaScript checks")
  for (script in c("static-startup.cjs", "static-download.cjs")) {
    result <- system2(node, c(shQuote(test_path("fixtures", script)), shQuote(system.file("template_code", package = "metaUI"))), stdout = TRUE, stderr = TRUE)
    expect_null(attr(result, "status"), info = paste(script, paste(result, collapse = "\n")))
  }
})

test_that("static_rewrite_about() rewrites new and legacy About package blocks", {
  bundled <- data.frame(package = c("shiny", "metafor"), version = c("1.9.0", "4.6-0"), stringsAsFactors = FALSE)
  about_new <- as.character(metaUI:::create_about("Test", contact = "a@b.com"))
  expect_no_match(about_new, "<h4>R packages used</h4>", fixed = TRUE)
  expect_no_match(about_new, "suggestions or bug reports", fixed = TRUE)
  rewritten_new <- metaUI:::static_rewrite_about(about_new, bundled, "4.4.0")
  expect_match(rewritten_new, "Packages in the bundled webR runtime \\(shared exports may include packages used only by other apps\\)\\.")
  expect_match(rewritten_new, "<tr><td>R</td><td>4.4.0</td></tr>", fixed = TRUE)
  legacy <- sub("<div class='metaui-packages'>", "<h4>R packages used</h4><div class='metaui-packages'>", about_new, fixed = TRUE)
  rewritten_legacy <- metaUI:::static_rewrite_about(legacy, bundled, "4.4.0")
  expect_identical(rewritten_legacy, rewritten_new)
})

test_that("static optimization helpers round-trip VFS images, strip docs, and patch shinylive idempotently", {
  root <- tempfile("metaui-opt-"); dir.create(root, recursive = TRUE); on.exit(unlink(root, recursive = TRUE))
  # 1. VFS image write/read produces standard RFC 1952 gzip header (1f 8b) and exact byte round-trip.
  prefix <- file.path(root, "img")
  files <- list("/pkg/DESCRIPTION" = charToRaw("Package: pkg\nVersion: 1.0\nLicense: MIT\n"), "/pkg/empty" = raw(0))
  metaUI:::static_write_vfs_image(files, prefix)
  expect_identical(readBin(paste0(prefix, ".data.gz"), "raw", 2L), as.raw(c(0x1f, 0x8b)))
  expect_identical(metaUI:::static_read_vfs_image(prefix), files)

  # 2. Startup package detection ignores string literals and if (FALSE) blocks.
  stg <- file.path(root, "staging"); dir.create(stg)
  writeLines(c('about <- "metafor::rma.mv"', 'shinyjs::useShinyjs()', 'metaUI_theme("yeti")'), file.path(stg, "ui.R"))
  writeLines('models_to_run <- metaui_model("M", fit = metaUI_multilevel_fit(df))', file.path(stg, "models.R"))
  writeLines(c('if (FALSE) { requireNamespace("ggplot2") }', 'metaUI_zip <- function(f, p) zip::zipr(f, p)'), file.path(stg, "global.R"))
  dir.create(file.path(stg, "www"), recursive = TRUE)
  writeLines("/* css */", file.path(stg, "www", "metaui-theme-yeti.css"))
  detected <- metaUI:::static_detect_startup_pkgs(stg, c("shinyjs", "shinythemes", "metafor", "ggplot2", "zip"))
  expect_identical(detected, "shinyjs")

  # 3. SW loader patch is idempotent and waits for controllerchange.
  sl <- file.path(root, "shinylive"); dir.create(sl)
  sw_js <- paste(
    'if ("serviceWorker" in navigator) {',
    '  navigator.serviceWorker.ready.then(() => {',
    '    if (!navigator.serviceWorker.controller) {',
    '      window.location.reload();',
    '    }',
    '  });',
    '}', sep = "\n")
  writeLines(sw_js, file.path(sl, "load-shinylive-sw.js"))
  expect_true(metaUI:::static_patch_sw_loader(sl))
  patched <- paste(readLines(file.path(sl, "load-shinylive-sw.js")), collapse = "\n")
  expect_match(patched, "controllerchange", fixed = TRUE)
  expect_true(metaUI:::static_patch_sw_loader(sl))
  expect_identical(paste(readLines(file.path(sl, "load-shinylive-sw.js")), collapse = "\n"), patched)

  # 4. index.html patch preloads shinylive.js and prefetches app.json for both root and subdir exports.
  idx_root <- file.path(root, "idx_root"); dir.create(idx_root)
  writeLines(c(
    '<head>',
    '  <meta name="viewport" content="width=device-width, initial-scale=1.0" />',
    '  <script type="module">import { runExportedApp } from "../shinylive/shinylive.js";</script>',
    '</head>'
  ), file.path(idx_root, "index.html"))
  expect_true(metaUI:::static_patch_index_html(idx_root))
  idx_txt <- paste(readLines(file.path(idx_root, "index.html")), collapse = "\n")
  expect_match(idx_txt, 'rel="modulepreload" href="../shinylive/shinylive.js"', fixed = TRUE)
  expect_match(idx_txt, "_metauiAppJson", fixed = TRUE)
  expect_true(metaUI:::static_patch_index_html(idx_root))
  expect_identical(paste(readLines(file.path(idx_root, "index.html")), collapse = "\n"), idx_txt)

  # 5. Package file filter strips docs, sourcemaps, and unused shiny assets while keeping runtime files.
  expect_false(metaUI:::static_keep_pkg_file("shiny", "www/shared/shiny.min.js.map"))
  expect_false(metaUI:::static_keep_pkg_file("shiny", "www/shared/datepicker/js/bootstrap-datepicker.min.js"))
  expect_true(metaUI:::static_keep_pkg_file("shiny", "www/shared/shiny.min.js"))
  expect_true(metaUI:::static_keep_pkg_file("shiny", "www/shared/bootstrap/fonts/glyphicons-halflings-regular.woff2"))
})
