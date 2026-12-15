test_that("curated presets are distinct, accessible in light mode, and adapt to dark mode", {
  palettes <- metaUI:::design_palettes()
  expect_identical(
    names(palettes),
    c("forest", "teal", "blue", "navy", "plum", "burgundy", "terracotta", "slate")
  )
  accents <- vapply(palettes, `[[`, character(1), "accent")
  expect_equal(length(unique(accents)), length(palettes))

  for (name in names(palettes)) {
    d <- app_design(accent = name)
    expect_identical(d$accent, palettes[[name]]$accent)
    expect_identical(metaUI:::design_palette_name(d), name)
    expect_true(metaUI:::design_supports_dark(d))
    expect_true(all(metaUI:::design_contrasts(d) >= 4.5), info = name)
    expect_gte(metaUI:::design_contrast(d$accent, "#FFFFFF"), 4.5)

    # Case-insensitive and whitespace-tolerant shorthand via validate_design()
    expect_identical(metaUI:::validate_design(paste0(" ", toupper(name), " ")), d)

    # Matching dark-mode ramp passes WCAG AA (>= 4.5:1) across every dark surface and button
    dk <- metaUI:::design_dark_tokens(d$accent)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["background"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["panel"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["surface"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["tint"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["attention-bg"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["button"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["hover"]], dk[["button"]]), 4.5)
    expect_gte(metaUI:::design_contrast(dk[["ink"]], dk[["tint"]]), 4.5)
  }

  # Default forest keeps metaUI's exact hand-tuned dark accent ramp
  forest_dk <- metaUI:::design_dark_tokens("#1D5C48")
  expect_identical(forest_dk[["accent"]], "#6CC4A1")
  expect_identical(forest_dk[["hover"]], "#94D7BC")
  expect_identical(forest_dk[["tint"]], "#1D3129")
  expect_identical(forest_dk[["button"]], "#0F1D17")
})

test_that("app_design() parses 6-digit hex, 3-digit hex, R colour names, and presets cleanly", {
  # 6-digit hex (normalised to uppercase)
  expect_identical(app_design(accent = "#69429a")$accent, "#69429A")
  # 3-digit hex expansion
  expect_identical(app_design(accent = "#257")$accent, "#225577")
  expect_identical(app_design(background = "#fff", surface = "#FFF", text = "#123")[c("background", "surface", "text")],
    list(background = "#FFFFFF", surface = "#FFFFFF", text = "#112233"))
  # Named R colours (case-insensitive)
  expect_identical(app_design(accent = "steelblue4")$accent, "#36648B")
  expect_identical(app_design(accent = "FireBrick")$accent, "#B22222")
  expect_identical(app_design(accent = "darkgreen", background = "white", surface = "white", text = "gray15")[c("accent", "background", "text")],
    list(accent = "#006400", background = "#FFFFFF", text = "#262626"))
  # Curated presets take precedence over R colour names for accent (e.g. "blue" -> #235A97, not #0000FF; "plum" -> #69429A, not #DDA0DD)
  expect_identical(app_design(accent = "blue")$accent, "#235A97")
  expect_identical(app_design(accent = "plum")$accent, "#69429A")
  expect_identical(app_design(accent = "navy")$accent, "#2B3F7C")
  # Non-accent slots use R colour names, not accent presets
  expect_identical(app_design(accent = "#1D5C48", text = "navy")$text, "#000080")

  # Invalid colour inputs fail cleanly
  expect_error(app_design(accent = "#12345678"), "opaque")
  expect_error(app_design(accent = "#1234"), "opaque")
  expect_error(app_design(accent = "transparent"), "opaque")
  expect_error(app_design(accent = "2"), "not a recognised colour")
  expect_error(app_design(accent = "notacolour"), "not a recognised colour")
  expect_error(app_design(accent = ""), "nonempty")
  expect_error(app_design(accent = NA_character_), "must be a colour string")
  expect_error(app_design(accent = c("blue", "plum")), "must be a colour string")
  expect_error(metaUI:::validate_design(123), "design must be a main colour")
  expect_error(metaUI:::validate_design(list(unknown = "blue")), "Unknown design settings")
})

test_that("app_design() enforces 4.5:1 contrast and suggests a valid nearest accessible shade", {
  for (bad in c("#FFFF00", "gold", "skyblue", "#38BDF8", "#F59E0B", "#CCCCCC", "#FFFFFF")) {
    err <- expect_error(app_design(accent = bad), "at least 4\\.5:1 contrast")
    msg <- conditionMessage(err)
    expect_match(msg, "nearest accessible shade")
    expect_match(msg, "burgundy")
    suggested <- regmatches(msg, regexpr("#[0-9A-F]{6}", msg))
    expect_length(suggested, 1L)
    valid <- app_design(accent = suggested)
    expect_true(all(metaUI:::design_contrasts(valid) >= 4.5), info = bad)
  }

  # Dark custom canvas with a dark accent suggests a lightened shade
  err_dark <- expect_error(
    app_design(accent = "#1D5C48", background = "#191C20", surface = "#23292F", text = "#E3E7EA"),
    "at least 4\\.5:1 contrast"
  )
  suggested_dark <- regmatches(conditionMessage(err_dark), regexpr("#[0-9A-F]{6}", conditionMessage(err_dark)))
  expect_length(suggested_dark, 1L)
  valid_dark <- app_design(accent = suggested_dark, background = "#191C20", surface = "#23292F", text = "#E3E7EA")
  expect_true(all(metaUI:::design_contrasts(valid_dark) >= 4.5))
  expect_false(metaUI:::design_supports_dark(valid_dark))
})

test_that("design_css() derives both light and dark ramps for default canvas, and locks custom canvases", {
  # Main colour only (or with font/spacing/radius) emits dark-mode rules
  css_plum <- metaUI:::design_css("plum")
  dk_plum <- metaUI:::design_dark_tokens("#69429A")
  expect_match(css_plum, "--metaui-accent:#69429A;", fixed = TRUE)
  expect_match(css_plum, "--metaui-button:#FFFFFF;", fixed = TRUE)
  expect_match(css_plum, "@media (prefers-color-scheme: dark)", fixed = TRUE)
  expect_match(css_plum, ':root[data-theme="dark"]', fixed = TRUE)
  expect_match(css_plum, paste0("--metaui-accent:", dk_plum[["accent"]], ";"), fixed = TRUE)
  expect_match(css_plum, paste0("--metaui-hover:", dk_plum[["hover"]], ";"), fixed = TRUE)
  expect_match(css_plum, paste0("--metaui-tint:", dk_plum[["tint"]], ";"), fixed = TRUE)
  expect_match(css_plum, paste0("--metaui-button:", dk_plum[["button"]], ";"), fixed = TRUE)

  # Changing font/radius/spacing while keeping default canvas still supports dark mode
  d_font <- app_design(accent = "burgundy", font = "georgia", spacing = "compact", radius = 6)
  expect_true(metaUI:::design_supports_dark(d_font))
  expect_match(metaUI:::design_css(d_font), "@media (prefers-color-scheme: dark)", fixed = TRUE)

  # Customising background/surface/text disables automatic dark mode override
  d_custom <- app_design(accent = "burgundy", background = "#FAF8F5")
  expect_false(metaUI:::design_supports_dark(d_custom))
  css_custom <- metaUI:::design_css(d_custom)
  expect_match(css_custom, "--metaui-background:#FAF8F5;", fixed = TRUE)
  expect_false(grepl("prefers-color-scheme: dark", css_custom, fixed = TRUE))
  expect_false(grepl('data-theme="dark"', css_custom, fixed = TRUE))
})

test_that("design_app() exposes all curated presets and light/dark preview", {
  for (preset in names(metaUI:::design_palettes())) {
    expect_s3_class(design_app(preset), "shiny.appobj")
  }
  app <- design_app("burgundy")
  ui_html <- as.character(app$httpHandler(list(REQUEST_METHOD = "GET", PATH_INFO = "/", QUERY_STRING = ""))$content)
  for (preset in names(metaUI:::design_palettes())) {
    expect_match(ui_html, paste0('value="', preset, '"'), fixed = TRUE)
  }
  preview_light <- metaUI:::design_preview(app_design("burgundy"), theme = "light")
  preview_dark <- metaUI:::design_preview(app_design("burgundy"), theme = "dark")
  expect_match(preview_light, 'data-theme="light"', fixed = TRUE)
  expect_match(preview_dark, 'data-theme="dark"', fixed = TRUE)
  expect_match(preview_dark, "--metaui-accent:#8E2944;", fixed = TRUE)
  expect_match(preview_dark, metaUI:::design_dark_tokens("#8E2944")[["accent"]], fixed = TRUE)
})

test_that("generate_shiny() and build_app() accept main-colour shorthand, custom hex/R names, and full app_design()", {
  skip_without_app_packages()
  skip_on_cran()

  d <- prepared(fixture())

  # 1. Preset string shorthand in generate_shiny()
  path_preset <- build_fixture_app(d, "Burgundy app", design = "burgundy", options = list(opening_results = FALSE))
  ui_preset <- paste(readLines(file.path(path_preset, "ui.R")), collapse = "\n")
  settings_preset <- paste(readLines(file.path(path_preset, "labels_and_options.R")), collapse = "\n")
  css_preset <- paste(readLines(file.path(path_preset, "www", "app-design.css")), collapse = "\n")
  json_preset <- jsonlite::read_json(file.path(path_preset, "design.json"))
  dk_burgundy <- metaUI:::design_dark_tokens("#8E2944")

  expect_identical(json_preset$accent, "#8E2944")
  expect_match(ui_preset, 'data-metaui-dark` = "auto"', fixed = TRUE)
  expect_match(ui_preset, "metaui-theme", fixed = TRUE)
  expect_match(css_preset, "--metaui-accent:#8E2944;", fixed = TRUE)
  expect_match(css_preset, paste0("--metaui-accent:", dk_burgundy[["accent"]], ";"), fixed = TRUE)
  expect_match(settings_preset, paste0('accent = "', dk_burgundy[["accent"]], '"'), fixed = TRUE)
  for (f in c("global.R", "ui.R", "server.R")) expect_silent(parse(file.path(path_preset, f)))

  # Generated server switches plot_palette() between light and derived dark accents
  env_preset <- local_app(path_preset)
  shiny::testServer(env_preset$server, {
    session$setInputs(metaui_dark = FALSE)
    expect_identical(plot_palette()$accent, "#8E2944")
    expect_identical(plot_palette()$background, "#FFFFFF")
    session$setInputs(metaui_dark = TRUE)
    expect_identical(plot_palette()$accent, dk_burgundy[["accent"]])
    expect_identical(plot_palette()$background, "#191c20")
  })

  # 2. Custom R colour name shorthand
  path_rcol <- build_fixture_app(d, "Steelblue app", design = "steelblue4", options = list(opening_results = FALSE))
  json_rcol <- jsonlite::read_json(file.path(path_rcol, "design.json"))
  expect_identical(json_rcol$accent, "#36648B")
  expect_match(paste(readLines(file.path(path_rcol, "ui.R")), collapse = "\n"), 'data-metaui-dark` = "auto"', fixed = TRUE)

  # 3. Custom canvas disables automatic dark mode in UI, CSS, and server plot_colours_dark
  path_canvas <- build_fixture_app(d, "Warm paper app", design = app_design(accent = "terracotta", background = "#FAF8F5"), options = list(opening_results = FALSE))
  ui_canvas <- paste(readLines(file.path(path_canvas, "ui.R")), collapse = "\n")
  settings_canvas <- paste(readLines(file.path(path_canvas, "labels_and_options.R")), collapse = "\n")
  css_canvas <- paste(readLines(file.path(path_canvas, "www", "app-design.css")), collapse = "\n")
  expect_false(grepl("data-metaui-dark", ui_canvas, fixed = TRUE))
  expect_false(grepl("metaui-theme", ui_canvas, fixed = TRUE))
  expect_false(grepl("prefers-color-scheme: dark", css_canvas, fixed = TRUE))
  expect_match(settings_canvas, "plot_colours_dark <- plot_colours", fixed = TRUE)
  env_canvas <- local_app(path_canvas)
  shiny::testServer(env_canvas$server, {
    session$setInputs(metaui_dark = TRUE)
    expect_identical(plot_palette()$accent, "#9E441E")
    expect_identical(plot_palette()$background, "#FFFFFF")
  })

  # 4. build_app() JSON config round-trip with both string shorthand and design object
  root <- tempfile("metaui-design-json-"); dir.create(root); on.exit(unlink(root, recursive = TRUE), add = TRUE)
  raw <- fixture()
  utils::write.csv(raw, file.path(root, "data.csv"), row.names = FALSE)
  cfg_str <- list(
    schema_version = 1, data = "data.csv", output = "app_str", dataset_name = "JSON Plum",
    mapping = list(study_label = "study", es_field = "yi", variance = "vi", es_type = "SMD", direction = "unspecified", es_id = "id"),
    options = list(opening_results = FALSE),
    design = "plum"
  )
  jsonlite::write_json(cfg_str, file.path(root, "cfg_str.json"), auto_unbox = TRUE)
  suppressMessages(build_app(file.path(root, "cfg_str.json")))
  expect_identical(jsonlite::read_json(file.path(root, "app_str", "design.json"))$accent, "#69429A")
  expect_match(paste(readLines(file.path(root, "app_str", "ui.R")), collapse = "\n"), 'data-metaui-dark` = "auto"', fixed = TRUE)

  cfg_obj <- cfg_str
  cfg_obj$output <- "app_obj"
  cfg_obj$design <- list(accent = "#257", font = "georgia", radius = 5)
  jsonlite::write_json(cfg_obj, file.path(root, "cfg_obj.json"), auto_unbox = TRUE)
  suppressMessages(build_app(file.path(root, "cfg_obj.json")))
  built_obj <- jsonlite::read_json(file.path(root, "app_obj", "design.json"))
  expect_identical(built_obj$accent, "#225577")
  expect_identical(built_obj$font, "georgia")
  expect_equal(built_obj$radius, 5)
})

test_that("panel tint contrast check matches the 10% tint emitted in CSS", {
  # #D60C3C passes against a 6% tint (4.505:1) but drops to 4.42:1 on the actual 10% CSS tint.
  err <- tryCatch(app_design("#D60C3C"), error = conditionMessage)
  expect_match(err, "panel tint.*4\\.5:1", perl = TRUE)
  suggested <- regmatches(err, regexpr("#[0-9A-F]{6}", err))
  expect_length(suggested, 1L)
  ok <- app_design(suggested)
  css_tint <- metaUI:::design_mix(ok$accent, ok$surface, 0.10)
  expect_gte(metaUI:::design_contrast(ok$accent, css_tint), 4.5)
})

test_that("curated dark accents and bundled font pairings emit expected tokens and pass contrast", {
  expect_identical(metaUI:::design_dark_accent("#235A97"), "#7BB8EA")
  expect_identical(metaUI:::design_dark_accent("#8E2944"), "#E79CB0")
  for (nm in c("blue", "burgundy")) {
    dk <- metaUI:::design_dark_tokens(app_design(nm)$accent)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["panel"]]), 6.8)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["tint"]]), 6.0)
    expect_gte(metaUI:::design_contrast(dk[["accent"]], dk[["button"]]), 7.5)
  }
  css_sans <- metaUI:::design_css(app_design(font = "sans"))
  expect_match(css_sans, "h1,h2,h3.*font-family:var\\(--metaui-sans\\);", perl = TRUE)
  expect_no_match(css_sans, "\\.metaui-primary-reading\\{", perl = TRUE)
  css_ed <- metaUI:::design_css(app_design(font = "editorial"))
  expect_match(css_ed, "h1,h2,h3.*font-family:var\\(--metaui-serif\\);", perl = TRUE)
  expect_match(css_ed, "\\.metaui-primary-reading.*font-family:var\\(--metaui-serif\\);", perl = TRUE)
  expect_error(app_design(font = "comic"), "source, sans, editorial")
})
