# A browser export can add a final newline. Compare the model text across
# native R and webR without depending on how either serialises R objects.
metaUI_models_digest <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  text <- sub("\n+$", "", paste(lines, collapse = "\n"))
  digest::digest(text, algo = "md5", serialize = FALSE)
}

# The app supplies its own fonts. In webR, serve the theme locally without
# its Google Fonts request. Keep the original paths to the theme's icons.
metaUI_theme <- function(name) {
  if (grepl("emscripten", R.version$os)) {
    pre <- paste0("metaui-theme-", name, ".css")
    if (file.exists(file.path("www", pre))) return(pre)
  }
  theme <- shinythemes::shinytheme(name)
  if (!grepl("emscripten", R.version$os)) return(theme)
  path <- system.file(theme, package = "shinythemes", mustWork = TRUE)
  css <- paste(readLines(path, warn = FALSE), collapse = "\n")
  css <- gsub("@import[^;]*fonts[.]googleapis[.]com[^;]*;", "", css)
  css <- gsub("../fonts/", "shinythemes/fonts/", css, fixed = TRUE)
  writeLines(css, "www/metaui-theme.css")
  "metaui-theme.css"
}

# Inline SVG icons for the few interface buttons so startup does not load fontawesome.
metaUI_icon <- function(name) {
  path <- switch(name,
    download = '<path d="M8 1.5a.75.75 0 0 1 .75.75v6.69l2.22-2.22a.75.75 0 1 1 1.06 1.06l-3.5 3.5a.75.75 0 0 1-1.06 0l-3.5-3.5a.75.75 0 1 1 1.06-1.06l2.22 2.22V2.25A.75.75 0 0 1 8 1.5zM2.25 12.5a.75.75 0 0 1 .75.75v.5h10v-.5a.75.75 0 0 1 1.5 0v1.25a.75.75 0 0 1-.75.75H2.25a.75.75 0 0 1-.75-.75v-1.25a.75.75 0 0 1 .75-.75z"/>',
    upload = '<path d="M8 11.25a.75.75 0 0 1-.75-.75V3.81L5.03 6.03a.75.75 0 0 1-1.06-1.06l3.5-3.5a.75.75 0 0 1 1.06 0l3.5 3.5a.75.75 0 0 1-1.06 1.06L8.75 3.81v6.69a.75.75 0 0 1-.75.75zM2.25 12.5a.75.75 0 0 1 .75.75v.5h10v-.5a.75.75 0 0 1 1.5 0v1.25a.75.75 0 0 1-.75.75H2.25a.75.75 0 0 1-.75-.75v-1.25a.75.75 0 0 1 .75-.75z"/>',
    link = '<path d="M6.88 11.12a.75.75 0 0 1 0 1.06l-1.5 1.5a3.25 3.25 0 0 1-4.6-4.6l1.5-1.5a3.25 3.25 0 0 1 4.6 0 .75.75 0 0 1-1.06 1.06 1.75 1.75 0 0 0-2.48 0l-1.5 1.5a1.75 1.75 0 0 0 2.48 2.48l1.5-1.5a.75.75 0 0 1 1.06 0zm2.24-6.24a.75.75 0 0 1 0-1.06l1.5-1.5a3.25 3.25 0 0 1 4.6 4.6l-1.5 1.5a3.25 3.25 0 0 1-4.6 0 .75.75 0 0 1 1.06-1.06 1.75 1.75 0 0 0 2.48 0l1.5-1.5a1.75 1.75 0 0 0-2.48-2.48l-1.5 1.5a.75.75 0 0 1-1.06 0zm-3.65 5.65a.75.75 0 0 1 0-1.06l4-4a.75.75 0 1 1 1.06 1.06l-4 4a.75.75 0 0 1-1.06 0z"/>',
    NULL
  )
  if (is.null(path)) return(shiny::icon(name))
  htmltools::tags$i(
    class = "metaui-icon", `aria-hidden` = "true",
    htmltools::HTML(paste0('<svg focusable="false" viewBox="0 0 16 16" width="1em" height="1em" fill="currentColor" style="vertical-align:-0.125em;margin-right:0.25em">', path, "</svg>"))
  )
}

# Lightweight bootstrap-select picker for static (webR) builds where pre-extracted assets sit in
# www/metaui-picker/, avoiding loading shinyWidgets, bslib and sass at startup.
metaUI_picker_input <- function(inputId, label, choices, selected = choices, multiple = TRUE, options = list()) {
  if (!grepl("emscripten", R.version$os) || !file.exists("www/metaui-picker/bootstrap-select.min.js")) {
    return(shinyWidgets::pickerInput(inputId, label, choices = choices, selected = selected, multiple = multiple, options = options))
  }
  vals <- as.character(choices)
  labs <- if (!is.null(names(choices))) names(choices) else vals
  labs[!nzchar(labs)] <- vals[!nzchar(labs)]
  sel <- vals %in% as.character(selected)
  opts_html <- paste0('<option value="', htmltools::htmlEscape(vals, attribute = TRUE), '"',
    ifelse(sel, " selected", ""), ">", htmltools::htmlEscape(labs), "</option>", collapse = "\n")
  data_attrs <- list(
    id = inputId,
    class = "selectpicker form-control",
    autocomplete = "off",
    `data-state-input` = "true"
  )
  if (isTRUE(multiple)) data_attrs$multiple <- "multiple"
  for (nm in names(options)) {
    v <- options[[nm]]
    data_attrs[[paste0("data-", nm)]] <- if (is.logical(v)) tolower(as.character(v)) else as.character(v)
  }
  sel_tag <- do.call(htmltools::tags$select, c(data_attrs, list(htmltools::HTML(opts_html))))
  tag <- htmltools::tags$div(
    class = "form-group shiny-input-container",
    htmltools::tags$label(class = "control-label", id = paste0(inputId, "-label"), `for` = inputId, label),
    sel_tag
  )
  deps <- list(
    htmltools::htmlDependency("bootstrap-select", "1.13.8", src = c(href = "metaui-picker"),
      script = "bootstrap-select.min.js", stylesheet = "bootstrap-select.min.css"),
    htmltools::htmlDependency("shinyWidgets", "0.9.1", src = c(href = "metaui-picker"),
      script = "shinyWidgets-bindings.min.js", stylesheet = "shinyWidgets.min.css")
  )
  htmltools::attachDependencies(tag, deps)
}

metaUI_update_picker_input <- function(session, inputId, choices = NULL, selected = NULL) {
  if (!grepl("emscripten", R.version$os) || isNamespaceLoaded("shinyWidgets")) {
    if (!is.null(choices)) return(shinyWidgets::updatePickerInput(session, inputId = inputId, choices = choices, selected = selected))
    return(shinyWidgets::updatePickerInput(session, inputId = inputId, selected = selected))
  }
  msg <- list()
  if (!is.null(choices)) {
    vals <- as.character(choices)
    sel <- vals %in% as.character(selected)
    msg$choices <- paste0('<option value="', htmltools::htmlEscape(vals, attribute = TRUE), '"',
      ifelse(sel, " selected", ""), ">", htmltools::htmlEscape(vals), "</option>", collapse = "\n")
  }
  if (!is.null(selected)) msg$value <- as.character(selected)
  session$sendInputMessage(inputId, msg)
}

# Defer loading DT (and htmlwidgets/knitr/crosstalk) until the Sample tab actually renders.
metaUI_lazy_dt <- function(expr, env = parent.frame()) {
  force(env)
  expr <- substitute(expr)
  impl <- NULL
  shiny::markRenderFunction(
    uiFunc = function(id, ...) DT::dataTableOutput(id, ...),
    renderFunc = function(shinysession, name, ...) {
      if (is.null(impl)) impl <<- DT::renderDataTable(expr, env = env, quoted = TRUE)
      impl(shinysession, name, ...)
    }
  )
}

# Numeric ranges and sliders ----

metaUI_in_range <- function(value, bounds) {
  if (inherits(value, "integer64")) {
    in_lo <- if (bounds[1] >= 2^63) rep(FALSE, length(value))
      else if (bounds[1] <= -2^63) rep(TRUE, length(value))
      else value >= ceiling(bounds[1])
    in_hi <- if (bounds[2] >= 2^63) rep(TRUE, length(value))
      else if (bounds[2] <= -2^63) rep(FALSE, length(value))
      else value <= floor(bounds[2])
    return(in_lo & in_hi)
  }
  value >= bounds[1] & value <= bounds[2]
}

# Slider bounds rounded outward to a round tick interval, so the default range keeps
# every value. Shiny derives a fractional tick count from (max - min) / step, which
# makes the last grid labels collide; `ticks` is the exact number of grid intervals.
metaUI_slider_spec <- function(x, integer = NULL) {
  x <- x[is.finite(x)]
  if (!length(x)) stop("A slider needs at least one finite value.")
  if (is.null(integer)) integer <- all(x == round(x))
  lo <- min(x); hi <- max(x)
  gt_b <- function(a, b) if (inherits(b, "integer64")) {
    if (a >= 2^63) TRUE else if (a <= -2^63) FALSE else isTRUE(suppressWarnings(a > b))
  } else isTRUE(a > b)
  lt_b <- function(a, b) if (inherits(b, "integer64")) {
    if (a >= 2^63) FALSE else if (a <= -2^63) TRUE else isTRUE(suppressWarnings(a < b))
  } else isTRUE(a < b)
  if (lo == hi) {
    lo_num <- suppressWarnings(as.numeric(lo))
    pad <- if (integer) 1 else max(abs(lo_num) * .1, .1)
    pad <- max(pad, abs(lo_num) * .Machine$double.eps * 2)
    lo <- lo_num - pad; hi <- lo_num + pad
  }
  span <- suppressWarnings(as.numeric(hi - lo))
  if (!is.finite(span) || span <= 0) span <- max(suppressWarnings(as.numeric(hi) - as.numeric(lo)), 2)
  magnitude <- 10^floor(log10(span))
  candidates <- sort(unique(as.vector(c(1, 2, 2.5, 5) %o% (magnitude * 10^(-2:1)))))
  if (integer) candidates <- candidates[candidates >= 1 & candidates == round(candidates)]
  for (tick in candidates) {
    digits <- max(0, 1 - floor(log10(tick)))
    min_value <- round(floor(suppressWarnings(as.numeric(lo)) / tick) * tick, digits)
    max_value <- round(ceiling(suppressWarnings(as.numeric(hi)) / tick) * tick, digits)
    if (gt_b(min_value, lo)) min_value <- round(min_value - tick, digits)
    if (lt_b(max_value, hi)) max_value <- round(max_value + tick, digits)
    ticks <- round((max_value - min_value) / tick)
    # Longer labels need fewer grid intervals to stay legible in a narrow sidebar.
    labels <- format(round(min_value + tick * 0:ticks, digits), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    chars <- max(nchar(labels))
    if (ticks <= if (chars <= 3) 10 else if (chars == 4) 8 else if (chars == 5) 6 else 4) break
  }
  # Fine steps (at least ~50 positions over the data) that divide the tick interval.
  step <- if (integer) 1 else {
    steps <- round(tick / c(10, 20, 50, 100), digits + 2)
    steps[c(steps <= span / 50, TRUE)][1]
  }
  # The ends are the data's own range, to the step, so a slider never suggests values beyond it
  # (a Year slider ending in a future year, say). The grid keeps whole steps between its marks.
  places <- max(0, ceiling(-log10(step)) + 1)
  min_value <- max(min_value, round(floor(suppressWarnings(as.numeric(lo)) / step + 1e-9) * step, places))
  max_value <- min(max_value, round(ceiling(suppressWarnings(as.numeric(hi)) / step - 1e-9) * step, places))
  while (gt_b(min_value, lo)) min_value <- min_value - ceiling(max(step, abs(min_value) * .Machine$double.eps * 2) / step) * step
  while (lt_b(max_value, hi)) max_value <- max_value + ceiling(max(step, abs(max_value) * .Machine$double.eps * 2) / step) * step
  positions <- round((max_value - min_value) / step)
  ticks <- if (is.finite(positions) && positions <= 9007199254740992)
    max(c(Filter(function(t) positions %% t == 0, seq_len(max(1, ticks)))[-1], 1)) else max(1, ticks)
  list(min = min_value, max = max_value, step = step, ticks = ticks)
}

# A slider range that takes in new values, rounded outward to a slider grid so that no value
# falls just outside it once the range is stored as text.
metaUI_widen_range <- function(range, x, integer = NULL) {
  x <- x[is.finite(x)]
  stored <- as.numeric(as.character(range))
  if (!length(x) || all(metaUI_in_range(c(min(x), max(x)), stored))) return(range)
  if (inherits(x, "integer64")) {
    spec <- metaUI_slider_spec(x, integer)
    return(c(min(stored[1], spec$min), max(stored[2], spec$max)))
  }
  spec <- metaUI_slider_spec(c(range, x), integer)
  c(if (spec$min > min(x, range[1])) spec$min - spec$step else spec$min,
    if (spec$max < max(x, range[2])) spec$max + spec$step else spec$max)
}

# sliderInput() with the bounds, step and integer grid from metaUI_slider_spec()
metaUI_slider_input <- function(inputId, label, spec, value = c(spec$min, spec$max)) {
  slider <- shiny::sliderInput(inputId, label, min = spec$min, max = spec$max,
    value = value, step = spec$step, sep = "")
  htmltools::tagQuery(slider)$find("input")$removeAttrs("data-grid-num")$
    addAttrs(`data-grid-num` = spec$ticks)$allTags()
}

# Shiny controls and opening results ----

# One result's statistics as label and value rows, for two-column display tables.
metaUI_statistics_rows <- function(row) {
  data.frame(Statistic = names(row), Value = vapply(row, function(x) as.character(x[1]), character(1)), row.names = NULL)
}

# Precomputed content inside an output, shown until the server's own value replaces it.
metaUI_opening_output <- function(output, content) {
  if (is.null(content)) output else htmltools::tagAppendAttributes(htmltools::tagAppendChildren(output, shiny::HTML(content)), `data-metaui-opening` = "true")
}

# A two-way choice of view, drawn the same everywhere (metaui.css, metaui.js): a label and one
# pressed button per option. `class` tells metaui.js what the choice changes.
metaUI_switch <- function(label, class, options, selected) {
  buttons <- vapply(seq_along(options), function(i) sprintf('<button type="button" class="%s" data-value="%s" aria-pressed="%s">%s</button>',
    class, names(options)[i], if (identical(names(options)[i], selected)) "true" else "false", htmltools::htmlEscape(options[[i]])), character(1))
  paste0('<span class="metaui-switch" role="group" aria-label="', htmltools::htmlEscape(label), '"><span class="metaui-switch-label" aria-hidden="true">',
    htmltools::htmlEscape(label), "</span>", paste(buttons, collapse = ""), "</span>")
}

# One row per study from the effect rows of the Sample table. A value shared by all of a
# study's effects is kept; otherwise numbers show their range and other values "several".
# P-values are left out. Effect sizes show their range ("lowest to highest", three decimals), not an
# average, which would need a model.
metaUI_study_rows <- function(effects, key = "metaUI__key", drop = "metaUI__pvalue", spans = "Effect size") {
  groups <- factor(effects[[key]], levels = unique(effects[[key]]))
  # Whole numbers stay whole; others get two decimals, or as many more as close range ends need to differ.
  end <- function(x) {
    if (inherits(x, "integer64")) return(as.character(x))
    if (all(x == round(x))) return(format(x, digits = 15, scientific = FALSE, trim = TRUE))
    for (digits in 2:8) { out <- formatC(x, format = "f", digits = digits); if (length(unique(out)) == length(unique(x))) break }
    # Trailing zeros add nothing (2011.5, not 2011.50).
    sub("[.]$", "", sub("0+$", "", out))
  }
  span <- function(x) vapply(split(x, groups), function(v) { v <- v[!is.na(v)]
    if (!length(v)) NA_character_ else if (length(unique(v)) == 1L) metaUI_minus(formatC(v[1], format = "f", digits = 3))
    else paste(metaUI_minus(formatC(range(v), format = "f", digits = 3)), collapse = " to ") }, character(1))
  summarise <- function(x) {
    values <- lapply(split(x, groups), function(v) unique(v[!is.na(v) & as.character(v) != ""]))
    if (is.numeric(x) && !inherits(x, "integer64") && all(lengths(values) <= 1L)) return(vapply(values, function(v) if (length(v)) as.numeric(v) else NA_real_, numeric(1)))
    vapply(values, function(v) if (!length(v)) NA_character_ else if (length(v) == 1L) { if (is.numeric(v)) end(v) else as.character(v) }
      else if (is.numeric(v)) paste(end(c(min(v), max(v))), collapse = "\u2013") else "several", character(1))
  }
  cols <- setdiff(names(effects), drop)
  out <- as.data.frame(lapply(cols, function(col) if (col %in% spans) span(effects[[col]]) else summarise(effects[[col]])),
    col.names = cols, check.names = FALSE, stringsAsFactors = FALSE)
  after <- max(match(intersect(c("Study", "Source"), names(out)), names(out)))
  out <- cbind(out[seq_len(after)], Effects = as.vector(table(groups)), out[-seq_len(after)])
  rownames(out) <- NULL
  out
}

# Keeps missing values in or out. Hidden while the built data have none on this filter;
# an upload can bring some, so it reappears then.
metaUI_missing_toggle <- function(inputId, missing) {
  toggle <- shiny::checkboxInput(inputId, paste0("Include missing values", if (missing) paste0(" (", missing, ")")), value = TRUE)
  if (missing) toggle else htmltools::tagAppendAttributes(toggle, class = "metaui-no-missing")
}

# Render width for plots that need room for labels: at least `min_width` on wide
# screens, but on narrow (phone) columns only up to 1.5 times their width (or 480px,
# whichever is larger), so that the image scaled to fit by metaui.css keeps legible
# text instead of needing sideways scrolling.
metaUI_plot_width <- function(width, min_width) {
  if (is.null(width) || !is.finite(width) || width <= 0) return(min_width)
  max(width, min(min_width, max(480, 1.5 * width)))
}

# Sample summaries and filter IDs ----

# Format p-values to a fixed number of decimal places, omitting the leading zero.
# Values outside the displayed range use inequalities, e.g. < .001 or > .99.
# From timesaveR, copyright Lukas Wallrich (2023).
fmt_p <- function(p_value, digits = 3, include_equal = TRUE) {
  fmt <- paste0("%.", digits, "f")
  fmt_p <- function(x, include_equal) {
    # APA style: no leading zero, with or without "= " in front.
    sub("^(= )?0\\.", "\\1.", paste0(ifelse(include_equal, "= ", ""), sprintf(fmt, x)))
  }
  exact <- !(p_value < 10^(-digits) | p_value > .99)
  exact[is.na(exact)] <- TRUE
  out <- p_value
  out[exact] <- vapply(out[exact], fmt_p, character(1), include_equal, USE.NAMES = FALSE)
  out[!exact] <- paste("<", sub("0.", ".", sprintf(fmt, 10^(-digits)), fixed = TRUE))
  large <- p_value > .99
  out[large] <- "> .99"
  out[p_value > 1] <- "> 1 (!!)"
  out[is.na(p_value)] <- NA
  attributes(out) <- attributes(p_value)
  out
}


summarise_numeric <- function(x, name) {
  if (length(x) == 0) {
    return(NULL)
  }
  values <- x[!is.na(x)]
  # A selection can hold no value of a filter, or one; the summary then says so instead of failing.
  if (!length(values)) {
    out <- c(Var = name, `Mean (SD)` = "No values", Min = "\u2014", Max = "\u2014", `Share missing` = "100%")
  } else if (inherits(values, "integer64")) {
    b64 <- "bit64"
    as_i64 <- getExportedValue(b64, "as.integer64")
    lo64 <- min(values); hi64 <- max(values)
    n <- length(values); n64 <- as_i64(n)
    q <- abs(values) %/% n64
    neg <- values < 0
    if (any(neg)) q[neg] <- -q[neg]
    r_sum <- sum(values - q * n64)
    r_q <- abs(r_sum) %/% n64
    if (r_sum < 0) r_q <- -r_q
    base64 <- sum(q) + r_q
    r_rem <- r_sum - r_q * n64
    if (base64 > 0 && r_rem < 0) { base64 <- base64 - as_i64(1L); r_rem <- r_rem + n64 }
    else if (base64 < 0 && r_rem > 0) { base64 <- base64 + as_i64(1L); r_rem <- r_rem - n64 }
    is_neg <- (base64 < 0) || (base64 == 0 && r_rem < 0)
    mag_int <- abs(base64); mag_rem <- abs(r_rem)
    digits <- if (mag_int >= 100L) 1L else 2L
    scale <- as_i64(if (digits == 1L) 10L else 100L)
    scaled <- mag_rem * scale
    frac_int <- as.integer(scaled %/% n64)
    rem2 <- (scaled - as_i64(frac_int) * n64) * as_i64(2L)
    if (rem2 > n64 || (rem2 == n64 && (frac_int %% 2L) == 1L)) frac_int <- frac_int + 1L
    if (frac_int >= as.integer(scale)) { mag_int <- mag_int + as_i64(1L); frac_int <- 0L }
    sign_txt <- if (is_neg && !(mag_int == 0 && frac_int == 0L)) "-" else ""
    mean_txt <- metaUI_minus(paste0(sign_txt, as.character(mag_int), ".", sprintf(paste0("%0", digits, "d"), frac_int)))
    d64 <- suppressWarnings(values - lo64)
    sd_val <- if (n > 1L) stats::sd(if (!anyNA(d64)) suppressWarnings(as.numeric(d64)) else suppressWarnings(as.numeric(values))) else NA_real_
    spread <- if (is.na(sd_val)) "\u2014" else metaUI_minus(trimws(formatC(sd_val, format = "f", digits = digits)))
    out <- c(Var = name, `Mean (SD)` = paste0(mean_txt, " (", spread, ")"),
      Min = metaUI_minus(as.character(lo64)), Max = metaUI_minus(as.character(hi64)),
      `Share missing` = paste0(round(mean(is.na(x)) * 100, 1), "%"))
  } else {
    digits <- if (abs(mean(values)) >= 100) 1 else 2
    # Mean and SD keep their trailing zeros, so both show the same decimals, as on the Moderation tab.
    fixed <- function(v) metaUI_minus(trimws(formatC(v, format = "f", digits = digits)))
    spread <- if (length(values) > 1L) fixed(stats::sd(values)) else "\u2014"
    out <- c(Var = name, `Mean (SD)` = paste0(fixed(mean(values)), " (", spread, ")"),
      Min = metaUI_minus(format(round(min(values), 2))), Max = metaUI_minus(format(round(max(values), 2))), `Share missing` = paste0(round(mean(is.na(x)) * 100, 1), "%"))
  }
  data.frame(Statistic = names(out), Value = unname(as.character(out)), stringsAsFactors = FALSE)
}

# Shiny input ID of a filter column. Only letters, digits, "_" and "-" survive, so that labels
# with quotes, brackets or other symbols give IDs that are safe in R code, HTML and CSS selectors.
# Input IDs keep ASCII letters, digits, "_" and "-"; other ASCII characters become "_", and each
# non-ASCII character its code point, so labels that differ only in accented or non-Latin letters
# keep distinct IDs.
metaUI_filter_id <- function(col) vapply(enc2utf8(as.character(col)), function(x) {
  chars <- strsplit(x, "")[[1]]
  codes <- vapply(chars, utf8ToInt, integer(1))
  paste(ifelse(grepl("^[A-Za-z0-9_-]$", chars), chars, ifelse(codes > 127L, sprintf("_u%x_", codes), "_")), collapse = "")
}, character(1), USE.NAMES = FALSE)

# Whether a factor's levels are in an order the author chose (ordered, or not alphabetical once
# "Other" and "(Missing)" are set aside); such levels are listed in that order, not by size.
metaUI_author_order <- function(x) {
  if (!is.factor(x)) return(FALSE)
  if (is.ordered(x)) return(TRUE)
  l <- setdiff(levels(x), c("Other", "(Missing)"))
  !identical(l, l[order(tolower(l))])
}

# Count categories in x. With more than ten non-empty levels, the nine largest are listed and the
# rest counted in one row (named ".metaUI_other", with the merged levels in attr "other_levels").
# "(Missing)" always keeps its own row; an author's own "Other" level is listed like any other.
summarise_categorical <- function(x, name) {
  if (length(x) == 0) {
    return(NULL)
  }
  keep_order <- metaUI_author_order(x)
  # Categories in level order (factors, including empty levels) or sorted (other values), missing
  # values last; unless the author set the order, the largest come first, ties keeping that order.
  values <- if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x)]), method = "radix")
  if (anyNA(x)) values <- c(values, NA)
  count <- tabulate(match(as.character(x), as.character(values)), length(values))
  counts <- data.frame(as.character(values), count, stringsAsFactors = FALSE)
  names(counts) <- c(name, "Count")
  if (!keep_order) counts <- counts[order(-counts$Count), , drop = FALSE]
  rownames(counts) <- NULL
  label <- counts[[name]]
  listed <- counts$Count > 0 & label != "(Missing)"
  final_counts <- counts
  merged <- NULL
  if (!keep_order && sum(listed) > 10) {
    top <- which(listed)[1:9]
    merged <- counts[listed & !seq_len(nrow(counts)) %in% top, , drop = FALSE]
    other <- stats::setNames(data.frame(".metaUI_other", sum(merged$Count), stringsAsFactors = FALSE), c(name, "Count"))
    final_counts <- rbind(counts[top, , drop = FALSE], other, counts[!listed, , drop = FALSE])
    rownames(final_counts) <- NULL
  }
  out <- final_counts
  out$Percentage <- paste0(round(out$Count / sum(out$Count) * 100, 1), "%")
  if (!is.null(merged)) attr(out, "other_levels") <- paste0(as.character(merged[[name]]), " (", merged$Count, ")")
  out
}


# Formatting and study references ----

# Format matching lower and upper limits as [lower, upper].
# From timesaveR, copyright Lukas Wallrich (2023).
fmt_ci <- function(lower, upper, digits = 2) {
  if (!(length(lower) == length(upper))) stop("lower and upper must have the same length.")
  out <- paste0("[", round_(lower, digits), ", ", round_(upper, digits), "]")
  out[is.na(lower) | is.na(upper)] <- NA
  out
}

# Keep trailing zeros so the column has consistent decimal places.
# From timesaveR, copyright Lukas Wallrich (2023).
round_ <- function(x, digits = 2) {
  fmt <- paste0("%.", digits, "f")
  out <- sprintf(fmt, x)
  attributes(out) <- attributes(x)
  out[is.na(x)] <- NA
  out
}

escape_quotes <- function(input_str) {
  output_str <- gsub("'", "&apos;", input_str)
  output_str <- gsub("\"", "&quot;", output_str)
  return(output_str)
}

# APA-style author list from "Family, Given; ..." (fetch_study_metadata()'s format):
# initials for given names, "&" before the last author, and 19 + ". . ." + last beyond 20.
# Names in another format are kept as written.
metaUI_apa_authors <- function(authors) {
  names <- strsplit(authors, "; ", fixed = TRUE)[[1]]
  names <- vapply(names, function(n) {
    parts <- strsplit(n, ", ", fixed = TRUE)[[1]]
    if (length(parts) != 2L) return(n)
    initials <- vapply(strsplit(parts[2], "\\s+")[[1]], function(g) if (grepl(".", g, fixed = TRUE)) g else
      paste0(substr(strsplit(g, "-", fixed = TRUE)[[1]], 1, 1), ".", collapse = "-"), character(1))
    paste0(parts[1], ", ", paste(initials, collapse = " "))
  }, character(1), USE.NAMES = FALSE)
  n <- length(names)
  if (n > 20) return(paste0(paste(names[1:19], collapse = ", "), ", . . . ", names[n]))
  if (n == 1) names else paste0(paste(names[-n], collapse = ", "), ", & ", names[n])
}

# Family name of the first author ("Family, Given" or an organisation as written).
metaUI_first_family <- function(authors) {
  names <- strsplit(authors, "; ", fixed = TRUE)[[1]]
  family <- sub(",.*$", "", names)
  if (length(names) == 1) family else if (length(names) == 2) paste(family, collapse = " & ") else paste(family[1], "et al.")
}

# Formats the primary model's name with an optional short author note ("as in paper", say)
# for display, while the model keeps its canonical name internally.
metaUI_primary_label <- function(name, primary_model = NULL, primary_note = NULL) {
  if (is.null(primary_note) || !length(primary_note) || is.na(primary_note[1]) || !nzchar(primary_note[1])) return(name)
  out <- as.character(name)
  hit <- if (is.null(primary_model)) rep(TRUE, length(out)) else !is.na(out) & out == primary_model
  out[hit] <- paste0(out[hit], " (", primary_note[1], ")")
  out
}

# One field of a BibTeX entry, without braces or LaTeX commands; NA where it is missing.
metaUI_bib_field <- function(bibtex, field) {
  if (is.null(bibtex) || is.na(bibtex)) return(NA_character_)
  hit <- regmatches(bibtex, regexec(paste0("(?i)\\b", field, "\\s*=\\s*\\{((?:[^{}]|\\{(?:[^{}]|\\{[^{}]*\\})*\\})*)\\}"), bibtex, perl = TRUE))[[1]]
  if (length(hit) < 2L) return(NA_character_)
  value <- gsub("\\{?\\\\?&\\}?(amp;?(\\$\\\\mathsemicolon\\$)?)?", "&", hit[2])
  value <- gsub("\\\\([%#_$])", "\\1", value)
  # Common accents, so that names written in LaTeX still match the reference text.
  accents <- list("'" = c(a = "\u00e1", e = "\u00e9", i = "\u00ed", o = "\u00f3", u = "\u00fa"), '"' = c(a = "\u00e4", e = "\u00eb", i = "\u00ef", o = "\u00f6", u = "\u00fc"),
    "`" = c(a = "\u00e0", e = "\u00e8", i = "\u00ec", o = "\u00f2", u = "\u00f9"), "~" = c(n = "\u00f1", a = "\u00e3", o = "\u00f5"), "^" = c(a = "\u00e2", e = "\u00ea", o = "\u00f4"))
  for (mark in names(accents)) for (letter in names(accents[[mark]]))
    value <- gsub(paste0("\\\\", if (mark %in% c("^", "~")) "\\" else "", mark, "\\{?(\\\\)?", letter, "\\}?"), accents[[mark]][[letter]], value)
  value <- gsub("\\\\c\\{?c\\}?", "\u00e7", value)
  value <- gsub("\\\\[A-Za-z]+\\s*|[{}]", "", value)
  value <- trimws(gsub("\\s+", " ", value))
  if (nzchar(value)) sub("[.]$", "", value) else NA_character_
}

# A reference as the authors wrote it, with APA italics where its BibTeX entry shows what they cover
# (an article's journal and volume; a book's or thesis's title) and web addresses as links.
# Other entries, or text the entry does not match, stay as written.
metaUI_reference_html <- function(reference, bibtex = NULL) {
  type <- if (is.null(bibtex) || is.na(bibtex)) "" else tolower(sub("^@", "", regmatches(bibtex, regexpr("@[A-Za-z]+", bibtex))))
  if (!length(type)) type <- ""
  find <- function(text) {
    if (is.na(text) || !nzchar(text)) return(NULL)
    at <- regexpr(tolower(text), tolower(reference), fixed = TRUE)
    if (at < 0) NULL else c(at, at + nchar(text) - 1L)
  }
  span <- NULL
  if (type == "article") {
    span <- find(metaUI_bib_field(bibtex, "journal"))
    volume <- metaUI_bib_field(bibtex, "volume")
    if (!is.null(span) && !is.na(volume) && startsWith(substring(reference, span[2] + 1L), paste0(", ", volume))) span[2] <- span[2] + nchar(volume) + 2L
  } else if (type == "book" || grepl("thes", type)) {
    span <- find(metaUI_bib_field(bibtex, "title"))
    # A thesis title in APA style runs from the year to the bracketed description.
    if (is.null(span) && grepl("thes", type)) {
      start <- regexpr(")\\. ", reference); end <- regexpr(" \\[[^]]*thesis[^]]*\\]", reference, ignore.case = TRUE)
      if (start > 0 && end > start + 3L) span <- c(start + 3L, end - 1L)
    }
  }
  link <- function(x) {
    matches <- gregexpr("https?://[^[:space:]<>\"']+", x, perl = TRUE)
    m <- regmatches(x, matches)[[1]]
    if (!length(m)) return(htmltools::htmlEscape(x))
    parts <- regmatches(x, matches, invert = TRUE)[[1]]
    out <- htmltools::htmlEscape(parts[1])
    for (k in seq_along(m)) {
      url <- sub("[.,;]+$", "", m[k])
      trail <- substring(m[k], nchar(url) + 1L)
      out <- paste0(out, metaUI_link_html(url),
        htmltools::htmlEscape(trail), htmltools::htmlEscape(parts[k + 1L]))
    }
    out
  }
  esc <- function(x) link(x)
  if (is.null(span)) return(esc(reference))
  paste0(esc(substring(reference, 1L, span[1] - 1L)), "<i>", esc(substring(reference, span[1], span[2])), "</i>", esc(substring(reference, span[2] + 1L)))
}

metaUI_copy_icon <- '<svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false"><rect x="5.5" y="5.5" width="8.5" height="8.5" rx="1.5" fill="none" stroke="currentColor" stroke-width="1.5"/><path d="M10.5 5.5V3.5A1.5 1.5 0 0 0 9 2H3.5A1.5 1.5 0 0 0 2 3.5V9a1.5 1.5 0 0 0 1.5 1.5h2" fill="none" stroke="currentColor" stroke-width="1.5"/></svg>'

# Visitor-facing study details from the authors' study information (see fetch_study_metadata()).
# Returns HTML strings, one per row of `info`; every value is escaped.
# Shared APA 7 citation + copy-button HTML paragraph for a single row of `study_info`.
# A link that shows its own URL. Long URLs may break after a slash rather than mid-identifier.
metaUI_link_html <- function(url) {
  text <- htmltools::htmlEscape(url)
  scheme <- regmatches(text, regexpr("^[A-Za-z]+://", text))
  rest <- substring(text, nchar(scheme) + 1L)
  paste0('<a href="', htmltools::htmlEscape(url, attribute = TRUE), '" target="_blank" rel="noopener">',
    scheme, gsub("/", "/<wbr>", rest, fixed = TRUE), "</a>")
}

metaUI_study_ref_html <- function(info, i, extra_class = NULL, allow_empty = FALSE) {
  get <- function(name) {
    value <- if (name %in% names(info)) info[[name]][i] else NA
    if (is.na(value) || !nzchar(value)) NULL else as.character(value)
  }
  raw_url <- get("url")
  link <- if (!is.null(get("doi"))) paste0("https://doi.org/", get("doi"))
    else if (!is.null(raw_url) && grepl("^https?://", raw_url, ignore.case = TRUE)) raw_url else NULL
  # APA 7: Authors (year). Title. Journal, volume(issue), pages. DOI link -- punctuation controlled here.
  esc <- function(x) htmltools::htmlEscape(x)
  stop_ <- function(x) if (grepl("[.?!]$", x)) x else paste0(x, ".")
  pages <- if (!is.null(get("pages"))) gsub("([0-9])-([0-9])", "\\1\u2013\\2", get("pages"))
  venue <- paste0(if (!is.null(get("volume"))) paste0("<i>", esc(get("volume")), "</i>"),
    if (!is.null(get("issue"))) paste0("(", esc(get("issue")), ")"))
  # The authors' own wording of a reference comes first, as in metaUI_study_reference().
  reference <- if (!is.null(get("reference"))) paste0(metaUI_reference_html(get("reference"), get("bibtex")),
    if (!is.null(link) && !grepl(link, get("reference"), fixed = TRUE)) paste0(" ", metaUI_link_html(link)))
  else paste0(
    if (!is.null(get("authors"))) paste0(esc(metaUI_apa_authors(get("authors"))), " "),
    if (!is.null(get("year"))) paste0("(", esc(get("year")), "). "),
    if (!is.null(get("title"))) paste0("<span class=\"metaui-study-title\">", esc(stop_(get("title"))), "</span> "),
    if (!is.null(get("journal"))) paste0("<i>", esc(get("journal")), "</i>",
      if (length(venue) && nzchar(venue)) paste0(", ", venue), if (!is.null(pages)) paste0(", ", esc(pages)), ". "),
    if (!is.null(link)) metaUI_link_html(link))
  if (!length(reference) || !nzchar(trimws(reference))) {
    if (!allow_empty) return("")
    reference <- ""
  }
  cls <- paste(c("metaui-study-ref", extra_class), collapse = " ")
  paste0("<p class=\"", cls, "\"><span class=\"metaui-study-cite\">", reference, "</span> ",
    "<button type=\"button\" class=\"metaui-copy-ref\" aria-label=\"Copy reference\" title=\"Copy reference\">",
    metaUI_copy_icon, "</button><span class=\"metaui-copy-status\" role=\"status\"></span></p>")
}

# Study details and stored metadata ----

metaUI_study_details <- function(info) {
  vapply(seq_len(nrow(info)), function(i) {
    get <- function(name) {
      value <- if (name %in% names(info)) info[[name]][i] else NA
      if (is.na(value) || !nzchar(value)) NULL else as.character(value)
    }
    esc <- function(x) htmltools::htmlEscape(x)
    reference <- metaUI_study_ref_html(info, i, allow_empty = TRUE)
    abstract <- get("abstract")
    licence <- get("abstract_licence")
    # Crossref gives a licence URL; OpenAlex a code such as "cc-by".
    licence_label <- if (is.null(licence)) NULL else if (grepl("creativecommons\\.org/licenses/", licence))
      toupper(gsub("^.*/licenses/([a-z-]+)/([0-9.]+).*$", "CC \\1 \\2", licence))
      else if (grepl("publicdomain/zero", licence) || licence == "cc0") "CC0"
      else if (grepl("publicdomain/mark", licence) || licence == "public-domain") "Public Domain"
      else if (grepl("^cc-", licence)) toupper(sub("^cc-", "CC ", licence)) else licence
    licence_html <- if (is.null(licence_label)) NULL else if (grepl("^https?://", licence))
      as.character(htmltools::tags$a(href = licence, target = "_blank", rel = "noopener", licence_label))
      else paste0(esc(licence_label), " (as recorded by OpenAlex)")
    sources <- unique(c(get("abstract_source"), get("metadata_source")))
    source <- if (length(sources) == 2) paste0("abstract from ", sources[1], ", reference from ", sources[2]) else sources
    source <- paste(c(source, if (!is.null(get("retrieved"))) paste("retrieved", get("retrieved"))), collapse = ", ")
    body <- if (!is.null(abstract)) paste0(
      "<h4 class=\"metaui-study-heading\">Abstract</h4>",
      paste0("<p>", esc(strsplit(abstract, "\n\n", fixed = TRUE)[[1]]), "</p>", collapse = ""),
      "<p class=\"metaui-note\">",
      if (!is.null(licence_html)) paste0("Licence: ", licence_html, ". ")
      else paste0(esc(if (is.null(get("abstract_note"))) "Included by the app authors." else get("abstract_note")), " "),
      if (nzchar(source)) paste0("Source: ", esc(source), "."), "</p>")
    else paste0("<p class=\"metaui-note\">", esc(paste(c(get("abstract_note"), if (!is.null(get("metadata_source")))
      paste0("Reference from ", get("metadata_source"), if (!is.null(get("retrieved"))) paste0(", retrieved ", get("retrieved")), ".")), collapse = " ")), "</p>")
    paste0("<div class=\"metaui-study-info\">", reference, body, "</div>")
  }, character(1))
}

# Study details formatted when the app is built (study_details.rds), so that the app need not format
# them each time it starts, including in webR. They are used only while study_info.rds and this file
# are unchanged since the build; otherwise, or when the file is missing or unreadable, they are
# formatted afresh.
metaUI_study_details_key <- function(dir) unname(tools::md5sum(file.path(dir, c("study_info.rds", "helpers.R"))))
metaUI_study_details_write <- function(dir, info) {
  path <- file.path(dir, "study_details.rds")
  unlink(path)
  if (is.null(info)) return(invisible(FALSE))
  saveRDS(list(key = metaUI_study_details_key(dir), details = metaUI_study_details(info),
    reference = metaUI_study_reference(info)), path)
  invisible(TRUE)
}
metaUI_study_details_load <- function(dir, info) {
  if (is.null(info)) return(list(details = character(), reference = character()))
  path <- file.path(dir, "study_details.rds")
  saved <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL)
  valid <- function(x) is.character(x) && length(x) == nrow(info)
  if (is.list(saved) && identical(saved$key, metaUI_study_details_key(dir)) && valid(saved$details) && valid(saved$reference))
    return(list(details = saved$details, reference = saved$reference))
  list(details = metaUI_study_details(info), reference = metaUI_study_reference(info))
}

# Plain one-line reference for hover titles: "Family et al. (year). Title. Journal."
metaUI_study_reference <- function(info) {
  vapply(seq_len(nrow(info)), function(i) {
    # The authors' own wording of a reference comes first.
    if ("reference" %in% names(info) && !is.na(info$reference[i])) return(as.character(info$reference[i]))
    parts <- vapply(c("authors", "year", "title", "journal"), function(name) {
      value <- if (name %in% names(info)) info[[name]][i] else NA
      if (is.na(value)) "" else as.character(value)
    }, character(1))
    if (nzchar(parts[["authors"]])) parts[["authors"]] <- metaUI_first_family(parts[["authors"]])
    parts[["authors"]] <- trimws(paste0(parts[["authors"]], if (nzchar(parts[["year"]])) paste0(" (", parts[["year"]], ")")))
    parts <- parts[c("authors", "title", "journal")]
    parts <- parts[nzchar(parts)]
    paste(ifelse(grepl("[.?!]$", parts), parts, paste0(parts, ".")), collapse = " ")
  }, character(1))
}

# BibTeX escaping and citation downloads ----

# Decode HTML entities that commonly appear in bibliographic metadata and escape LaTeX specials
# across one or more concatenated BibTeX value fragments without breaking already-escaped
# commands, math spans (including adjacent or concatenated spans) or URLs.
metaUI_escape_bibtex_parts <- function(values, quoted = rep(FALSE, length(values)), plain = FALSE) {
  n_parts <- length(values)
  if (!n_parts) return(character())
  split_url_segments <- function(value) {
    chars0 <- strsplit(value, "", fixed = TRUE)[[1]]
    n0 <- length(chars0)
    segments <- list()
    buf <- character()
    k <- 1L
    while (k <= n0) {
      if (chars0[k] == "\\") {
        rest <- paste(chars0[k:n0], collapse = "")
        if (grepl("^\\\\(?:url|href)\\s*\\{", rest)) {
          if (length(buf)) { segments[[length(segments) + 1L]] <- list(text = paste(buf, collapse = ""), verbatim = FALSE); buf <- character() }
          open <- regexpr("\\{", rest)[1]
          depth <- 1L; j <- k + open
          while (j <= n0 && depth > 0L) {
            if (chars0[j] == "\\") { j <- j + 2L; next }
            if (chars0[j] == "{") depth <- depth + 1L else if (chars0[j] == "}") depth <- depth - 1L
            j <- j + 1L
          }
          segments[[length(segments) + 1L]] <- list(text = paste(chars0[k:min(j - 1L, n0)], collapse = ""), verbatim = TRUE)
          k <- j
          next
        }
        if (k < n0) { buf <- c(buf, chars0[k], chars0[k + 1L]); k <- k + 2L; next }
      }
      buf <- c(buf, chars0[k]); k <- k + 1L
    }
    if (length(buf)) segments[[length(segments) + 1L]] <- list(text = paste(buf, collapse = ""), verbatim = FALSE)
    segments
  }

  decode_entities <- function(chunk, is_quoted) {
    if (!nzchar(chunk)) return(chunk)
    # Decode non-ampersand HTML entities first, then "&amp;" (and Crossref/Zotero double-mangled
    # ampersands) last so "&amp;lt;" stays literal "\&lt;" instead of turning into "\<".
    # Escape numeric braces/backslashes so decoded entities can never close a BibTeX field early.
    x <- chunk
    entities <- list(
      c("&#(?:0*37|[xX]0*25);", "\\\\%"), c("&#(?:0*35|[xX]0*23);", "\\\\#"),
      c("&#(?:0*36|[xX]0*24);", "\\\\$"), c("&#(?:0*95|[xX]0*5[fF]);", "\\\\_"),
      c("&#(?:0*123|[xX]0*7[bB]);", "\\\\textbraceleft{}"), c("&#(?:0*125|[xX]0*7[dD]);", "\\\\textbraceright{}"),
      c("&#(?:0*92|[xX]0*5[cC]);", "\\\\textbackslash{}"),
      c("&nbsp;|&#(?:0*160|[xX]0*[aA]0);", " "), c("&ndash;|&#(?:0*8211|[xX]0*2013);", "--"), c("&mdash;|&#(?:0*8212|[xX]0*2014);", "---"),
      c("&lt;|&#(?:0*60|[xX]0*3[cC]);", "\\\\textless{}"), c("&gt;|&#(?:0*62|[xX]0*3[eE]);", "\\\\textgreater{}"),
      c("&apos;|&#(?:0*39|[xX]0*27);", "'"), c("&quot;|&#(?:0*34|[xX]0*22);", if (is_quoted) "{\\\"}" else "\"")
    )
    for (pair in entities) x <- gsub(pair[1], pair[2], x, ignore.case = TRUE, perl = TRUE)
    for (code in unique(unlist(regmatches(x, gregexpr("&#([xX][0-9A-Fa-f]+|[0-9]+);", x))))) {
      n_str <- sub("^&#[xX]?([0-9A-Fa-f]+);$", "\\1", code)
      val <- suppressWarnings(if (grepl("^&#[xX]", code)) strtoi(n_str, 16L) else as.integer(n_str))
      if (!is.na(val) && val > 0L && !val %in% c(38L, 37L, 35L, 36L, 95L, 92L, 123L, 125L)) {
        ch <- intToUtf8(val)
        if (!is.na(ch)) x <- gsub(code, ch, x, fixed = TRUE)
      }
    }
    gsub("\\{\\\\?&amp;\\}|\\{\\\\?&\\}amp(?:;|\\$\\\\mathsemicolon\\$)|\\\\?&amp(?:;|\\$\\\\mathsemicolon\\$)|&#(?:0*38|[xX]0*26);",
      "\\\\&", x, ignore.case = TRUE, perl = TRUE)
  }

  if (plain) {
    return(vapply(seq_len(n_parts), function(idx) {
      val <- values[[idx]]
      if (is.na(val) || !nzchar(val)) return(val)
      paste(vapply(split_url_segments(val), function(seg) {
        if (seg$verbatim) seg$text
        else gsub("(?<!\\\\)((?:\\\\\\\\)*)([&%#_$])", "\\1\\\\\\2", decode_entities(seg$text, quoted[[idx]]), perl = TRUE)
      }, character(1)), collapse = "")
    }, character(1)))
  }

  # Reassemble characters across all fragments with per-character verbatim and fragment masks so
  # math spans stay intact across \url/\href and BibTeX "#" concatenation.
  chars <- character(); verbatim <- logical(); frag_id <- integer()
  for (idx in seq_len(n_parts)) {
    val <- values[[idx]]
    if (is.na(val) || !nzchar(val)) next
    for (seg in split_url_segments(val)) {
      txt <- if (seg$verbatim) seg$text else decode_entities(seg$text, quoted[[idx]])
      if (!nzchar(txt)) next
      cs <- strsplit(txt, "", fixed = TRUE)[[1]]
      chars <- c(chars, cs)
      verbatim <- c(verbatim, rep(seg$verbatim, length(cs)))
      frag_id <- c(frag_id, rep(idx, length(cs)))
    }
  }
  n <- length(chars)
  res <- values
  res[!is.na(res)] <- ""
  if (!n) return(res)

  # Scan math spans sequentially: $...$, $$...$$, \(...\), \[...\] and \ensuremath{...}.
  # Adjacent inline spans ("$x_i$$y_j$") close on the first "$" before opening the next span.
  in_math <- rep(FALSE, n)
  escape_dollar <- rep(FALSE, n)
  i <- 1L
  while (i <= n) {
    if (verbatim[i]) { i <- i + 1L; next }
    if (chars[i] == "\\") {
      if (i < n && !verbatim[i + 1L] && frag_id[i + 1L] == frag_id[i] && chars[i + 1L] %in% c("(", "[")) {
        close_ch <- if (chars[i + 1L] == "(") ")" else "]"
        j <- i + 2L; close_at <- NA_integer_
        while (j <= n) {
          if (verbatim[j]) { j <- j + 1L; next }
          if (chars[j] == "\\") {
            if (j < n && !verbatim[j + 1L] && frag_id[j + 1L] == frag_id[j] && chars[j + 1L] == close_ch) {
              close_at <- j + 1L; break
            }
            j <- j + if (j < n && frag_id[j + 1L] == frag_id[j]) 2L else 1L
            next
          }
          j <- j + 1L
        }
        if (!is.na(close_at)) { in_math[i:close_at] <- TRUE; i <- close_at + 1L; next }
      } else if (i + 10L <= n && all(!verbatim[i:(i + 10L)]) && all(frag_id[i:(i + 10L)] == frag_id[i]) &&
          paste(chars[i:(i + 10L)], collapse = "") == "\\ensuremath") {
        j <- i + 11L
        while (j <= n && !verbatim[j] && grepl("[[:space:]]", chars[j])) j <- j + 1L
        if (j <= n && !verbatim[j] && chars[j] == "{") {
          depth <- 1L; j <- j + 1L; close_at <- NA_integer_
          while (j <= n && depth > 0L) {
            if (verbatim[j]) { j <- j + 1L; next }
            if (chars[j] == "\\") { j <- j + if (j < n && frag_id[j + 1L] == frag_id[j]) 2L else 1L; next }
            if (chars[j] == "{") depth <- depth + 1L else if (chars[j] == "}") { depth <- depth - 1L; if (depth == 0L) { close_at <- j; break } }
            j <- j + 1L
          }
          if (!is.na(close_at)) { in_math[i:close_at] <- TRUE; i <- close_at + 1L; next }
        }
      }
      i <- i + if (i < n && frag_id[i + 1L] == frag_id[i]) 2L else 1L
      next
    }
    if (chars[i] == "$") {
      is_display <- i < n && !verbatim[i + 1L] && chars[i + 1L] == "$"
      if (is_display) {
        j <- i + 2L; close_at <- NA_integer_
        while (j <= n) {
          if (verbatim[j]) { j <- j + 1L; next }
          if (chars[j] == "\\") {
            j <- j + if (j < n && frag_id[j + 1L] == frag_id[j]) 2L else 1L
            next
          }
          if (chars[j] == "$" && j < n && !verbatim[j + 1L] && chars[j + 1L] == "$") { close_at <- j + 1L; break }
          j <- j + 1L
        }
        if (!is.na(close_at)) {
          in_math[i:close_at] <- TRUE
          i <- close_at + 1L
        } else {
          escape_dollar[c(i, i + 1L)] <- TRUE
          i <- i + 2L
        }
        next
      } else {
        j <- i + 1L; close_at <- NA_integer_
        while (j <= n) {
          if (verbatim[j]) { j <- j + 1L; next }
          if (chars[j] == "\\") {
            j <- j + if (j < n && frag_id[j + 1L] == frag_id[j]) 2L else 1L
            next
          }
          if (chars[j] == "$") { close_at <- j; break }
          j <- j + 1L
        }
        if (!is.na(close_at)) {
          in_math[i:close_at] <- TRUE
          i <- close_at + 1L
        } else {
          escape_dollar[i] <- TRUE
          i <- i + 1L
        }
        next
      }
    }
    i <- i + 1L
  }

  out_by_frag <- replicate(n_parts, character(), simplify = FALSE)
  i <- 1L
  while (i <= n) {
    fid <- frag_id[i]
    if (verbatim[i]) { out_by_frag[[fid]] <- c(out_by_frag[[fid]], chars[i]); i <- i + 1L; next }
    ch <- chars[i]
    if (ch == "\\") {
      if (i < n && frag_id[i + 1L] == fid) {
        out_by_frag[[fid]] <- c(out_by_frag[[fid]], paste0("\\", chars[i + 1L]))
        i <- i + 2L; next
      }
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], "\\"); i <- i + 1L; next
    }
    if (ch %in% c("%", "#")) {
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], paste0("\\", ch))
    } else if (ch == "&" && !in_math[i]) {
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], "\\&")
    } else if (ch == "_" && !in_math[i]) {
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], "\\_")
    } else if (ch == "$" && escape_dollar[i]) {
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], "\\$")
    } else {
      out_by_frag[[fid]] <- c(out_by_frag[[fid]], ch)
    }
    i <- i + 1L
  }
  for (idx in seq_len(n_parts)) if (!is.na(values[[idx]])) res[[idx]] <- paste(out_by_frag[[idx]], collapse = "")
  res
}

metaUI_escape_bibtex_value <- function(value, quoted = FALSE, plain = FALSE) {
  if (is.na(value) || !nzchar(value)) return(value)
  metaUI_escape_bibtex_parts(value, quoted = quoted, plain = plain)[[1L]]
}

# Escape LaTeX specials inside text fields of a raw BibTeX entry, leaving entry keys, comments,
# cross-references and URL/identifier fields untouched.
metaUI_escape_bibtex_entry <- function(entry) {
  if (is.na(entry) || !nzchar(entry)) return(entry)
  verbatim_fields <- c("url", "doi", "file", "eprint", "eprinttype", "archiveprefix",
    "isbn", "issn", "urldate", "pdf", "link", "crossref", "xref", "ids", "related")
  chars <- strsplit(entry, "", fixed = TRUE)[[1]]
  n <- length(chars)
  # Walk sequentially so @comment/@preamble/@string bodies (even if they contain "@article{...}")
  # are skipped completely before locating the real bibliographic entry.
  start_at <- NA_integer_; open_idx <- NA_integer_; close_delim <- "}"
  pos <- 1L
  while (pos <= n) {
    if (chars[pos] != "@") { pos <- pos + 1L; next }
    j <- pos + 1L
    while (j <= n && grepl("[A-Za-z]", chars[j])) j <- j + 1L
    etype <- tolower(if (j > pos + 1L) paste(chars[(pos + 1L):(j - 1L)], collapse = "") else "")
    while (j <= n && grepl("[[:space:]]", chars[j])) j <- j + 1L
    if (!nzchar(etype) || j > n || !chars[j] %in% c("{", "(")) { pos <- pos + 1L; next }
    o_del <- chars[j]; c_del <- if (o_del == "{") "}" else ")"
    if (etype %in% c("comment", "preamble", "string")) {
      depth <- 1L; brace_depth <- 0L; in_quote <- FALSE; j <- j + 1L
      while (j <= n && depth > 0L) {
        if (chars[j] == "\\") { j <- j + 2L; next }
        if (o_del == "(") {
          if (chars[j] == "{") { brace_depth <- brace_depth + 1L; j <- j + 1L; next }
          if (chars[j] == "}" && brace_depth > 0L) { brace_depth <- brace_depth - 1L; j <- j + 1L; next }
          if (chars[j] == "\"" && brace_depth == 0L) { in_quote <- !in_quote; j <- j + 1L; next }
        }
        if (!in_quote && brace_depth == 0L) {
          if (chars[j] == o_del) depth <- depth + 1L else if (chars[j] == c_del) depth <- depth - 1L
        }
        j <- j + 1L
      }
      pos <- j
      next
    }
    start_at <- pos; open_idx <- j; close_delim <- c_del; break
  }
  if (is.na(start_at)) return(entry)
  comma <- which(chars == "," & seq_len(n) > open_idx)[1]
  if (is.na(comma)) return(entry)
  out <- paste(chars[1L:comma], collapse = "")
  i <- comma + 1L
  while (i <= n) {
    start <- i
    while (i <= n && grepl("[[:space:],]", chars[i])) i <- i + 1L
    if (i > start) out <- paste0(out, paste(chars[start:(i - 1L)], collapse = ""))
    if (i > n) break
    if (chars[i] == close_delim) { out <- paste0(out, paste(chars[i:n], collapse = "")); break }
    # Read field name.
    name_start <- i
    while (i <= n && grepl("[A-Za-z0-9_:-]", chars[i])) i <- i + 1L
    field_name <- if (i > name_start) paste(chars[name_start:(i - 1L)], collapse = "") else ""
    ws_start <- i
    while (i <= n && grepl("[[:space:]]", chars[i])) i <- i + 1L
    if (!nzchar(field_name) || i > n || chars[i] != "=") {
      out <- paste0(out, paste(chars[name_start:n], collapse = "")); break
    }
    out <- paste0(out, field_name, if (i > ws_start) paste(chars[ws_start:(i - 1L)], collapse = "") else "", "=")
    i <- i + 1L
    skip_escape <- tolower(field_name) %in% verbatim_fields || grepl("^bdsk-url-", tolower(field_name))
    # Collect all "#"-concatenated fragments of the field value first so math spans that cross
    # concatenation boundaries (e.g. {$x_i} # {+ y_j$}) stay intact.
    parts <- list()
    repeat {
      ws_start <- i
      while (i <= n && grepl("[[:space:]]", chars[i])) i <- i + 1L
      if (i > ws_start) parts[[length(parts) + 1L]] <- list(raw = paste(chars[ws_start:(i - 1L)], collapse = ""))
      if (i > n) break
      if (chars[i] == "{") {
        val_start <- i + 1L; depth <- 1L; i <- i + 1L
        while (i <= n && depth > 0L) {
          if (chars[i] == "\\") { i <- i + 2L; next }
          if (chars[i] == "{") depth <- depth + 1L else if (chars[i] == "}") depth <- depth - 1L
          i <- i + 1L
        }
        end_idx <- if (depth == 0L) i - 2L else n
        inner <- if (end_idx >= val_start) paste(chars[val_start:end_idx], collapse = "") else ""
        parts[[length(parts) + 1L]] <- list(open = "{", inner = inner, close = if (depth == 0L) "}" else "", quoted = FALSE)
      } else if (chars[i] == "\"") {
        val_start <- i + 1L; depth <- 0L; i <- i + 1L
        while (i <= n) {
          if (chars[i] == "\\") { i <- i + 2L; next }
          if (chars[i] == "{") { depth <- depth + 1L; i <- i + 1L; next }
          if (chars[i] == "}" && depth > 0L) { depth <- depth - 1L; i <- i + 1L; next }
          if (chars[i] == "\"" && depth == 0L) { i <- i + 1L; break }
          i <- i + 1L
        }
        closed <- i <= n + 1L && chars[i - 1L] == "\"" && depth == 0L
        end_idx <- if (closed) i - 2L else n
        inner <- if (end_idx >= val_start) paste(chars[val_start:end_idx], collapse = "") else ""
        parts[[length(parts) + 1L]] <- list(open = "\"", inner = inner, close = if (closed) "\"" else "", quoted = TRUE)
      } else {
        tok_start <- i
        while (i <= n && !chars[i] %in% c(",", close_delim, "#")) i <- i + 1L
        if (i > tok_start) parts[[length(parts) + 1L]] <- list(raw = paste(chars[tok_start:(i - 1L)], collapse = ""))
      }
      ws_start <- i
      while (i <= n && grepl("[[:space:]]", chars[i])) i <- i + 1L
      if (i <= n && chars[i] == "#") {
        parts[[length(parts) + 1L]] <- list(raw = paste0(if (i > ws_start) paste(chars[ws_start:(i - 1L)], collapse = "") else "", "#"))
        i <- i + 1L
      } else {
        if (i > ws_start) parts[[length(parts) + 1L]] <- list(raw = paste(chars[ws_start:(i - 1L)], collapse = ""))
        break
      }
    }
    lit_idx <- which(vapply(parts, function(p) !is.null(p$inner), logical(1)))
    if (!skip_escape && length(lit_idx)) {
      escaped_lits <- metaUI_escape_bibtex_parts(
        vapply(parts[lit_idx], `[[`, character(1), "inner"),
        quoted = vapply(parts[lit_idx], `[[`, logical(1), "quoted"),
        plain = FALSE
      )
      for (k_lit in seq_along(lit_idx)) parts[[lit_idx[k_lit]]]$inner <- escaped_lits[[k_lit]]
    }
    for (p in parts) {
      if (!is.null(p$raw)) out <- paste0(out, p$raw)
      else out <- paste0(out, p$open, p$inner, p$close)
    }
  }
  out
}

# BibTeX entries: the authors' own where supplied, else built from the study's fields.
metaUI_study_bibtex <- function(info) {
  field <- function(name, i) if (name %in% names(info) && !is.na(info[[name]][i])) as.character(info[[name]][i]) else NA_character_
  verbatim_fields <- c("doi", "url")
  vapply(seq_len(nrow(info)), function(i) {
    own <- field("bibtex", i)
    if (!is.na(own)) return(metaUI_escape_bibtex_entry(own))
    authors <- field("authors", i); title <- field("title", i); year <- field("year", i)
    if (is.na(title) || is.na(authors)) return(NA_character_)
    key <- paste0(gsub("[^[:alnum:]]", "", metaUI_first_family(authors)), if (!is.na(year)) year, "_", i)
    values <- c(author = gsub("; ", " and ", authors, fixed = TRUE), title = title, year = year, journal = field("journal", i),
      volume = field("volume", i), number = field("issue", i), pages = field("pages", i), doi = field("doi", i), url = field("url", i))
    values <- values[!is.na(values)]
    escaped <- vapply(names(values), function(nm) {
      if (nm %in% verbatim_fields) values[[nm]] else metaUI_escape_bibtex_value(values[[nm]], plain = TRUE)
    }, character(1))
    paste0("@article{", key, ",\n", paste0("  ", names(values), " = {", escaped, "}", collapse = ",\n"), "\n}")
  }, character(1))
}

# One row per distinct reference among the studies selected, in alphabetical order.
metaUI_selected_references <- function(info, studies) {
  rows <- info[info$study %in% as.character(studies), , drop = FALSE]
  doi <- if ("doi" %in% names(rows)) rows$doi else rep(NA_character_, nrow(rows))
  url <- if ("url" %in% names(rows)) rows$url else rep(NA_character_, nrow(rows))
  out <- data.frame(Study = rows$study, Reference = metaUI_study_reference(rows),
    Link = ifelse(!is.na(url), url, ifelse(!is.na(doi), paste0("https://doi.org/", doi), NA_character_)),
    bibtex = metaUI_study_bibtex(rows), stringsAsFactors = FALSE)
  # A study known only by its BibTeX entry still belongs in that download.
  key <- ifelse(nzchar(out$Reference), out$Reference, out$bibtex)
  keep <- !is.na(key) & !duplicated(key)
  out <- out[keep, , drop = FALSE]
  out[order(tolower(key[keep])), , drop = FALSE]
}

# Study rows and outlier details ----

# Effect-list metadata lookup: keeps `label` as plain text (so server-side DataTables search
# and sort operate strictly on study/source names, never button HTML), and returns `ref_title`
# (hover citation) and `details` (popover HTML) for hidden DataTables columns.
# `ids` may be a character vector (one study ID per row) or a list of character vectors
# (for source rows spanning multiple studies, deduplicating by DOI/URL/reference and keeping
# the most complete metadata entry when duplicates exist).
metaUI_study_cells <- function(labels, ids, info, details_html, reference_text) {
  plain <- as.character(labels)
  n <- length(plain)
  if (is.null(info) || !nrow(info) || !n) {
    return(list(label = plain, ref_title = rep("", n), details = rep("", n)))
  }
  if (!is.list(ids)) {
    index <- match(as.character(ids), info$study)
    return(list(
      label = plain,
      ref_title = ifelse(is.na(index), "", as.character(reference_text[index])),
      details = ifelse(is.na(index), "", as.character(details_html[index]))
    ))
  }
  doi_col <- if ("doi" %in% names(info)) tolower(trimws(as.character(info$doi))) else rep(NA_character_, nrow(info))
  url_col <- if ("url" %in% names(info)) trimws(as.character(info$url)) else rep(NA_character_, nrow(info))
  abs_col <- if ("abstract" %in% names(info)) !is.na(info$abstract) & nzchar(trimws(as.character(info$abstract))) else rep(FALSE, nrow(info))
  id_key <- function(h) {
    if (!is.na(doi_col[h]) && nzchar(doi_col[h])) return(paste0("doi:", doi_col[h]))
    if (!is.na(url_col[h]) && nzchar(url_col[h])) return(paste0("url:", url_col[h]))
    if (!is.na(reference_text[h]) && nzchar(trimws(reference_text[h]))) return(paste0("ref:", tolower(trimws(reference_text[h]))))
    paste0("html:", details_html[h])
  }
  ref_title <- rep("", n)
  details <- rep("", n)
  for (i in seq_len(n)) {
    hits <- unique(stats::na.omit(match(as.character(ids[[i]]), info$study)))
    if (!length(hits)) next
    keys <- vapply(hits, id_key, character(1))
    best <- vapply(unique(keys), function(k) {
      grp <- hits[keys == k]
      scores <- as.numeric(abs_col[grp]) * 1e6 + nchar(as.character(details_html[grp]))
      grp[which.max(scores)]
    }, integer(1))
    rt <- as.character(reference_text[best])
    ref_title[i] <- paste(unique(rt[!is.na(rt) & nzchar(rt)]), collapse = " | ")
    details[i] <- paste(as.character(details_html[best]), collapse = '<hr class="metaui-study-sep">')
  }
  list(label = plain, ref_title = ref_title, details = details)
}

# Full details HTML, structured card records, and accessible summary for each outlier effect in Outlier diagnostics.
# Returns list(title, effect_label, tooltip_html, html, summary, records) with one entry per row of `outliers`.
metaUI_outlier_details <- function(outliers, df, scale_label = "Effect size", value_bounds = NULL,
                                   study_info = NULL) {
  n_rows <- nrow(outliers)
  if (!n_rows) {
    return(list(title = character(), effect_label = character(), tooltip_html = character(),
      html = character(), summary = character(), records = list(), mod_keys = character()))
  }
  clean_inline <- function(x) trimws(gsub("[[:space:]]*[\r\n]+[[:space:]]*", " ", as.character(x)))
  esc <- function(x) htmltools::htmlEscape(clean_inline(x))
  shown <- metaUI_show(outliers$metaUI__effect_size, df)
  lower <- metaUI_show(outliers$metaUI__effect_size - stats::qnorm(.975) * outliers$metaUI__se, df)
  upper <- metaUI_show(outliers$metaUI__effect_size + stats::qnorm(.975) * outliers$metaUI__se, df)
  if (!is.null(value_bounds)) {
    lower <- pmin(pmax(lower, value_bounds[1]), value_bounds[2])
    upper <- pmin(pmax(upper, value_bounds[1]), value_bounds[2])
  }
  two <- function(x) metaUI_minus(formatC(x, format = "f", digits = 2))
  z <- outliers$metaUI__es_z
  has_n <- "metaUI__N" %in% names(outliers)
  has_es_label <- "metaUI__es_label" %in% names(outliers)
  has_effect_id <- "metaUI__effect_id" %in% names(outliers)
  has_article <- "metaUI__article_label" %in% names(outliers)
  has_url <- "metaUI__url" %in% names(outliers)
  filter_cols <- grep("^metaUI__filter_", names(outliers), value = TRUE)
  study_counts <- table(as.character(df$metaUI__study_id))
  author_es_label <- metaUI_has_author_es_label(df)
  es_type <- if ("metaUI__es_type" %in% names(df) && nrow(df)) as.character(df$metaUI__es_type[1]) else ""
  tip_scale <- if (es_type %in% c("ZCOR", "COR")) "r" else scale_label
  info_idx <- if (!is.null(study_info) && nrow(study_info)) match(as.character(outliers$metaUI__study_id), study_info$study) else rep(NA_integer_, n_rows)

  # Each study's reference is formatted once, however many of its effects are flagged.
  ref_cache <- new.env(parent = emptyenv())
  ref_html_for <- function(idx) {
    if (is.na(idx)) return("")
    key <- as.character(idx)
    if (is.null(ref_cache[[key]])) ref_cache[[key]] <- metaUI_study_ref_html(study_info, idx, extra_class = "metaui-outlier-ref", allow_empty = FALSE)
    ref_cache[[key]]
  }
  # Moderator names and values are cleaned and escaped a column at a time, not cell by cell.
  mod_keys <- esc(sub("^metaUI__filter_", "", filter_cols))
  mod_vals <- lapply(filter_cols, function(col) {
    v <- outliers[[col]]
    txt <- if (is.numeric(v)) vapply(v, function(x) metaUI_minus(format(round(x, 2), trim = TRUE)), character(1)) else clean_inline(v)
    txt[is.na(v)] <- "(Missing)"
    esc(txt)
  })

  # Text cleaned and escaped a column at a time.
  study_v <- clean_inline(outliers$metaUI__study_id)
  study_esc <- esc(study_v)
  lbl_v <- if (has_es_label) { x <- clean_inline(outliers$metaUI__es_label); x[is.na(outliers$metaUI__es_label)] <- ""; x } else rep("", n_rows)
  id_v <- if (has_effect_id) { x <- clean_inline(outliers$metaUI__effect_id); x[is.na(outliers$metaUI__effect_id)] <- ""; x } else rep("", n_rows)
  src_v <- if (has_article) { x <- clean_inline(outliers$metaUI__article_label); x[is.na(outliers$metaUI__article_label)] <- ""; x } else rep("", n_rows)
  n_v <- if (has_n) vapply(outliers$metaUI__N, function(x) if (is.finite(x)) format(round(x, 1), big.mark = ",", trim = TRUE) else "", character(1)) else rep("", n_rows)
  es_txt_v <- paste0(two(shown), " [", two(lower), ", ", two(upper), "]")
  z_txt_v <- two(z)
  es_txt_esc <- esc(es_txt_v)
  z_txt_esc <- esc(z_txt_v)
  n_esc <- esc(n_v)
  tip_scale_esc <- esc(tip_scale)
  scale_ci_esc <- esc(paste0(scale_label, " [95% CI]"))
  scale_label_esc <- esc(scale_label)

  titles <- character(n_rows)
  effect_labels <- character(n_rows)
  tooltips <- character(n_rows)
  htmls <- character(n_rows)
  summaries <- character(n_rows)
  records <- vector("list", n_rows)
  for (i in seq_len(n_rows)) {
    study_raw <- as.character(outliers$metaUI__study_id[i])
    study <- study_v[i]
    raw_lbl <- lbl_v[i]
    multi_study <- isTRUE(study_counts[[study_raw]] > 1L)
    if (author_es_label && nzchar(raw_lbl)) {
      # Author-supplied es_label: always prefix with "Effect: " so it never reads as a bare number after a dash.
      es_title_lbl <- paste0("Effect: ", raw_lbl)
      es_row_lbl <- raw_lbl
      es_tip_lbl <- es_title_lbl
    } else {
      show_num <- if (nzchar(raw_lbl)) {
        if (multi_study || !identical(raw_lbl, "1")) raw_lbl else ""
      } else if (multi_study && nzchar(id_v[i])) {
        id_v[i]
      } else ""
      if (nzchar(show_num)) {
        es_title_lbl <- paste("effect", show_num)
        es_row_lbl <- es_title_lbl
        es_tip_lbl <- es_title_lbl
      } else {
        es_title_lbl <- ""
        es_row_lbl <- ""
        es_tip_lbl <- ""
      }
    }
    effect_labels[i] <- es_tip_lbl
    src_lbl <- src_v[i]
    n_val <- n_v[i]
    es_txt <- es_txt_v[i]
    z_txt <- z_txt_v[i]

    titles[i] <- if (nzchar(es_title_lbl)) paste0(study, " \u2014 ", es_title_lbl) else study
    summaries[i] <- paste0(titles[i], ": ", es_txt,
      if (nzchar(n_val)) paste0(", N = ", n_val) else "", ", z = ", z_txt)

    stat_html <- paste0(tip_scale_esc, " = ", es_txt_esc[i],
      if (nzchar(n_val)) paste0(" &middot; <i>N</i> = ", n_esc[i]) else "")

    tooltips[i] <- paste0(
      '<div class="metaui-outlier-tip-study">', study_esc[i], "</div>",
      if (nzchar(es_tip_lbl)) paste0('<div class="metaui-outlier-tip-effect">', esc(es_tip_lbl), "</div>") else "",
      '<div class="metaui-outlier-tip-stat">', stat_html, "</div>"
    )

    core_items <- c(
      paste0("<dt>Study</dt><dd>", study_esc[i], "</dd>"),
      if (nzchar(es_row_lbl)) paste0("<dt>Effect</dt><dd>", esc(es_row_lbl), "</dd>"),
      paste0("<dt>", scale_label_esc, " [95% CI]</dt><dd>", es_txt_esc[i], "</dd>"),
      paste0("<dt><i>z</i>-score</dt><dd>", z_txt_esc[i], "</dd>"),
      if (nzchar(n_val)) paste0("<dt><i>N</i></dt><dd>", n_esc[i], "</dd>")
    )
    mod_row <- if (length(filter_cols)) vapply(mod_vals, `[`, character(1), i) else character()
    mod_items <- if (length(mod_row)) paste0("<dt>", mod_keys, "</dt><dd>", mod_row, "</dd>") else character()

    ref_block <- ref_html_for(info_idx[i])
    if (!nzchar(ref_block)) {
      url_val <- if (has_url && !is.na(outliers$metaUI__url[i]) && grepl("^https?://", as.character(outliers$metaUI__url[i]), ignore.case = TRUE)) as.character(outliers$metaUI__url[i]) else ""
      if (nzchar(src_lbl) || nzchar(url_val)) {
        cite_inner <- paste0(
          if (nzchar(src_lbl)) esc(src_lbl),
          if (nzchar(src_lbl) && nzchar(url_val)) " \u00b7 ",
          if (nzchar(url_val)) metaUI_link_html(url_val)
        )
        ref_block <- paste0('<p class="metaui-study-ref metaui-outlier-ref"><span class="metaui-study-cite">',
          cite_inner, '</span> <button type="button" class="metaui-copy-ref" aria-label="Copy reference" title="Copy reference">',
          metaUI_copy_icon, '</button><span class="metaui-copy-status" role="status"></span></p>')
      }
    }

    htmls[i] <- paste0(
      '<div class="metaui-outlier-card">',
      if (nzchar(ref_block)) ref_block else "",
      '<dl class="metaui-outlier-dl">', paste(core_items, collapse = ""), "</dl>",
      if (length(mod_items)) paste0('<h5 class="metaui-outlier-sub">Moderators</h5><dl class="metaui-outlier-dl metaui-outlier-mods">', paste(mod_items, collapse = ""), "</dl>") else "",
      "</div>"
    )
    records[[i]] <- list(
      i = i - 1L,
      study = study_esc[i],
      effect = if (nzchar(es_row_lbl)) esc(es_row_lbl) else "",
      stat = stat_html,
      scale_label = scale_ci_esc,
      es_ci = es_txt_esc[i],
      z = z_txt_esc[i],
      n = if (nzchar(n_val)) n_esc[i] else "",
      ref_html = ref_block,
      mods = mod_row,
      title = titles[i],
      summary = summaries[i]
    )
  }
  list(title = titles, effect_label = effect_labels, tooltip_html = tooltips, html = htmls, summary = summaries, records = records,
    mod_keys = mod_keys)
}

# Interactive outlier plot ----

# Interactive SVG distribution histogram + stacked 1.5-IQR outlier dot strip + embedded JSON payload.
# Pairs with the responsive Option A (right panel) / Option F (in-plot readout + card) controller in metaui.js.
# `details` may be passed when the caller already has metaUI_outlier_details() for the same
# outliers (the effects beyond 1.5 IQR, sorted by effect size), so they are not built twice.
metaUI_outlier_plot_html <- function(df, scale_label = "Effect size", ratio_scale = FALSE,
                                     value_bounds = NULL, study_info = NULL, details = NULL) {
  effects <- df$metaUI__effect_size
  finite <- is.finite(effects)
  if (!nrow(df) || !any(finite)) return("")
  df <- df[finite, , drop = FALSE]
  effects <- effects[finite]
  qs <- stats::quantile(effects, c(.25, .5, .75))
  bounds <- c(qs[[1]] - 1.5 * diff(qs[c(1, 3)]), qs[[3]] + 1.5 * diff(qs[c(1, 3)]))
  outliers <- df[effects < bounds[1] | effects > bounds[2], , drop = FALSE]
  if (nrow(outliers)) outliers <- outliers[order(outliers$metaUI__effect_size), , drop = FALSE]
  if (is.null(details) || length(details$title) != nrow(outliers)) details <- metaUI_outlier_details(outliers, df, scale_label = scale_label,
    value_bounds = value_bounds, study_info = study_info)
  if (!ratio_scale) {
    effects <- metaUI_show(effects, df)
    qs[] <- metaUI_show(qs, df)
    if (nrow(outliers)) outliers$metaUI__effect_size <- metaUI_show(outliers$metaUI__effect_size, df)
  }
  as_read <- function(x) if (ratio_scale) exp(x) else x

  breaks <- pretty(effects, n = 24)
  if (length(breaks) < 2L) breaks <- c(min(effects) - 0.5, max(effects) + 0.5)
  counts <- graphics::hist(effects, breaks = breaks, plot = FALSE)$counts
  span <- range(breaks)
  if (diff(span) <= 0) span <- span + c(-0.5, 0.5)
  span <- span + c(-1, 1) * diff(span) * .02
  ticks <- if (ratio_scale) log(metaUI_ratio_ticks(span, 6)) else pretty(span, 6)
  ticks <- ticks[ticks >= span[1] & ticks <= span[2]]
  if (!length(ticks)) ticks <- pretty(span, 4)
  tick_digits <- if (length(ticks) >= 2L) max(0L, ceiling(-log10(diff(ticks)[1] * (1 + 1e-9)))) else 2L
  tick_text <- if (ratio_scale) metaUI_tick_labels(exp(ticks)) else metaUI_minus(formatC(ticks, format = "f", digits = tick_digits))

  top <- max(pretty(c(0, max(counts)), 5))
  if (!is.finite(top) || top <= 0) top <- max(1, max(counts))
  y_ticks <- unique(floor(pretty(c(0, top), 5)))
  y_ticks <- y_ticks[y_ticks >= 0 & y_ticks <= top]
  strip <- top * 1.13

  n_out <- nrow(outliers)
  outlier_x <- if (n_out) outliers$metaUI__effect_size else numeric()
  outlier_y <- rep(strip, n_out)
  if (n_out > 1L) {
    x_tol <- diff(span) * 0.015
    y_step <- top * 0.055
    # outlier_x is sorted ascending, so only the rightmost placed x on each stack level can collide.
    last_x <- numeric()
    for (i in seq_len(n_out)) {
      xi <- outlier_x[i]
      lvl <- 0L
      while (lvl < length(last_x) && (xi - last_x[lvl + 1L]) <= x_tol) {
        lvl <- lvl + 1L
      }
      last_x[lvl + 1L] <- xi
      outlier_y[i] <- strip + lvl * y_step
    }
  }
  y_upper <- max(top * 1.3, if (n_out) max(outlier_y) + top * 0.12 else 0)

  # Phones show this 760-unit drawing at about half size with larger text (metaui.css), so the
  # margins leave room for that text beside and below the plot.
  W <- 760
  H <- 408
  # About 13 units per digit at the largest phone text (23 units), plus room for the rotated title.
  ml <- 30 + 13 * max(nchar(as.character(y_ticks)))
  mr <- 12
  mt <- 8
  mb <- 56
  PW <- W - ml - mr
  PH <- H - mt - mb
  sx <- function(v) ml + (v - span[1]) / (span[2] - span[1]) * PW
  sy <- function(v) mt + (1 - v / y_upper) * PH
  fmt2 <- function(v) sprintf("%.2f", v)

  y_step_px <- if (n_out > 1L) (top * 0.055 / y_upper) * PH else 12
  dot_r <- if (y_step_px < 7.5) max(2.75, 0.45 * y_step_px) else 4

  svg_label <- gsub("<i>(.*?)</i>", '<tspan font-style="italic">\\1</tspan>', metaUI_label_html(scale_label), perl = TRUE)
  esc <- function(x) htmltools::htmlEscape(as.character(x))

  bar_x <- (breaks[-1] + breaks[-length(breaks)]) / 2
  bar_w_px <- diff(breaks) / diff(span) * PW
  bars_svg <- paste0(
    vapply(seq_along(counts), function(k) {
      if (counts[k] <= 0) return("")
      paste0('<rect class="metaui-dist-bar" x="', fmt2(sx(bar_x[k]) - bar_w_px[k] / 2),
        '" y="', fmt2(sy(counts[k])), '" width="', fmt2(bar_w_px[k]),
        '" height="', fmt2(sy(0) - sy(counts[k])), '"/>')
    }, character(1)),
    collapse = ""
  )
  grid_svg <- paste0(
    vapply(y_ticks, function(v) {
      paste0('<line class="metaui-dist-grid" x1="', ml, '" x2="', W - mr,
        '" y1="', fmt2(sy(v)), '" y2="', fmt2(sy(v)), '"/>',
        '<text x="', ml - 5, '" y="', fmt2(sy(v) + 4.5), '" text-anchor="end">', esc(v), "</text>")
    }, character(1)),
    collapse = ""
  )
  xticks_svg <- paste0(
    vapply(seq_along(ticks), function(k) {
      tx <- fmt2(sx(ticks[k]))
      paste0('<line class="metaui-dist-axis" x1="', tx, '" x2="', tx,
        '" y1="', fmt2(sy(0)), '" y2="', fmt2(sy(0) + 3), '"/>',
        '<text class="metaui-dist-xtick" x="', tx, '" y="', fmt2(sy(0) + 16.5), '" text-anchor="middle">', esc(tick_text[k]), "</text>")
    }, character(1)),
    collapse = ""
  )
  zero_svg <- if (0 >= span[1] && 0 <= span[2]) {
    paste0('<line class="metaui-dist-zero" x1="', fmt2(sx(0)), '" x2="', fmt2(sx(0)),
      '" y1="', fmt2(sy(0)), '" y2="', fmt2(sy(top * 1.05)), '"/>')
  } else ""

  strip_y <- sy(strip)
  med_x <- max(ml + 75, min(W - mr - 75, sx(qs[[2]])))
  med_value <- metaUI_minus(round_(as_read(qs[[2]]), 2))
  med_label <- paste0("middle 50%, median ", med_value)
  left_fence <- if (n_out && any(outlier_x < qs[[1]])) {
    paste0('<text class="metaui-dist-fence" x="', fmt2(max(ml + 8, sx(min(outlier_x)))),
      '" y="', fmt2(strip_y + 22), '" text-anchor="start">beyond 1.5 IQR</text>')
  } else ""
  right_fence <- if (n_out && any(outlier_x > qs[[3]])) {
    paste0('<text class="metaui-dist-fence" x="', fmt2(min(W - mr, sx(max(outlier_x)))),
      '" y="', fmt2(strip_y + 22), '" text-anchor="end">beyond 1.5 IQR</text>')
  } else ""

  dots_svg <- ""
  pts_json <- list()
  if (n_out) {
    dx_px <- sx(outlier_x)
    dy_px <- sy(outlier_y)
    dots_svg <- paste0(
      vapply(seq_len(n_out), function(i) {
        paste0('<circle class="metaui-dist-dot" data-i="', i - 1L, '" cx="', fmt2(dx_px[i]),
          '" cy="', fmt2(dy_px[i]), '" r="', fmt2(dot_r), '"/>')
      }, character(1)),
      collapse = ""
    )
    # One row per dot; a data frame encodes far faster than a list of records. Moderator
    # names are sent once (modKeys), and each dot carries its values in the same order.
    recs <- details$records
    field <- function(name) vapply(recs, function(r) as.character(r[[name]]), character(1))
    pts_json <- data.frame(i = seq_len(n_out) - 1L, study = field("study"), effect = field("effect"), stat = field("stat"),
      scale_label = field("scale_label"), es_ci = field("es_ci"), z = field("z"), n = field("n"), ref_html = field("ref_html"),
      title = field("title"), summary = field("summary"), x = round(dx_px, 2), y = round(dy_px, 2), stringsAsFactors = FALSE)
    pts_json$mods <- lapply(recs, function(r) I(r$mods))
  }

  payload <- list(
    n = n_out,
    w = W,
    h = H,
    ml = ml,
    mr = mr,
    stripY = round(strip_y, 2),
    dotR = round(dot_r, 2),
    modKeys = I(details$mod_keys),
    points = pts_json
  )
  json_txt <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
  # Escape '<' and '>' as JSON unicode escapes so '</script>', '<!--', and '-->' cannot
  # break out of the script element while keeping the payload strictly valid RFC 8259 JSON.
  json_txt <- gsub("<", "\\u003c", json_txt, fixed = TRUE)
  json_txt <- gsub(">", "\\u003e", json_txt, fixed = TRUE)

  svg_html <- paste0(
    '<svg class="metaui-dist-svg" viewBox="0 0 ', W, " ", H, '" aria-hidden="true">',
    '<g class="metaui-dist-histo">',
    grid_svg, bars_svg,
    '<line class="metaui-dist-axis" x1="', ml, '" x2="', W - mr, '" y1="', fmt2(sy(0)), '" y2="', fmt2(sy(0)), '"/>',
    xticks_svg,
    '<text class="metaui-dist-ttl" x="', fmt2(ml + PW / 2), '" y="', H - 9, '" text-anchor="middle">', svg_label, "</text>",
    '<text class="metaui-dist-ttl" transform="translate(16 ', fmt2(mt + PH / 2), ') rotate(-90)" text-anchor="middle">Effects</text>',
    zero_svg,
    "</g>",
    '<g class="metaui-dist-box">',
    '<line class="metaui-dist-iqr" x1="', fmt2(sx(qs[[1]])), '" x2="', fmt2(sx(qs[[3]])), '" y1="', fmt2(strip_y), '" y2="', fmt2(strip_y), '"/>',
    '<line class="metaui-dist-med" x1="', fmt2(sx(qs[[2]])), '" x2="', fmt2(sx(qs[[2]])), '" y1="', fmt2(sy(strip - top * .03)), '" y2="', fmt2(sy(strip + top * .03)), '"/>',
    # Phones show the short label, which keeps clear of the outlier dots at the larger text size.
    '<text class="metaui-dist-med-long" x="', fmt2(med_x), '" y="', fmt2(strip_y - 13.5), '" text-anchor="middle">', esc(med_label), "</text>",
    '<text class="metaui-dist-med-short" x="', fmt2(max(ml + 70, min(W - mr - 70, sx(qs[[2]])))), '" y="', fmt2(strip_y - 13.5), '" text-anchor="middle">median ', esc(med_value), "</text>",
    left_fence, right_fence,
    "</g>",
    '<g class="metaui-dist-dots">', dots_svg, "</g>",
    '<circle class="metaui-dist-sel-halo" r="', fmt2(dot_r + 3), '" visibility="hidden"/>',
    '<circle class="metaui-dist-dot is-sel metaui-dist-sel-dot" r="', fmt2(dot_r + 0.5), '" visibility="hidden" pointer-events="none"/>',
    '<circle class="metaui-dist-ring metaui-dist-sel-ring" r="', fmt2(dot_r + 4), '" visibility="hidden"/>',
    '<circle class="metaui-dist-ring metaui-dist-hov-ring" r="', fmt2(dot_r + 2.75), '" visibility="hidden"/>',
    "</svg>"
  )

  aria_lbl <- if (n_out > 0L) {
    paste0("Distribution of effect sizes. Dots mark ", n_out, if (n_out == 1L) " effect" else " effects",
      " beyond 1.5 IQR; use Left and Right arrow keys to step through them, Enter to keep open, and Escape to close.")
  } else {
    "Distribution of effect sizes. No effects lie beyond 1.5 IQR."
  }
  legend_html <- if (n_out > 0L) {
    paste0(
      '<p class="metaui-dist-legend">',
      '<span><i class="metaui-leg-dot"></i>unviewed</span>',
      '<span><i class="metaui-leg-dot is-v"></i>viewed</span>',
      '<span><i class="metaui-leg-dot is-s"></i>selected</span>',
      "</p>"
    )
  } else ""

  paste0(
    '<div class="metaui-dist-root" data-n="', n_out, '" data-w="', W, '" data-h="', H,
    '" data-ml="', ml, '" data-mr="', mr, '" data-strip-y="', fmt2(strip_y), '">',
    '<div class="metaui-dist-plot" id="metaui-dist-plot"',
    if (n_out > 0L) ' tabindex="0"' else "",
    ' role="group" aria-label="', htmltools::htmlEscape(aria_lbl, attribute = TRUE), '">',
    '<div class="metaui-outlier-readout" aria-hidden="true" hidden></div>',
    '<div class="metaui-dist-stage">', svg_html, "</div>",
    '<div class="metaui-ocard metaui-outlier-stage-card" data-overlay="1" data-card="1" hidden></div>',
    "</div>",
    '<div class="sr-only metaui-dist-live" aria-live="polite" aria-atomic="true"></div>',
    legend_html,
    '<script type="application/json" class="metaui-outlier-data">', json_txt, "</script>",
    "</div>"
  )
}

# Author preview notes ----

# Notes for authors. metaUI::preview_app() sets this option while it runs the app; published
# apps never have it, so these functions then return nothing.
metaUI_author_items <- function() getOption("metaUI.author")$items

# Author notes mark code with backticks, as in R documentation.
metaUI_author_html <- function(text) htmltools::HTML(gsub("`([^`]+)`", "<code>\\1</code>", htmltools::htmlEscape(text)))

# The list above the results, with the switch that shows where each text is set.
metaUI_author_panel <- function() {
  if (is.null(getOption("metaUI.author"))) return(NULL)
  items <- metaUI_author_items()
  level <- vapply(items, function(i) if (is.null(i$level)) "check" else i$level, character(1))
  group <- function(which, title) if (any(level == which)) htmltools::tagList(htmltools::tags$h4(title),
    htmltools::tags$ul(lapply(items[level == which], function(i) htmltools::tags$li(metaUI_author_html(i$text)))))
  # Closed, so that each tab's results stay in view; notes beside the parts concerned remain.
  htmltools::tags$details(class = "metaui-author-panel",
    htmltools::tags$summary(if (any(level == "check")) paste0("Author preview: ", sum(level == "check"), if (sum(level == "check") == 1L) " point" else " points",
      " to check before publishing (open for the list)") else "Author preview: nothing to check before publishing"),
    htmltools::tags$p(class = "metaui-note", "Only metaUI::preview_app() shows these notes, here and beside the parts of the app concerned; the published app does not."),
    group("check", "Before publishing, check"), group("consider", "Worth considering"),
    htmltools::tags$label(class = "metaui-author-switch", htmltools::tags$input(type = "checkbox",
      onchange = "document.body.classList.toggle('metaui-show-edit', this.checked)"), "Show where each text is set"))
}

# The notes that belong at one place in the app.
metaUI_author_note <- function(where) {
  items <- Filter(function(i) where %in% unlist(i$where), metaUI_author_items())
  if (!length(items)) return(NULL)
  htmltools::div(class = "metaui-author-note", lapply(items, function(i) htmltools::tags$p(htmltools::tags$b("Author: "), metaUI_author_html(i$text))))
}

# Where an author-set text is changed; shown by the switch in the author panel.
metaUI_author_tag <- function(text) {
  if (is.null(getOption("metaUI.author"))) return(NULL)
  htmltools::tags$span(class = "metaui-author-tag", metaUI_author_html(text))
}

# The fix for a model row that is not estimated because the authors set no direction (HTML).
metaUI_author_reason <- function(reason) {
  if (is.null(getOption("metaUI.author")) || is.null(reason) || is.na(reason) || !nzchar(reason)) return("")
  if (identical(reason, "Requires explicit positive or negative effect direction"))
    return(as.character(htmltools::span(class = "metaui-author-inline", htmltools::tags$b("Author: "),
      metaUI_author_html("set `direction = \"positive\"` or `\"negative\"` in `prepare_data()` if your hypothesis predicts it."))))
  # Visitors read plain words; authors also see the message as it was recorded (from R or from metaUI's checks).
  as.character(htmltools::span(class = "metaui-author-inline", htmltools::tags$b("Author: "), paste0("original message: \u201c", reason, "\u201d")))
}
