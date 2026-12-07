#' Choose a generated app's design
#'
#' Create settings for [generate_shiny()] or [design_app()]. For `accent`, you
#' can pass one of the curated preset names (`"forest"`, `"teal"`, `"blue"`,
#' `"navy"`, `"plum"`, `"burgundy"`, `"terracotta"`, or `"slate"`), an opaque
#' six- or three-digit hex colour (such as `"#69429A"` or `"#257"`), or any
#' named R colour from [grDevices::colors()] (such as `"steelblue4"` or
#' `"firebrick"`). `background`, `surface` and `text` accept opaque hex colours
#' or named R colours.
#'
#' Text and accent colours must have at least 4.5:1 WCAG contrast against the
#' page, panels and derived tints. When a colour falls short, `app_design()`
#' stops and suggests the nearest accessible shade of the same hue. When the
#' default light canvas (`background = "#FFFFFF"`, `surface = "#FFFFFF"`,
#' `text = "#1A2530"`) is kept, generated apps also derive a matching
#' WCAG-accessible dark-mode colour ramp so automatic dark mode continues to
#' work in both the interface and plots.
#'
#' The three curated typography choices (`"source"`, `"sans"`, and `"editorial"`)
#' use the open-licensed Source Sans 3 and Source Serif 4 fonts that ship inside
#' each app, keeping controls and numeric tables compact on phones. The device
#' fonts (`"system"`, `"arial"`, `"verdana"`, `"georgia"`) come from each
#' visitor's device, use fallbacks and may be substituted on other platforms.
#' @param accent Main colour for actions, links and primary estimates: a preset
#'   name (`"forest"`, `"teal"`, `"blue"`, `"navy"`, `"plum"`, `"burgundy"`,
#'   `"terracotta"`, `"slate"`), hex colour (`"#RRGGBB"` or `"#RGB"`), or R
#'   colour name.
#' @param background Page background colour (hex or R colour name).
#' @param surface Panel background colour (hex or R colour name).
#' @param text Main text colour (hex or R colour name).
#' @param font One of the curated bundled pairings (`"source"`, `"sans"`,
#'   `"editorial"`) or device fonts (`"system"`, `"arial"`, `"verdana"`,
#'   `"georgia"`).
#' @param text_size Base interface text size in pixels, from 14 to 20.
#' @param spacing `comfortable` or `compact`.
#' @param radius Corner radius of buttons and fields in pixels, from 0 to 16.
#' @return A named list of validated design settings with normalised uppercase
#'   six-digit hex colours.
#' @export
#' @examples
#' design <- app_design(accent = "burgundy", font = "georgia", radius = 4)
#' # Shortcut for changing only the main colour:
#' # generate_shiny(dataset, "My analysis", design = "plum")
#' # generate_shiny(dataset, "My analysis", design = "steelblue4")
app_design <- function(accent = "#1D5C48", background = "#FFFFFF",
                       surface = "#FFFFFF", text = "#1A2530",
                       font = "source", text_size = 16,
                       spacing = "comfortable", radius = 3) {
  raw <- list(accent = accent, background = background, surface = surface, text = text)
  colours <- lapply(names(raw), function(key) design_resolve_colour(raw[[key]], key, allow_preset = key == "accent"))
  names(colours) <- names(raw)
  ratios <- design_contrasts(colours)
  if (any(ratios < 4.5)) {
    failing <- which.min(ratios)
    label <- names(ratios)[failing]
    key <- sub(" against .*$", "", label)
    suggestion <- design_suggest_colour(colours, key)
    hint <- if (!is.null(suggestion)) paste0(" Try ", key, ' = "', suggestion, '" (nearest accessible shade)') else ""
    presets <- if (key == "accent") paste0(if (nzchar(hint)) ", or choose a preset: " else " Choose a preset: ", paste(names(design_palettes()), collapse = ", ")) else ""
    suffix <- if (nzchar(hint) || nzchar(presets)) paste0(hint, presets, ".") else ""
    stop(label, " needs at least 4.5:1 contrast (currently ", round(ratios[failing], 2), ":1).", suffix)
  }
  if (!is.character(font) || length(font) != 1L || is.na(font) || !font %in% names(design_fonts()))
    stop("font must be source, sans, editorial, system, arial, verdana or georgia.")
  if (!is.character(spacing) || length(spacing) != 1L || is.na(spacing) || !spacing %in% c("comfortable", "compact"))
    stop("spacing must be comfortable or compact.")
  for (key in c("text_size", "radius")) {
    value <- get(key)
    bounds <- if (key == "text_size") c(14, 20) else c(0, 16)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) || !is.finite(value) || value < bounds[1] || value > bounds[2])
      stop(key, " must be a finite number from ", bounds[1], " to ", bounds[2], ".")
  }
  c(colours, list(font = font, text_size = as.numeric(text_size), spacing = spacing, radius = as.numeric(radius)))
}

design_fonts <- function() c(
  source = '"metaUI Sans", "Segoe UI", system-ui, -apple-system, Roboto, Arial, sans-serif',
  sans = '"metaUI Sans", "Segoe UI", system-ui, -apple-system, Roboto, Arial, sans-serif',
  editorial = '"metaUI Sans", "Segoe UI", system-ui, -apple-system, Roboto, Arial, sans-serif',
  system = 'system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, Arial, sans-serif',
  arial = 'Arial, Helvetica, "Liberation Sans", sans-serif',
  verdana = 'Verdana, Geneva, "DejaVu Sans", sans-serif',
  georgia = 'Georgia, "Times New Roman", "Liberation Serif", serif'
)

design_palettes <- function() lapply(c(
  forest = "#1D5C48",
  teal = "#096B74",
  blue = "#235A97",
  navy = "#2B3F7C",
  plum = "#69429A",
  burgundy = "#8E2944",
  terracotta = "#9E441E",
  slate = "#3D5266"
), function(accent)
  list(accent = accent, background = "#FFFFFF", surface = "#FFFFFF", text = "#1A2530"))

design_resolve_colour <- function(value, key, allow_preset = FALSE) {
  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    stop(key, " must be a colour string (hex such as #096B74 or #257, an R colour name",
      if (allow_preset) paste0(", or a preset: ", paste(names(design_palettes()), collapse = ", ")) else "", ").")
  }
  v <- trimws(value)
  if (!nzchar(v)) {
    stop(key, " must be a nonempty colour string.")
  }
  low <- tolower(v)
  if (allow_preset) {
    palettes <- design_palettes()
    if (low %in% names(palettes)) return(palettes[[low]]$accent)
  }
  if (grepl("^#[0-9a-fA-F]{6}$", v)) return(toupper(v))
  if (grepl("^#[0-9a-fA-F]{3}$", v)) {
    chars <- strsplit(substring(v, 2L), "")[[1L]]
    return(toupper(paste0("#", paste0(chars, chars, collapse = ""))))
  }
  if (low %in% grDevices::colors()) {
    rgb <- as.numeric(grDevices::col2rgb(low))
    return(toupper(grDevices::rgb(rgb[1L], rgb[2L], rgb[3L], maxColorValue = 255)))
  }
  if (grepl("^#[0-9a-fA-F]{4}$|^#[0-9a-fA-F]{8}$", v) || low == "transparent") {
    stop(key, " must be an opaque colour without transparency (six- or three-digit hex, or a named R colour).")
  }
  stop(key, ' ("', v, '") is not a recognised colour. Use a hex colour (such as #096B74 or #257), an R colour name (such as "steelblue4")',
    if (allow_preset) paste0(", or a preset: ", paste(names(design_palettes()), collapse = ", ")) else "", ".")
}

design_palette_name <- function(design) {
  palettes <- design_palettes()
  matches <- vapply(palettes, function(palette) identical(unlist(design[names(palette)]), unlist(palette)), logical(1))
  if (any(matches)) names(palettes)[which(matches)[1]] else "custom"
}

design_contrast <- function(a, b) {
  luminance <- function(x) {
    rgb <- as.numeric(grDevices::col2rgb(x)) / 255
    sum(ifelse(rgb <= .04045, rgb / 12.92, ((rgb + .055) / 1.055)^2.4) * c(.2126, .7152, .0722))
  }
  values <- sort(c(luminance(a), luminance(b)))
  (values[2] + .05) / (values[1] + .05)
}

design_mix <- function(a, b, weight) {
  rgb <- grDevices::col2rgb(a) * weight + grDevices::col2rgb(b) * (1 - weight)
  toupper(grDevices::rgb(rgb[1], rgb[2], rgb[3], maxColorValue = 255))
}

design_rgb_to_hsl <- function(hex) {
  rgb <- as.numeric(grDevices::col2rgb(hex)) / 255
  mx <- max(rgb); mn <- min(rgb); l <- (mx + mn) / 2
  if (mx == mn) return(c(h = 0, s = 0, l = l))
  d <- mx - mn
  s <- if (l > 0.5) d / (2 - mx - mn) else d / (mx + mn)
  h <- if (mx == rgb[1L]) (rgb[2L] - rgb[3L]) / d + (if (rgb[2L] < rgb[3L]) 6 else 0)
       else if (mx == rgb[2L]) (rgb[3L] - rgb[1L]) / d + 2
       else (rgb[1L] - rgb[2L]) / d + 4
  c(h = (h / 6) %% 1, s = s, l = l)
}

design_hsl_to_hex <- function(h, s, l) {
  h <- h %% 1; s <- max(0, min(1, s)); l <- max(0, min(1, l))
  if (s == 0) {
    v <- round(l * 255)
    return(toupper(grDevices::rgb(v, v, v, maxColorValue = 255)))
  }
  q <- if (l < 0.5) l * (1 + s) else l + s - l * s
  p <- 2 * l - q
  hue2rgb <- function(t) {
    t <- t %% 1
    if (t < 1 / 6) return(p + (q - p) * 6 * t)
    if (t < 1 / 2) return(q)
    if (t < 2 / 3) return(p + (q - p) * (2 / 3 - t) * 6)
    p
  }
  toupper(grDevices::rgb(hue2rgb(h + 1 / 3), hue2rgb(h), hue2rgb(h - 1 / 3)))
}

design_contrasts <- function(colours) {
  bases <- c(surface = colours$surface, background = colours$background,
    `panel tint` = design_mix(colours$accent, colours$surface, .10),
    `table shading` = design_mix(colours$text, colours$surface, .08))
  values <- unlist(lapply(c("text", "accent"), function(key) {
    stats::setNames(vapply(bases, function(base) design_contrast(colours[[key]], base), numeric(1)), paste(key, "against", names(bases)))
  }))
  values
}

# Find the nearest shade (same hue and saturation, minimally adjusted lightness)
# that satisfies >= 4.5:1 contrast for `key` against the current surfaces.
design_suggest_colour <- function(colours, key) {
  hsl <- design_rgb_to_hsl(colours[[key]])
  passes <- function(hex) {
    cand <- colours
    cand[[key]] <- hex
    r <- design_contrasts(cand)
    own <- r[startsWith(names(r), paste0(key, " against "))]
    derived <- if (key == "accent") r[["text against panel tint"]] else r[["accent against table shading"]]
    all(own >= 4.5) && (is.na(derived) || derived >= 4.5 || design_contrasts(colours)[[if (key == "accent") "text against surface" else "accent against surface"]] < 4.5)
  }
  candidates <- list()
  # Search darker (for light surfaces)
  if (passes(design_hsl_to_hex(hsl[["h"]], hsl[["s"]], 0))) {
    lo <- 0; hi <- hsl[["l"]]
    for (i in seq_len(20L)) {
      mid <- (lo + hi) / 2
      if (passes(design_hsl_to_hex(hsl[["h"]], hsl[["s"]], mid))) lo <- mid else hi <- mid
    }
    hex <- design_hsl_to_hex(hsl[["h"]], hsl[["s"]], lo)
    if (passes(hex)) candidates[[length(candidates) + 1L]] <- list(hex = hex, dist = abs(hsl[["l"]] - lo))
  }
  # Search lighter (for dark surfaces)
  if (passes(design_hsl_to_hex(hsl[["h"]], hsl[["s"]], 1))) {
    lo <- hsl[["l"]]; hi <- 1
    for (i in seq_len(20L)) {
      mid <- (lo + hi) / 2
      if (passes(design_hsl_to_hex(hsl[["h"]], hsl[["s"]], mid))) hi <- mid else lo <- mid
    }
    hex <- design_hsl_to_hex(hsl[["h"]], hsl[["s"]], hi)
    if (passes(hex)) candidates[[length(candidates) + 1L]] <- list(hex = hex, dist = abs(hi - hsl[["l"]]))
  }
  if (!length(candidates)) return(NULL)
  candidates[[which.min(vapply(candidates, `[[`, numeric(1), "dist"))]]$hex
}

# Designs that keep the default light canvas support automatic dark mode.
design_supports_dark <- function(design) {
  d <- validate_design(design)
  identical(d$background, "#FFFFFF") && identical(d$surface, "#FFFFFF") && identical(d$text, "#1A2530")
}

# Derive a lightened, saturation-moderated dark-mode accent from a light-mode accent.
# Targets >= 6.8:1 against the dark panel (#23292F), guaranteeing >= 4.5:1 across
# all dark surfaces, dark tints, and dark-ink buttons.
design_dark_accent <- function(hex, panel = "#23292F", target = 6.8) {
  hex <- toupper(hex)
  # Hand-tuned dark-mode accents for presets where a small hue/chroma nudge improves separation.
  preset_dark <- c(
    "#1D5C48" = "#6CC4A1", # forest
    "#235A97" = "#7BB8EA", # blue (clearer sky-blue separation from navy and slate)
    "#8E2944" = "#E79CB0"  # burgundy (clearer berry hue separated from terracotta)
  )
  if (hex %in% names(preset_dark)) return(unname(preset_dark[[hex]]))
  hsl <- design_rgb_to_hsl(hex)
  s_dark <- min(0.55, hsl[["s"]] * 0.82)
  lo <- 0.45; hi <- 0.92
  for (i in seq_len(24L)) {
    mid <- (lo + hi) / 2
    cand <- design_hsl_to_hex(hsl[["h"]], s_dark, mid)
    if (design_contrast(cand, panel) >= target) hi <- mid else lo <- mid
  }
  design_hsl_to_hex(hsl[["h"]], s_dark, hi)
}

design_dark_tokens <- function(accent) {
  accent <- toupper(accent)
  is_default <- identical(accent, "#1D5C48")
  dark_accent <- design_dark_accent(accent)
  dark_hover <- if (is_default) "#94D7BC" else design_mix(dark_accent, "#FFFFFF", .72)
  dark_tint <- if (is_default) "#1D3129" else design_mix(dark_accent, "#191C20", .15)
  dark_button <- if (is_default) "#0F1D17" else {
    tinted <- design_mix(dark_accent, "#0A0D10", .12)
    if (design_contrast(dark_accent, tinted) >= 4.5) tinted
    else if (design_contrast(dark_accent, "#000000") >= design_contrast(dark_accent, "#FFFFFF")) "#000000"
    else "#FFFFFF"
  }
  c(
    ink = "#E3E7EA",
    slate = "#A1ACB6",
    accent = dark_accent,
    background = "#191C20",
    panel = "#23292F",
    attention = dark_accent,
    `attention-bg` = design_mix(dark_accent, "#191C20", .11),
    rule = "#353D45",
    surface = "#1F2429",
    tint = dark_tint,
    bars = "#5F6A75",
    hover = dark_hover,
    button = dark_button,
    `edge-shade` = "rgba(0, 0, 0, .6)"
  )
}

validate_design <- function(design) {
  if (is.null(design)) return(app_design())
  if (is.character(design) && length(design) == 1L && !is.na(design))
    return(app_design(accent = design))
  if (!is.list(design) || (length(design) && (is.null(names(design)) || anyNA(names(design)) || any(!nzchar(names(design))) || anyDuplicated(names(design)))))
    stop("design must be a main colour (preset name, hex colour or R colour name) or a named list from app_design().")
  if (length(setdiff(names(design), names(formals(app_design))))) stop("Unknown design settings: ", paste(setdiff(names(design), names(formals(app_design))), collapse = ", "))
  do.call(app_design, design)
}

# Shared by the helper preview and generated apps. Only validated values enter CSS.
# metaui.css draws everything from these tokens, so overriding them restyles the app.
design_css <- function(design) {
  d <- validate_design(design)
  serif <- if (d$font %in% c("source", "editorial")) 'var(--metaui-serif)' else if (d$font == "sans") 'var(--metaui-sans)' else 'inherit'
  prose_css <- if (d$font == "editorial") '.metaui-intro,.metaui-primary-reading,.metaui-reading,.metaui-about,.metaui-about p,.metaui-study-info{font-family:var(--metaui-serif);}\n' else ""
  tokens <- c(ink = d$text, slate = design_mix(d$text, d$surface, .78), accent = d$accent,
    background = d$background, panel = d$surface,
    attention = d$accent, `attention-bg` = design_mix(d$accent, d$surface, .08),
    rule = design_mix(d$text, d$surface, .18), surface = design_mix(d$text, d$surface, .045),
    tint = design_mix(d$accent, d$surface, .1), bars = design_mix(d$text, d$surface, .32),
    hover = design_mix(d$accent, d$text, .75), button = if (design_contrast(d$accent, "#FFFFFF") >= 4.5) "#FFFFFF" else "#000000",
    sans = design_fonts()[[d$font]], size = paste0(d$text_size, "px"), radius = paste0(d$radius, "px"),
    row = if (d$spacing == "compact") "5px" else "9px")
  variables <- paste(sprintf("--metaui-%s:%s;", names(tokens), tokens), collapse = "")
  dark_block <- if (design_supports_dark(d)) {
    dark_tokens <- design_dark_tokens(d$accent)
    dark_vars <- paste0("color-scheme:dark;", paste(sprintf("--metaui-%s:%s;", names(dark_tokens), dark_tokens), collapse = ""))
    paste0("@media (prefers-color-scheme: dark){:root:not([data-theme=\"light\"]){", dark_vars, "}}\n",
      ":root[data-theme=\"dark\"]{", dark_vars, "}\n")
  } else ""
  paste0(":root{", variables, "}\n",
    dark_block,
    'h1,h2,h3,.modal-title,.metaui-primary-value,.metaui-breakdown-item h4,.metaui-empty .metaui-empty-title{font-family:', serif, ';}\n',
    prose_css,
    if (d$spacing == "compact") '.well{padding:16px;}.well .shiny-input-container{margin-bottom:12px;}\n')
}

design_r_code <- function(design) {
  d <- validate_design(design)
  args <- vapply(names(d), function(key) paste0("  ", key, " = ", paste(deparse(d[[key]]), collapse = "")), character(1))
  paste0("design <- metaUI::app_design(\n", paste(args, collapse = ",\n"), "\n)\n")
}
