# This file is copied verbatim into generated apps. Keep it independent of metaUI.

# Model specifications ---------------------------------------------------------
# metaui_model() describes one model for the app; rows combine with rbind() (or dplyr::bind_rows()).
# Its fit and extraction code is captured unevaluated and stored as R text (canonical, or the
# author's own text when it carries comments), which the engine below evaluates for each
# selection and models.R shows again as code. Presets are expanded, so models.R shows every field.

# Canonical text of captured code: one line when it fits, otherwise one argument per line
# (and one statement per line in braces). Parsing the text gives the same code, and
# formatting that again gives the same text.
metaUI_format_code <- function(expr, width = 72L) {
  expr <- rlang::zap_srcref(expr)
  indent <- function(x) gsub("(^|\n)", "\\1  ", x)
  infix <- c("+", "-", "*", "/", "^", "|", "||", "&", "&&", "==", "!=", "<", ">", "<=", ">=")
  fmt <- function(e, width) {
    text <- deparse(e, width.cutoff = 500L, backtick = TRUE)
    if (length(text) == 1L && nchar(text) <= width) return(text)
    f <- if (is.call(e)) e[[1]]
    head <- if (is.name(f)) as.character(f) else ""
    args <- if (is.call(e)) as.list(e)[-1]
    empty <- vapply(seq_along(args), function(i) is.name(args[[i]]) && !nzchar(as.character(args[[i]])), logical(1))
    if (!is.call(e) || any(empty)) return(paste(deparse(e, width.cutoff = max(40L, width), backtick = TRUE), collapse = "\n"))
    if (head == "{") return(paste(c("{", vapply(args, function(x) indent(fmt(x, width - 2L)), ""), "}"), collapse = "\n"))
    if (length(args) == 2L && head %in% c("<-", "=") && is.name(args[[1]]))
      return(paste(deparse(args[[1]], backtick = TRUE), head, fmt(args[[2]], width)))
    if (length(args) == 2L && (head %in% infix || grepl("^%.*%$", head)))
      return(paste0(fmt(args[[1]], width), " ", head, "\n", indent(fmt(args[[2]], width - 2L))))
    if (length(args) && ((grepl("^[A-Za-z.][A-Za-z0-9._]*$", head) && !head %in% c("if", "for", "while", "repeat", "function")) ||
        (is.call(f) && as.character(f[[1]]) %in% c("::", ":::")))) {
      tags <- if (is.null(names(args))) rep("", length(args)) else names(args)
      tags <- ifelse(!nzchar(tags), "", paste0(ifelse(make.names(tags) == tags, tags, paste0("`", tags, "`")), " = "))
      values <- vapply(args, function(x) fmt(x, width - 2L), "")
      return(paste0(deparse(f, backtick = TRUE), "(\n", indent(paste0(tags, values, collapse = ",\n")), "\n)"))
    }
    paste(deparse(e, width.cutoff = max(40L, width), backtick = TRUE), collapse = "\n")
  }
  same <- function(text) {
    parsed <- tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
    length(parsed) == 1L && identical(deparse(parsed[[1]], backtick = TRUE), deparse(expr, backtick = TRUE))
  }
  out <- fmt(expr, width)
  if (!same(out)) out <- paste(deparse(expr, width.cutoff = 60L, backtick = TRUE), collapse = "\n")
  if (!same(out)) stop("This code cannot be written back as R code: ", out,
    ". Insert only numbers, strings or vectors into it with !!.", call. = FALSE)
  out
}

# The author's own text of captured code when it carries comments, so that models.R keeps them.
# R keeps that text when the calling script is sourced in an interactive session (and for braced
# blocks typed at the console); `refs` are the srcrefs of the calls being evaluated. The text is
# used only if it parses back to exactly the captured code, which excludes code with !! values.
# Lines after the first lose the indentation of the line on which the code starts. NULL otherwise.
metaUI_fit_source <- function(expr, refs) {
  old <- options(keep.parse.data = TRUE)  # sys.source() turns it off
  on.exit(options(old))
  span <- function(lines, l1, c1, l2, c2) {
    text <- lines[l1:l2]
    text[length(text)] <- substr(text[length(text)], 1L, c2)
    text[1] <- substring(text[1], c1)
    indent <- sub("^([ \t]*).*$", "\\1", lines[l1])
    rest <- text[-1]
    rest <- ifelse(startsWith(rest, indent), substring(rest, nchar(indent) + 1L), sub("^[ \t]+", "", rest))
    paste(c(text[1], rest), collapse = "\n")
  }
  lines_of <- function(srcfile, first, last) as.character(srcref(srcfile, c(first, 1L, last, 1e6L)))
  candidates <- list()
  braces <- attr(expr, "srcref")
  whole <- attr(expr, "wholeSrcref")
  if (length(braces) && !is.null(whole)) {
    lines <- lines_of(attr(braces[[1]], "srcfile"), 1L, whole[3])
    candidates <- list(function() span(lines, braces[[1]][1], braces[[1]][5], whole[3], whole[6]))
  }
  candidates <- c(candidates, lapply(refs, function(ref) function() {
    lines <- lines_of(attr(ref, "srcfile"), ref[1], ref[3])
    data <- utils::getParseData(parse(text = lines, keep.source = TRUE))
    data <- data[data$token != "COMMENT", ]
    data <- data[order(data$line1, data$col1), ]
    out <- character()
    for (i in which(data$token == "SYMBOL_SUB" & data$text == "fit")) {
      sibling <- data[data$parent == data$parent[i] & (data$line1 > data$line1[i] |
        (data$line1 == data$line1[i] & data$col1 > data$col1[i])), ]
      if (nrow(sibling) >= 2L && sibling$token[1] == "EQ_SUB")
        out <- c(out, span(lines, sibling$line1[2], sibling$col1[2], sibling$line2[2], sibling$col2[2]))
    }
    out
  }))
  target <- rlang::zap_srcref(expr)
  for (candidate in candidates) {
    for (text in tryCatch(candidate(), error = function(e) character())) {
      if (!grepl("#", text, fixed = TRUE)) next
      parsed <- tryCatch(parse(text = text, keep.source = TRUE), error = function(e) NULL)
      if (length(parsed) == 1L && identical(rlang::zap_srcref(parsed[[1]]), target) &&
          "COMMENT" %in% utils::getParseData(parsed)$token) return(text)
    }
  }
  NULL
}

# Extraction presets for intercept-only fits: the estimate, 95% interval, count and 90% interval
# (for the equivalence assessment) as read from the fitted object `mod`. robumeta's k counts effects.
metaUI_extract_presets <- list(
  rma = alist(es = mod$b, LCL = mod$ci.lb, UCL = mod$ci.ub, k = mod$k,
    LCL90 = predict(mod, level = 90)$ci.lb, UCL90 = predict(mod, level = 90)$ci.ub),
  robu = alist(es = as.numeric(mod$reg_table$b.r), LCL = mod$reg_table$CI.L, UCL = mod$reg_table$CI.U, k = sum(mod$k),
    LCL90 = mod$reg_table$b.r - qt(0.95, mod$reg_table$dfs) * mod$reg_table$SE,
    UCL90 = mod$reg_table$b.r + qt(0.95, mod$reg_table$dfs) * mod$reg_table$SE)
)

#' Define a model for the app
#'
#' Describes one model that a generated app fits to each selection: how to fit it and how to
#' read its estimate, 95% interval, count and 90% interval. Combine models with [rbind()] or
#' [dplyr::bind_rows()], for example with [metaui_default_models()], and pass them to
#' [generate_shiny()]. The generated app's `models.R` lists its models as `metaui_model()`
#' calls with every extraction field written out, which authors can edit; the function is copied into the app, so the app and its
#' exported R and Quarto scripts run without metaUI.
#'
#' @param name The model's name, shown in the app. Names must be unique.
#' @param fit R code (not a string) that fits the model to `df`, the visitor's current
#'   selection. Mapped columns carry the `metaUI__` prefix: `metaUI__effect_size`,
#'   `metaUI__variance`, `metaUI__se`, `metaUI__study_id` and `metaUI__effect_id`. The code may be
#'   a braced block whose last value is the fitted model. It is not evaluated here: names such
#'   as `correlation_dependent` (set in the app's `labels_and_options.R`) and helper functions
#'   defined in the app's `models.R` are found when the app fits the model. To insert a value
#'   from your own session, write `!!value`, for example `rho = !!my_rho`. Comments in the
#'   code are kept in the app's `models.R` when R kept the script's source (see
#'   `vignette("customise_models")`).
#' @param extract `"rma"` or `"robu"` reads all six values as for an intercept-only
#'   `metafor` model (`mod$b`, `mod$ci.lb`, `mod$ci.ub`, `mod$k` and the 90% interval from
#'   `predict(mod, level = 90)`) or an intercept-only `robumeta::robu()` model (from
#'   `mod$reg_table`; `k` is `sum(mod$k)`, the number of effects). `NULL` (the default) means
#'   that `es`, `LCL`, `UCL` and `k` are given explicitly. A model with moderators fails rather
#'   than report its first coefficient.
#' @param es,LCL,UCL,k R code that reads the estimate, the lower and upper limits of the 95%
#'   interval, and the count from the fitted model `mod` (and `df`). With `extract`, any of them
#'   replaces the preset's expression, for example `k = mod$k - mod$k0` for trim-and-fill.
#'   `LCL = NA, UCL = NA` declares a model without an interval.
#' @param LCL90,UCL90 R code for the 90% interval, used only by the equivalence assessment.
#'   Give both or neither. Without them, and with `LCL90 = NA, UCL90 = NA` after a preset, the
#'   model is not assessed for equivalence.
#' @param aggregated `TRUE` fits the model to one row per study (combined as set by
#'   `options$aggregation_method` in [generate_shiny()]); `FALSE` (the default) to every effect.
#' @param interval_type What the interval is and what it covers, such as
#'   `"95% CI (cluster-robust)"`. The app shows it as written; without it, the app says that the
#'   interval's type and coverage are unknown.
#' @param description Optional sentence that the app's Methods section shows for the model.
#' @return A one-row model table (a data frame of class `metaui_models`) to combine with other models.
#' @export
#' @examples
#' che_cr2 <- metaui_model("CHE Multilevel Model + CR2",
#'   fit = metafor::robust(metafor::rma.mv(yi = metaUI__effect_size,
#'       V = metafor::vcalc(vi = metaUI__variance, cluster = metaUI__study_id,
#'                          obs = metaUI__effect_id, rho = correlation_dependent, data = df),
#'       random = ~ 1 | metaUI__study_id / metaUI__effect_id,
#'       test = "t", dfs = "contain", data = df, method = "REML"),
#'     cluster = df$metaUI__study_id, clubSandwich = TRUE),
#'   extract = "rma", interval_type = "95% CI (CR2 cluster-robust)")
#' models <- rbind(che_cr2, metaui_default_models())
#' models$name
metaui_model <- function(name, fit, extract = NULL, es, LCL, UCL, k, LCL90, UCL90,
                         aggregated = FALSE, interval_type = NA, description = NA) {
  text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  if (!text(name)) stop("name must be a nonempty string.", call. = FALSE)
  where <- paste0(" in metaui_model(\"", name, "\")")
  if (missing(fit)) stop("fit is missing", where, ": give the code that fits the model to `df`.", call. = FALSE)
  given <- list(fit = rlang::enexpr(fit),
    es = if (!missing(es)) rlang::enexpr(es), LCL = if (!missing(LCL)) rlang::enexpr(LCL),
    UCL = if (!missing(UCL)) rlang::enexpr(UCL), k = if (!missing(k)) rlang::enexpr(k),
    LCL90 = if (!missing(LCL90)) rlang::enexpr(LCL90), UCL90 = if (!missing(UCL90)) rlang::enexpr(UCL90))
  given <- given[!vapply(given, is.null, logical(1))]
  for (field in names(given)) {
    x <- given[[field]]
    # Any NA constant (NA, NA_real_, ...) marks a missing interval.
    if (is.atomic(x) && length(x) == 1L && is.na(x)) { given[field] <- list(NA); next }
    if (is.character(x)) stop(field, " must be R code, not a string", where, ". Write it without quotes, as in ",
      field, " = ", substr(x, 1L, 60L), if (nchar(x) > 60L) "...", call. = FALSE)
    if (!is.language(x) && !(is.numeric(x) && length(x) == 1L))
      stop(field, " must be R code", where, ".", call. = FALSE)
  }
  if (!is.language(given$fit)) stop("fit must be R code that fits the model to `df`", where, ".", call. = FALSE)
  if (!is.null(extract) && (!is.character(extract) || length(extract) != 1L || !extract %in% names(metaUI_extract_presets)))
    stop("extract must be NULL, \"rma\" or \"robu\"", where, ".", call. = FALSE)
  spec <- if (is.null(extract)) list() else metaUI_extract_presets[[extract]]
  spec[setdiff(names(given), "fit")] <- given[setdiff(names(given), "fit")]
  absent <- setdiff(c("es", "LCL", "UCL", "k"), names(spec))
  if (length(absent)) stop("Give ", paste(absent, collapse = ", "), where,
    ", or start from extract = \"rma\" or \"robu\" (intercept-only metafor or robumeta models).", call. = FALSE)
  if (xor("LCL90" %in% names(spec), "UCL90" %in% names(spec)))
    stop("Give LCL90 and UCL90 together", where, ", or neither to leave the model out of the equivalence assessment.", call. = FALSE)
  if (identical(spec$es, NA) || identical(spec$k, NA)) stop("es and k cannot be NA", where, "; only intervals can be missing.", call. = FALSE)
  if (xor(identical(spec$LCL, NA), identical(spec$UCL, NA)) || xor(identical(spec$LCL90, NA), identical(spec$UCL90, NA)))
    stop("An interval is missing only when both of its limits are NA", where, ".", call. = FALSE)
  if (!is.logical(aggregated) || length(aggregated) != 1L || is.na(aggregated)) stop("aggregated must be TRUE or FALSE", where, ".", call. = FALSE)
  for (label in list(list("interval_type", interval_type), list("description", description)))
    if (!(length(label[[2]]) == 1L && is.na(label[[2]])) && !text(label[[2]]))
      stop(label[[1]], " must be a nonempty string or NA", where, ".", call. = FALSE)
  code <- function(field) if (is.null(spec[[field]]) || identical(spec[[field]], NA)) NA_character_ else metaUI_format_code(spec[[field]])
  refs <- Filter(Negate(is.null), lapply(rev(sys.calls()), attr, "srcref"))
  fit_code <- metaUI_fit_source(given$fit, refs)
  if (is.null(fit_code)) fit_code <- metaUI_format_code(given$fit)
  # A plain data frame, so that generated apps need no tidyverse package to build their model table.
  out <- data.frame(name = name, aggregated = aggregated, code = fit_code,
    es = code("es"), LCL = code("LCL"), UCL = code("UCL"), k = code("k"), LCL90 = code("LCL90"), UCL90 = code("UCL90"),
    interval_type = as.character(interval_type), description = as.character(description), stringsAsFactors = FALSE)
  class(out) <- c("metaui_models", "data.frame")
  out
}

# Data frames stacked by column name, as dplyr::bind_rows() stacks them: a column that a part lacks
# is NA there, and columns keep the order in which they first appear.
metaUI_bind_rows <- function(parts) {
  parts <- Filter(Negate(is.null), parts)
  if (!length(parts)) return(data.frame())
  columns <- unique(unlist(lapply(parts, names), use.names = FALSE))
  parts <- lapply(parts, function(x) {
    for (col in setdiff(columns, names(x))) x[[col]] <- rep(NA, nrow(x))
    x[columns]
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

# Code of the default estimators. Renamed models are recognised by this exact code
# (ignoring whitespace), so their input checks and sign handling still apply.
metaUI_code_multilevel <- metaUI_format_code(quote(metaUI_multilevel_fit(df)))
metaUI_code_rve <- metaUI_format_code(quote(metaUI_rve_fit(df)))
# With one effect per study the default is the standard random-effects model instead of the two above.
metaUI_code_random <- metaUI_format_code(quote(metaUI_univariate(df$metaUI__effect_size, df$metaUI__se, method = "REML")))
# Effect-level fits that summarise all selected effects: forest summaries, heterogeneity, moderation reference.
metaUI_summary_codes <- c(metaUI_code_multilevel, metaUI_code_rve, metaUI_code_random)

metaUI_default_code <- vapply(list(
  "Trim-and-fill" = quote(metaUI_trimfill(df)),
  "P-uniform star" = quote(metaUI_puni_star_fit(df)),
  "Hedges-Vevea Selection Model" = quote(metaUI_weightfunct_fit(df$metaUI__effect_size, df$metaUI__variance,
    steps = c(0.025, 1), fe = FALSE)),
  "P-Curve (first value)" = quote(metaUI_pcurve_fit(df, "first")),
  "P-Curve (last value)" = quote(metaUI_pcurve_fit(df, "last")),
  "Precision Effect Test" = quote(lm(metaUI__effect_size ~ sqrt(metaUI__variance), data = df, weights = 1 / metaUI__variance)),
  "Precision Effect Estimate using Standard Error" = quote(lm(metaUI__effect_size ~ metaUI__variance, data = df, weights = 1 / metaUI__variance))
), metaUI_format_code, character(1))

# Legacy built-in model expressions still recognised by metaUI_model_role() when authors supply them.
# Stored as character data without a literal :: call so renv/shinylive dependency scanners do not
# pull optional packages into default static exports.
metaUI_legacy_default_code <- c(
  "P-uniform star" = paste0("puniform",
    "::puni_star(yi = df$metaUI__effect_size, vi = df$metaUI__variance, alpha = 0.05, side = \"right\", method = \"ML\", boot = FALSE)"),
  "Hedges-Vevea Selection Model" = paste0("weightr",
    "::weightfunct(df$metaUI__effect_size, df$metaUI__variance, steps = c(0.025, 1), fe = FALSE)")
)

# ML/REML random-effects model with unmodified Hartung-Knapp intervals (no ad hoc correction), fitted by
# metaUI_rma_uni_fast() as metafor::rma.uni() fits it. Retries once with damped Fisher scoring if default
# control fails to converge.
metaUI_univariate <- function(y, se, method = "ML", control = list()) {
  test <- if (sum(!is.na(y) & !is.na(se)) == 1L) "z" else "knha"
  fit <- function(control) metaUI_rma_uni_fast(y, se^2, method = method, test = test, control = control)
  tryCatch(fit(control), error = function(e) if (!length(control) && grepl("did not converge", conditionMessage(e), fixed = TRUE))
    fit(list(stepadj = .5, maxiter = 1000)) else stop(e))
}

# Random-effects meta-regression by ML or REML without metafor, matching metafor::rma.uni (verified
# against metafor 5.2.1); metaUI_univariate() and the moderator tests of data with one effect per study use
# it. y: effects; v: sampling variances; X: moderators (a vector or numeric matrix,
# without the intercept, which is always included). Rows with a missing value are dropped, and
# redundant moderators are dropped with a warning, as metafor does.
# tau^2 maximises the profile (restricted) likelihood on internally centred and power-of-two-scaled
# data, so results do not depend on the units of y: a log-spaced grid (and the lower bound) brackets
# every local maximum, each is refined with optimize() and Fisher scoring, and the highest wins.
# control: tau2.min and tau2.max (bounds in the units of y squared; tau2.min may be negative down to
# -min(v)), threshold (convergence of Fisher scoring, in units of the internal scale squared),
# maxiter (Fisher-scoring iterations) and stepadj (step length factor); other options are an error.
# test = "knha" uses the unmodified Hartung-Knapp variance factor RSS / (k - p). With one study the
# estimate is the observed effect with its normal (z) sampling interval; tau^2, I^2, H^2, Q and the
# prediction interval are then unavailable (NA).
metaUI_rma_uni_fast <- function(y, v, X = NULL, method = c("REML", "ML"), test = c("z", "t", "knha"), control = list()) {
  method <- match.arg(method); test <- match.arg(test)
  if (!is.list(control)) stop("control must be a list.", call. = FALSE)
  known <- c("tau2.min", "tau2.max", "threshold", "maxiter", "stepadj")
  if (length(control) && (is.null(names(control)) || any(!nzchar(names(control)))))
    stop("control options must be named.", call. = FALSE)
  unknown <- setdiff(names(control), known)
  if (length(unknown)) stop("Unsupported control option(s): ", paste(unknown, collapse = ", "),
    ". metaUI_rma_uni_fast() supports ", paste(known, collapse = ", "), ".", call. = FALSE)
  number <- function(x, name) {
    if (!is.numeric(x) || length(x) != 1L || is.na(x)) stop("control$", name, " must be a single number.", call. = FALSE)
    x
  }
  con <- list(tau2.min = 0, tau2.max = Inf, threshold = 1e-10, maxiter = 100L, stepadj = 1)
  for (name in names(control)) con[[name]] <- number(control[[name]], name)
  if (!is.finite(con$threshold) || !(con$threshold > 0) || !is.finite(con$maxiter) || !(con$maxiter >= 1) ||
      con$maxiter != floor(con$maxiter) || con$maxiter > .Machine$integer.max || !is.finite(con$stepadj) ||
      !(con$stepadj > 0) || !(con$tau2.max > con$tau2.min))
    stop("control needs finite threshold > 0, integer maxiter in [1, .Machine$integer.max], finite stepadj > 0 and tau2.max > tau2.min.", call. = FALSE)
  if (!is.numeric(y) || is.factor(y) || !is.numeric(v) || is.factor(v))
    stop("y and v must be numeric vectors.", call. = FALSE)
  y <- as.numeric(y); v <- as.numeric(v)
  if (length(y) != length(v)) stop("y and v must have the same length.", call. = FALSE)
  if (is.data.frame(X)) X <- as.matrix(X)
  if (!is.null(X)) {
    if (!is.numeric(X)) stop("X must be numeric; code categorical moderators as dummy columns (for example with model.matrix()).", call. = FALSE)
    X <- as.matrix(X)
    if (nrow(X) != length(y)) stop("X must have one row per effect.", call. = FALSE)
    if (is.null(colnames(X))) colnames(X) <- paste0("X", seq_len(ncol(X)))
  }
  missing <- is.na(y) | is.na(v) | (if (is.null(X)) FALSE else rowSums(is.na(X)) > 0L)
  y_full <- y
  if (any(missing)) {
    warning(sum(missing), if (sum(missing) == 1L) " study" else " studies", " with NAs omitted from model fitting.", call. = FALSE)
    y <- y[!missing]; v <- v[!missing]; if (!is.null(X)) X <- X[!missing, , drop = FALSE]
  }
  k <- length(y)
  if (!k) stop("No studies with complete data to fit the model.", call. = FALSE)
  if (any(!is.finite(y)) || any(!is.finite(v) | v <= 0) || (!is.null(X) && any(!is.finite(X))))
    stop("The model needs finite effects and moderators and positive, finite sampling variances.", call. = FALSE)
  X <- cbind(intrcpt = rep(1, k), X)
  # Redundant moderators: dropped as lm() drops them (pivoted QR, tolerance 1e-7), as metafor does.
  qx <- qr(X, tol = 1e-07)
  if (qx$rank < ncol(X)) {
    warning("Redundant predictors dropped from the model.", call. = FALSE)
    X <- X[, sort(qx$pivot[seq_len(qx$rank)]), drop = FALSE]
  }
  p <- ncol(X)
  level <- .05
  z_crit <- stats::qnorm(level / 2, lower.tail = FALSE)
  out <- list(k = k, p = p, method = method, test = test, level = level, yi = y, vi = v, X = X,
    int.only = p == 1L, control = con, yi.f = y_full, not.na = !missing)
  if (k == 1L) {
    # One study: its own estimate and normal sampling interval; no heterogeneity can be estimated.
    se <- sqrt(v)
    b <- matrix(y, dimnames = list("intrcpt", NULL))
    ll_ml <- -1/2 * log(2 * base::pi) - 1/2 * log(v)
    out <- c(out, list(b = b, beta = b, se = se, zval = y / se, pval = 2 * stats::pnorm(abs(y / se), lower.tail = FALSE),
      ci.lb = y - z_crit * se, ci.ub = y + z_crit * se, vb = matrix(v, dimnames = list("intrcpt", "intrcpt")),
      tau2 = NA_real_, se.tau2 = NA_real_, I2 = NA_real_, H2 = NA_real_, QE = NA_real_, QEp = NA_real_, vt = NA_real_,
      ddf = NA_integer_, s2w = 1, ll = c(ML = ll_ml, REML = -1/2 * log(v) + 1/2 * log(v)),
      parms = 2L, iterations = 0L))
    out$test <- "z"
    class(out) <- "metaUI_rma_uni"
    return(out)
  }
  if (k - p <= 0L) stop("Number of parameters to be estimated is larger than the number of observations.", call. = FALSE)
  if (con$tau2.min < -min(v)) {
    con$tau2.min <- -min(v)
    warning("Value of 'tau2.min' constrained to -min(vi) = ", format(-min(v), digits = 4), ".", call. = FALSE)
    if (!(con$tau2.max > con$tau2.min))
      stop("control$tau2.max must be greater than the constrained control$tau2.min (-min(vi)).", call. = FALSE)
  }
  # Internal centring and scaling by powers of two, so that rescaling y and v by a power of two
  # rescales every result exactly.
  pow2 <- function(x) if (is.finite(x) && x > 0) 2^round(log2(x)) else 1
  s <- pow2(sqrt(stats::median(v)))
  centre <- mean(y)
  ys <- (y - centre) / s; vs <- v / s^2
  scale_x <- rep(1, p); shift_x <- rep(0, p)
  if (p > 1L) for (j in 2:p) {
    shift_x[j] <- mean(X[, j]); scale_x[j] <- pow2(stats::sd(X[, j]))
  }
  Xs <- sweep(sweep(X, 2L, shift_x), 2L, scale_x, "/")
  # Profile quantities at tau^2 = t on the internal scale.
  profile <- function(t, full = FALSE) {
    w <- 1 / (vs + t)
    sw <- sqrt(w)
    q <- qr(sw * Xs, tol = 0)
    R <- qr.R(q)
    if (q$rank < p || any(!is.finite(diag(R))) || any(abs(diag(R)) <= 0)) return(list(ll = -Inf))
    bs <- qr.coef(q, sw * ys)
    wres <- qr.resid(q, sw * ys)
    r <- ys - c(Xs %*% bs)
    rss <- sum(wres^2)
    logdet <- 2 * sum(log(abs(diag(R)[seq_len(p)])))
    ll <- -1/2 * sum(log(vs + t)) - 1/2 * rss - if (method == "REML") 1/2 * logdet else 0
    res <- list(ll = ll, t = t, w = w, r = r, bs = bs, rss = rss, logdet = logdet, q = q)
    if (!full) return(res)
    A <- chol2inv(R); piv <- q$pivot; A[piv, piv] <- A
    Q <- qr.Q(q)
    h <- rowSums(Q^2)
    res$A <- A
    # Reduced-space exact REML traces for high-leverage dominant weights: projects low-weight rows onto
    # the thin SVD of W_L^(1/2) X_L and forms the nullspace of the small (b + r_L) x p reduced design
    # without inverting X_L' W_L X_L, eliminating both 1 - h_i and near-singular X_L cancellation.
    big_hi <- which(h > .5 & w > 1e3 * stats::median(w))
    done_tr <- FALSE
    if (length(big_hi) > 0L && length(big_hi) <= max(20L, 4L * p)) {
      low <- setdiff(seq_len(k), big_hi)
      b <- length(big_hi)
      Al <- sw[low] * Xs[low, , drop = FALSE]
      r_l <- min(nrow(Al), p)
      if (r_l > 0L) {
        sv <- svd(Al, nu = r_l, nv = p)
        Ul <- sv$u; sl <- sv$d[seq_len(r_l)]; V <- sv$v
      } else {
        Ul <- matrix(0, nrow(Al), 0L); sl <- numeric(0L); V <- diag(p)
      }
      BH <- Xs[big_hi, , drop = FALSE] %*% V
      X_til <- rbind(BH, if (r_l > 0L) diag(sl, nrow = r_l, ncol = p) else matrix(0, 0L, p))
      if (nrow(X_til) > p) {
        cn <- sqrt(colSums(X_til^2)); cn[cn == 0] <- 1
        qt <- qr(sweep(X_til, 2L, cn, "/"), LAPACK = TRUE)
        Z <- qr.Q(qt, complete = TRUE)[, seq.int(p + 1L, nrow(X_til)), drop = FALSE]
        if (r_l > 0L && ncol(Z) > 1L) {
          ZL <- Z[b + seq_len(r_l), , drop = FALSE]
          Z <- Z %*% svd(ZL, nu = 0L, nv = ncol(Z))$v
        }
        d_til <- c(vs[big_hi] + t, rep(1, r_l))
        if (all(is.finite(d_til) & d_til > 0)) {
          MZ <- sqrt(d_til) * Z
          cz <- sqrt(colSums(MZ^2))
          if (all(is.finite(cz) & cz > 0)) {
            qz <- qr(sweep(MZ, 2L, cz, "/"), LAPACK = TRUE)
            Rz <- qr.R(qz); piv_z <- qz$pivot
            if (all(is.finite(diag(Rz)) & abs(diag(Rz)) > 1e-12)) {
              Z_sol <- backsolve(Rz, sweep(t(Z[, piv_z, drop = FALSE]), 1L, cz[piv_z], "/"), transpose = TRUE)
              P_til <- crossprod(Z_sol)
              PHH <- P_til[seq_len(b), seq_len(b), drop = FALSE]
              if (r_l > 0L) {
                PHL <- P_til[seq_len(b), b + seq_len(r_l), drop = FALSE]
                PLL <- P_til[b + seq_len(r_l), b + seq_len(r_l), drop = FALSE]
                wl <- w[low]; hl <- rowSums(Ul^2)
                ML <- crossprod(Ul, wl * Ul)
                RU <- wl * Ul - Ul %*% ML
                Gperp <- crossprod(RU)
                res$trP <- sum(diag(PHH)) + sum(wl * pmax(1 - hl, 0)) + sum(PLL * ML)
                res$trPP <- sum(PHH^2) + 2 * sum((PHL %*% ML) * PHL) +
                  sum((wl * pmax(1 - hl, 0))^2) + max(0, sum(ML^2) - sum((wl * hl)^2)) +
                  2 * sum(Gperp * PLL) + sum((PLL %*% ML) * t(PLL %*% ML))
              } else {
                res$trP <- sum(diag(PHH)); res$trPP <- sum(PHH^2)
              }
              done_tr <- TRUE
            }
          }
        }
      }
    }
    if (!done_tr) {
      one_minus_h <- if (p == 1L) {
        tot_w <- sum(w)
        vapply(seq_len(k), function(i) if (h[i] > .5) sum(w[-i]) / tot_w else 1 - h[i], numeric(1))
      } else pmax(1 - h, 0)
      res$trP <- sum(w * one_minus_h)
      big <- which(w > 1e3 * stats::median(w))
      rest <- if (length(big)) setdiff(seq_len(k), big) else seq_len(k)
      off <- 0
      if (length(rest)) {
        Qr <- Q[rest, , drop = FALSE]; wr <- w[rest]
        Mr <- crossprod(Qr, wr * Qr)
        off <- max(0, sum(Mr^2) - sum((wr * h[rest])^2))
        if (length(big)) {
          Qb <- Q[big, , drop = FALSE]
          off <- off + 2 * sum(w[big] * rowSums((Qb %*% Mr) * Qb))
        }
      }
      if (length(big) > 1L) {
        Qb <- Q[big, , drop = FALSE]; wb <- w[big]
        if (length(big) <= 20L) {
          Gb <- tcrossprod(Qb); diag(Gb) <- 0
          off <- off + sum(outer(wb, wb) * Gb^2)
        } else {
          Mb <- crossprod(Qb, wb * Qb)
          off <- off + max(0, sum(Mb^2) - sum((wb * h[big])^2))
        }
      }
      res$trPP <- sum((w * one_minus_h)^2) + off
    }
    res$yPPy <- sum((sw * wres)^2)
    res
  }
  ll_at <- function(t) profile(t)$ll
  lo <- con$tau2.min / s^2; hi_cap <- con$tau2.max / s^2
  lo_eval <- if (lo <= -min(vs)) -min(vs) * (1 - 1e-6) else lo
  # Upper end of the search: well beyond any tau^2 the data could support, unless capped by tau2.max.
  hi <- min(hi_cap, 10 * max(diff(range(ys))^2, max(vs)) * k / (k - p + 1))
  tiny <- max(min(vs), 1e-300) * 1e-10
  make_grid <- function(hi) {
    pos <- numeric()
    if (hi > 0) {
      lo_pos <- max(tiny, lo_eval)
      if (lo_pos < hi) {
        pos <- exp(seq(log(lo_pos), log(hi), length.out = 200L))
        # Dense local band around the typical variance scale so an extreme variance outlier cannot hide small-tau^2 peaks.
        mid_hi <- min(hi, max(10 * stats::median(vs), 10 * diff(range(ys))^2, lo_pos * 1e4))
        if (mid_hi > lo_pos) pos <- c(pos, exp(seq(log(lo_pos), log(mid_hi), length.out = 120L)))
      }
      vpos <- vs[vs > 0]
      v_anchors <- if (length(vpos) <= 20L) vpos else unname(stats::quantile(vpos, probs = seq(0, 1, length.out = 20L), names = FALSE))
      pos <- c(pos, v_anchors, hi)
    }
    neg <- if (lo_eval < 0) seq(lo_eval, min(0, hi), length.out = 25L) else lo_eval
    sort(unique(c(neg, if (lo_eval <= 0 && hi >= 0) 0, pos[pos > lo_eval & pos <= hi])))
  }
  grid <- make_grid(hi)
  lls <- vapply(grid, ll_at, numeric(1))
  # A maximum at the upper end means the range was too short: extend it (unless capped).
  extensions <- 0L
  while (which.max(lls) == length(grid) && hi < hi_cap && extensions < 30L) {
    hi <- min(hi_cap, hi * 100); extensions <- extensions + 1L
    grid <- make_grid(hi); lls <- vapply(grid, ll_at, numeric(1))
  }
  n <- length(grid)
  peaks <- which(is.finite(lls) & lls >= c(-Inf, lls[-n]) & lls >= c(lls[-1], -Inf))
  if (!length(peaks)) stop("The (restricted) likelihood could not be evaluated.", call. = FALSE)
  # Refine each peak: Brent within its bracket, then damped Fisher scoring to the threshold.
  polish <- function(t0) {
    t <- t0; prev <- 0; damp <- 1
    for (iter in seq_len(as.integer(con$maxiter))) {
      pr <- profile(t, full = TRUE)
      adj <- if (method == "ML") (pr$yPPy - sum(pr$w)) / sum(pr$w^2) else (pr$yPPy - pr$trP) / pr$trPP
      adj <- adj * con$stepadj
      if (!is.finite(adj)) adj <- 0
      # Halve the step when consecutive Fisher steps alternate in sign without shrinking.
      if (adj * prev < 0 && abs(adj) >= abs(prev)) damp <- damp / 2
      adj <- adj * damp
      if (t + adj < lo_eval) adj <- lo_eval - t
      if (t + adj > hi) adj <- hi - t
      t_next <- t + adj
      if (abs(adj) <= max(con$threshold, 1e-12 * abs(t_next)) || t_next == t) return(list(t = t_next, iter = iter))
      t <- t_next; prev <- adj
    }
    stop("Fisher scoring algorithm did not converge. Try control = list(stepadj = 0.5, maxiter = 1000).", call. = FALSE)
  }
  cands <- lapply(peaks, function(i) {
    left <- grid[max(1L, i - 1L)]; right <- grid[min(n, i + 1L)]
    t <- if (right > left) stats::optimize(ll_at, c(left, right), maximum = TRUE, tol = 1e-12 * max(abs(right), 1e-300))$maximum else grid[i]
    # Bounds: a maximum at the lower (or capped upper) end stays there when the score points outward.
    best <- if (ll_at(grid[i]) > ll_at(t)) grid[i] else t
    pol <- polish(best)
    if (ll_at(pol$t) + 1e-12 * max(1, abs(ll_at(best))) < ll_at(best)) pol$t <- best
    list(t = pol$t, ll = ll_at(pol$t), iter = pol$iter)
  })
  pick <- cands[[which.max(vapply(cands, `[[`, numeric(1), "ll"))]]
  ts <- pick$t
  fin <- profile(ts, full = TRUE)
  # Back to the units of y: X %*% b = s * Xs %*% bs + centre.
  Tm <- diag(1 / scale_x, p); if (p > 1L) Tm[1L, 2:p] <- -shift_x[2:p] / scale_x[2:p]
  b <- s * c(Tm %*% fin$bs); b[1] <- b[1] + centre
  vb <- s^2 * Tm %*% fin$A %*% t(Tm)
  s2w <- 1
  if (test == "knha") s2w <- if (fin$rss <= .Machine$double.eps) 0 else fin$rss / (k - p)
  vb <- s2w * vb
  dimnames(vb) <- list(colnames(X), colnames(X))
  se <- sqrt(diag(vb)); names(se) <- NULL
  zval <- b / se
  ddf <- if (test == "z") NA_integer_ else k - p
  if (test == "z") {
    pval <- 2 * stats::pnorm(abs(zval), lower.tail = FALSE); crit <- z_crit
  } else {
    pval <- 2 * stats::pt(abs(zval), df = ddf, lower.tail = FALSE); crit <- stats::qt(level / 2, df = ddf, lower.tail = FALSE)
  }
  # Omnibus test of the moderators, as metafor's QM (on the standardized scale, where it is the same Wald test):
  # chi-square with test = "z", otherwise F with QM / q on (q, k - p) df.
  QM <- NA_real_; QMdf <- c(NA_integer_, NA_integer_); QMp <- NA_real_
  if (p > 1L) {
    btt <- 2:p; q <- p - 1L
    QM <- sum(fin$bs[btt] * solve(fin$A[btt, btt, drop = FALSE], fin$bs[btt])) / s2w
    if (test == "z") { QMdf <- c(q, NA_integer_); QMp <- stats::pchisq(QM, q, lower.tail = FALSE) }
    else { QM <- QM / q; QMdf <- c(q, k - p); QMp <- stats::pf(QM, q, k - p, lower.tail = FALSE) }
  }
  tau2 <- ts * s^2
  fe <- profile(0, full = TRUE)
  if (is.null(fe$rss) || is.null(fe$trP)) stop("The fixed-effects heterogeneity test could not be evaluated.", call. = FALSE)
  QE <- max(0, fe$rss)
  vt <- (k - p) / fe$trP * s^2
  ll_s <- -1/2 * sum(log(vs + ts)) - 1/2 * fin$rss
  logdet_xx <- 2 * sum(log(abs(diag(qr(Xs)$qr)[seq_len(p)])))
  ll <- c(ML = -1/2 * k * log(2 * base::pi) + ll_s - k * log(s),
    REML = -1/2 * (k - p) * log(2 * base::pi) + 1/2 * logdet_xx + ll_s - 1/2 * fin$logdet - (k - p) * log(s))
  b <- matrix(b, dimnames = list(colnames(X), NULL))
  out <- c(out, list(b = b, beta = b, se = se, zval = c(zval), pval = c(pval), ci.lb = c(b - crit * se), ci.ub = c(b + crit * se), vb = vb,
    tau2 = tau2, se.tau2 = s^2 * (if (method == "ML") sqrt(2 / sum(fin$w^2)) else sqrt(2 / fin$trPP)),
    I2 = 100 * tau2 / (vt + tau2), H2 = tau2 / vt + 1, QE = QE, QEp = stats::pchisq(QE, df = k - p, lower.tail = FALSE), vt = vt,
    QM = QM, QMdf = QMdf, QMp = QMp, ddf = ddf, s2w = s2w, ll = ll, parms = p + 1L, iterations = pick$iter, scale = s, centre = centre))
  class(out) <- "metaUI_rma_uni"
  out
}

# metafor's convention for `level`: 95 and .95 both mean a 95% interval, as does .05 (an alpha);
# 1 means a 1% interval and 0 a 0% interval.
metaUI_level_alpha <- function(level) {
  if (!is.numeric(level) || length(level) != 1L || is.na(level) || level < 0 || level > 100)
    stop("level must be a single number between 0 and 100.", call. = FALSE)
  if (level == 0) 1 else if (level >= 1) (100 - level) / 100 else if (level > .5) 1 - level else level
}

#' @exportS3Method stats::predict
predict.metaUI_rma_uni <- function(object, newmods = NULL, intercept = TRUE, level = 95, transf = NULL, targs = NULL, ...) {
  alpha <- metaUI_level_alpha(level)
  p <- object$p
  if (is.null(newmods)) {
    X_new <- if (object$int.only) matrix(1, 1L, 1L) else object$X
  } else {
    if (object$int.only) stop("Cannot specify new moderator values for models without moderators.", call. = FALSE)
    if (!is.numeric(newmods)) stop("newmods must be numeric.", call. = FALSE)
    X_new <- if (p == 2L && NCOL(newmods) == 1L) cbind(c(newmods)) else if (is.matrix(newmods)) newmods else rbind(newmods)
    if (is.matrix(newmods)) colnames(X_new) <- colnames(newmods)
    cn <- colnames(X_new)
    if (!is.null(cn) && any(nzchar(cn))) {
      target_names <- if (ncol(X_new) == p - 1L) rownames(object$beta)[-1L] else if (ncol(X_new) == p) rownames(object$beta) else NULL
      if (!is.null(target_names)) {
        if (any(!nzchar(cn)) || anyDuplicated(cn) > 0L || !all(cn %in% target_names))
          stop("newmods column names must uniquely match the model coefficients: ", paste(target_names, collapse = ", "), ".", call. = FALSE)
        X_new <- X_new[, target_names, drop = FALSE]
      }
    }
    if (ncol(X_new) == p - 1L) X_new <- cbind(if (isTRUE(intercept)) 1 else 0, X_new)
    if (ncol(X_new) != p) stop("newmods has ", ncol(X_new), " columns; the model has ", p, " coefficients (", p - 1L, " moderators).", call. = FALSE)
  }
  pred <- c(X_new %*% object$beta)
  vpred <- rowSums((X_new %*% object$vb) * X_new)
  vpred[vpred < 0] <- NA_real_
  se <- sqrt(vpred)
  crit <- if (object$test == "z") stats::qnorm(alpha / 2, lower.tail = FALSE) else
    if (object$ddf > 0) stats::qt(alpha / 2, df = object$ddf, lower.tail = FALSE) else NA_real_
  pi_se <- sqrt(vpred + object$tau2)
  out <- list(pred = pred, se = se, ci.lb = pred - crit * se, ci.ub = pred + crit * se,
    pi.lb = pred - crit * pi_se, pi.ub = pred + crit * pi_se)
  if (!is.null(transf) && !isFALSE(transf)) {
    transf <- match.fun(transf)
    is_int_transf <- isNamespaceLoaded("metafor") && {
      mns <- asNamespace("metafor")
      dep <- deparse(transf)
      int_nms <- c("transf.exp.int", "transf.ilogit.int", "transf.iprobit.int", "transf.ztor.int",
        "transf.iarcsin.int", "transf.iahw.int", "transf.iabt.int", "transf.dtocles.int",
        "transf.exp.mode", "transf.ilogit.mode", "transf.iprobit.mode", "transf.ztor.mode",
        "transf.iarcsin.mode", "transf.iahw.mode", "transf.iabt.mode")
      any(vapply(int_nms, function(nm) exists(nm, envir = mns, inherits = FALSE) &&
        identical(deparse(get(nm, envir = mns, inherits = FALSE)), dep), logical(1)))
    }
    if (is_int_transf && is.null(targs)) targs <- list(tau2 = object$tau2)
    apply_tr <- function(v) vapply(v, function(x) if (is.null(targs)) transf(x) else transf(x, targs), numeric(1))
    cols <- if (is_int_transf) c("pred", "ci.lb", "ci.ub") else c("pred", "ci.lb", "ci.ub", "pi.lb", "pi.ub")
    out[cols] <- lapply(out[cols], apply_tr)
    out$se <- rep(NA_real_, length(pred))
    pairs <- if (is_int_transf) list(c("ci.lb", "ci.ub")) else list(c("ci.lb", "ci.ub"), c("pi.lb", "pi.ub"))
    for (pair in pairs) {
      lower <- pmin(out[[pair[1]]], out[[pair[2]]]); upper <- pmax(out[[pair[1]]], out[[pair[2]]])
      out[[pair[1]]] <- lower; out[[pair[2]]] <- upper
    }
    if (is_int_transf) { out$pi.lb <- NULL; out$pi.ub <- NULL }
  }
  out$level <- 1 - alpha
  out
}

#' @exportS3Method stats::coef
coef.metaUI_rma_uni <- function(object, ...) stats::setNames(c(object$beta), rownames(object$beta))
#' @exportS3Method stats::vcov
vcov.metaUI_rma_uni <- function(object, ...) object$vb
#' @exportS3Method stats::fitted
fitted.metaUI_rma_uni <- function(object, ...) c(object$X %*% object$beta)
#' @exportS3Method stats::residuals
residuals.metaUI_rma_uni <- function(object, ...) object$yi - c(object$X %*% object$beta)
#' @exportS3Method stats::logLik
logLik.metaUI_rma_uni <- function(object, REML = object$method == "REML", ...) {
  structure(unname(object$ll[if (isTRUE(REML)) "REML" else "ML"]), nall = object$k,
    nobs = object$k - if (isTRUE(REML)) object$p else 0, df = object$parms, class = "logLik")
}

# Correlated and hierarchical effects (CHE) model without metafor ------------------------------
# The model of metafor::rma.mv(y, V, random = ~ 1 | study/effect, method = "REML") with V from
# metafor::vcalc(v, cluster = study, obs = effect, rho = rho): within a study, sampling errors of distinct
# effects correlate at rho, and true effects vary between studies (sigma^2_1) and between effects within a
# study (sigma^2_2). A study's marginal covariance is M = N + sigma^2_1 11', with N = diag(d) + rho s s',
# d = (1 - rho) v + sigma^2_2 and s = sqrt(v): a diagonal matrix plus two rank-one terms. Two Sherman-Morrison
# steps give M^-1 and log|M| in time and memory linear in the number of effects. Each vector z is split
# within its study into z = 1 zbar + z~, with zbar = 1'N^-1 z / 1'N^-1 1 its N-weighted mean, so that
# z'M^-1 z = z~'N^-1 z~ + zbar^2 beta / (1 + sigma^2_1 beta) with beta = 1'N^-1 1: no large terms cancel,
# even when sigma^2_1 dwarfs the sampling variances.

# The power of two nearest x (1 for non-positive or non-finite x): dividing by it is exact.
metaUI_pow2 <- function(x) if (is.finite(x) && x > 0) 2^round(log2(x)) else 1

# Products with M^-1 at variance components th = c(sigma^2_1, sigma^2_2) for the standardized data in `st`
# (rho, grp: study of each effect, vs: variances, sv: their square roots). Returns NULL where M is not
# positive definite.
metaUI_che_ops <- function(st, th) {
  rho <- st$rho; grp <- st$grp; sv <- st$sv; vs <- st$vs
  m <- if (is.null(st$n_s)) max(grp) else length(st$n_s)
  n_s <- if (is.null(st$n_s)) tabulate(grp, m) else st$n_s
  sing_s <- n_s == 1L; sing_e <- sing_s[grp]
  d <- ifelse(sing_e, vs, (1 - rho) * vs) + th[2]
  if (any(!is.finite(d) | d <= 0) || !is.finite(th[1]) || th[1] < 0) return(NULL)
  w <- 1 / d
  a11 <- rowsum(w * vs, grp, reorder = FALSE)[, 1]
  a12 <- rowsum(w * sv, grp, reorder = FALSE)[, 1]
  gam <- ifelse(sing_s, 0, rho / (1 + rho * a11))
  beta <- rowsum(w, grp, reorder = FALSE)[, 1] - gam * a12^2
  if (any(sing_s)) beta[sing_s] <- w[sing_e]
  if (any(!is.finite(beta) | beta <= 0)) return(NULL)
  f <- 1 / (1 + th[1] * beta)
  ws <- w * sv
  n1 <- w - ws * (gam * a12)[grp]
  if (any(sing_e)) n1[sing_e] <- w[sing_e]
  Ninv <- function(Z) w * Z - ws * (gam * rowsum(Z * ws, grp, reorder = FALSE))[grp, , drop = FALSE]
  # Split the columns of Z (k x q) by study: N-weighted means (m x q), deviations and N^-1 deviations.
  split <- function(Z) {
    Z <- as.matrix(Z)
    NZ <- Ninv(Z)
    bar <- rowsum(NZ, grp, reorder = FALSE) / beta
    list(Z = Z - bar[grp, , drop = FALSE], NZ = NZ - n1 * bar[grp, , drop = FALSE], bar = bar)
  }
  within_diag <- w - w^2 * vs * gam[grp] - n1^2 / beta[grp]
  if (any(sing_e)) within_diag[sing_e] <- 0
  list(d = d, w = w, a11 = a11, gam = gam, beta = beta, f = f, n1 = n1, split = split,
    logdet = sum(log(d)) + sum(log1p(ifelse(sing_s, 0, rho * a11))) + sum(log1p(th[1] * beta)),
    # Z1' M^-1 Z2 from split() of each.
    quad = function(s1, s2) crossprod(s1$Z, s2$NZ) + crossprod(s1$bar, (beta * f) * s2$bar),
    # M^-1 Z from split(Z).
    Minv = function(sp) sp$NZ + n1 * (f * sp$bar)[grp, , drop = FALSE],
    # diag(N^-1) - n1^2 / beta per study, so that diag(M^-1) = that + n1^2 f / beta.
    within_diag = within_diag)
}

# Restricted log-likelihood of the CHE model at th = c(sigma^2_1, sigma^2_2) on the standardized data in `st`
# (with Xs and ys), without the terms that do not depend on th; with grad = TRUE also its gradient in th, and
# with full = TRUE the products the fit's inference needs. NULL where it cannot be evaluated.
metaUI_che_eval <- function(st, th, grad = FALSE, full = FALSE) {
  ops <- metaUI_che_ops(st, th)
  if (is.null(ops)) return(NULL)
  Xs <- st$Xs; ys <- st$ys; grp <- st$grp
  sx <- ops$split(Xs); sy <- ops$split(ys)
  XWX <- ops$quad(sx, sx); XWX <- (XWX + t(XWX)) / 2
  R <- tryCatch(chol(XWX), error = function(e) NULL)
  if (is.null(R)) return(NULL)
  bs <- c(backsolve(R, forwardsolve(t(R), ops$quad(sx, sy))))
  # The quadratic form from the GLS residuals themselves, never as y'Wy - b'X'Wy.
  r <- ys - c(Xs %*% bs)
  sr <- ops$split(r)
  rWr <- max(c(ops$quad(sr, sr)), 0)
  logdetXWX <- 2 * sum(log(diag(R)))
  out <- list(ll = -1/2 * (ops$logdet + logdetXWX + rWr), rWr = rWr, bs = bs, r = r, R = R, ops = ops)
  if (grad || full) {
    A <- chol2inv(R)
    out$A <- A
    if (grad) {
      # d ll / d th_j = -tr(P dM_j) / 2 + r'W dM_j W r / 2 with dM_1 = 11' by study and dM_2 = I.
      bf <- ops$beta * ops$f
      WX <- ops$Minv(sx); Wr <- c(ops$Minv(sr))
      trW <- sum(ops$within_diag) + sum(ops$n1^2 * (ops$f / ops$beta)[grp])
      trP <- trW - sum(A * crossprod(WX))
      R1 <- bf * sx$bar # 1'W X by study
      trPJ <- sum(bf) - sum((R1 %*% A) * R1)
      rJ <- bf * sr$bar[, 1]
      out$grad <- c(-1/2 * trPJ + 1/2 * sum(rJ^2), -1/2 * trP + 1/2 * sum(Wr^2))
    }
  }
  out
}

# Typical sampling variance (k - 1) / tr(P) of the intercept-only model with sampling covariance V
# (metafor's I^2 for multilevel models, as metaUI_typical_variance() computes it from V), standardized scale.
metaUI_che_typical <- function(st) {
  k <- length(st$vs)
  if (k < 2L) return(NA_real_)
  ops <- metaUI_che_ops(st, c(0, 0))
  # tr(V^-1) - ||V^-1 1||^2 / 1'V^-1 1 written as a sum of non-negative terms so extreme precision ratios do not cancel.
  within_by_s <- rowsum(pmax(ops$within_diag, 0), st$grp, reorder = FALSE)[, 1]
  n_s <- if (is.null(st$n_s)) tabulate(st$grp, length(within_by_s)) else st$n_s
  multi <- which(n_s > 1L)
  if (length(multi)) {
    rows_by_s <- split(seq_len(k), st$grp)
    for (s in multi) {
      idx <- rows_by_s[[s]]
      vs_s <- st$vs[idx]
      if (max(vs_s) > 1e6 * min(vs_s)) {
        if (st$rho == 0) {
          w_s <- 1 / vs_s; beta_s <- sum(w_s)
          other_w <- vapply(seq_along(w_s), function(i) if (w_s[i] > 0.5 * beta_s) sum(w_s[-i]) else beta_s - w_s[i], numeric(1))
          within_by_s[s] <- sum(w_s * (other_w / beta_s))
        } else if (length(idx) <= 200L) {
          U <- qr.Q(qr(matrix(1, length(idx), 1L)), complete = TRUE)[, -1L, drop = FALSE]
          M <- st$rho * tcrossprod(st$sv[idx]); diag(M) <- vs_s
          B <- crossprod(U, M %*% U)
          R <- tryCatch(chol((B + t(B)) / 2), error = function(e) NULL)
          if (!is.null(R)) within_by_s[s] <- sum(diag(chol2inv(R)))
        }
      }
    }
  }
  n1_sq_s <- rowsum(ops$n1^2, st$grp, reorder = FALSE)[, 1]
  total_beta <- sum(ops$beta)
  other_beta <- vapply(seq_along(ops$beta), function(s) {
    if (ops$beta[s] > 0.5 * total_beta) sum(ops$beta[-s]) else total_beta - ops$beta[s]
  }, numeric(1))
  trP <- sum(within_by_s) + sum((n1_sq_s / ops$beta) * (other_beta / total_beta))
  (k - 1) / trP
}

# Highest restricted likelihood on one boundary face: f(t) over t >= 0. A log-spaced grid (and 0) brackets
# every local maximum; each is refined with optimize(), and the highest wins.
metaUI_che_face <- function(f, hi, lo = NULL) {
  make <- function(hi) {
    lo0 <- if (is.null(lo) || !is.finite(lo) || lo <= 0) hi * 1e-10 else min(hi * 1e-10, lo)
    npts <- if (lo0 < hi * 1e-10) 80L else 60L
    c(0, exp(seq(log(max(lo0, 1e-300)), log(hi), length.out = npts)))
  }
  grid <- make(hi); lls <- vapply(grid, f, numeric(1))
  ext <- 0L
  while (which.max(lls) == length(grid) && ext < 30L) {
    hi <- hi * 100; ext <- ext + 1L; grid <- make(hi); lls <- vapply(grid, f, numeric(1))
  }
  n <- length(grid)
  peaks <- which(is.finite(lls) & lls >= c(-Inf, lls[-n]) & lls >= c(lls[-1], -Inf))
  if (!length(peaks)) return(list(t = NA_real_, ll = -Inf))
  cands <- lapply(peaks, function(i) {
    left <- grid[max(1L, i - 1L)]; right <- grid[min(n, i + 1L)]
    t <- stats::optimize(f, c(left, right), maximum = TRUE, tol = 1e-12 * max(right, 1e-300))$maximum
    if (f(t) >= lls[i]) list(t = t, ll = f(t)) else list(t = grid[i], ll = lls[i])
  })
  cands[[which.max(vapply(cands, `[[`, numeric(1), "ll"))]]
}

# Design-based check for a proportional flat ridge c * sigma^2_1 + sigma^2_2 = const, i.e. R (Z Z' - c I) R = 0
# where R = I - Q Q' is the residual projector of Xs and Z holds the study indicators.
# Returns the proportionality constant c (finite >= 0) when a flat ridge exists, or NA_real_ otherwise.
metaUI_che_flat_ridge <- function(qrx, grp, n_s) {
  Q <- qr.Q(qrx)
  k <- nrow(Q); df <- k - ncol(Q)
  if (df <= 0L || sum(n_s * (n_s - 1)) <= 0) return(NA_real_)
  W <- rowsum(Q, grp, reorder = FALSE)
  c_hat <- (k - sum(W^2)) / df
  if (!is.finite(c_hat) || c_hat < -1e-8) return(NA_real_)
  c_hat <- max(c_hat, 0)
  McQ <- W[grp, , drop = FALSE] - c_hat * Q
  tr_mc2 <- sum(n_s^2) - 2 * c_hat * k + c_hat^2 * k
  norm2 <- tr_mc2 - 2 * sum(McQ^2) + sum(crossprod(Q, McQ)^2)
  if (!is.finite(norm2) || norm2 > 1e-10 * max(1, tr_mc2)) return(NA_real_)
  idx <- seq_len(k)
  U <- cbind(cos(idx), sin(idx * 1.61803398875), cos(idx * 2.71828182846), sin(idx * 3.14159265359))
  Ru <- qr.resid(qrx, U)
  MRu <- rowsum(Ru, grp, reorder = FALSE)[grp, , drop = FALSE] - c_hat * Ru
  RMRu <- qr.resid(qrx, MRu)
  if (max(abs(RMRu)) <= 1e-10 * max(1, c_hat) * max(1, max(abs(Ru)))) c_hat else NA_real_
}

metaUI_che_certify <- function(st, th, fixed, fin = NULL) {
  if (is.null(fin)) fin <- metaUI_che_eval(st, th, grad = TRUE, full = TRUE)
  if (is.null(fin) || any(!is.finite(th)) || any(th < 0)) return(FALSE)
  ll0 <- fin$ll
  if (!is.finite(ll0)) return(FALSE)
  ll_at <- function(x) { e <- metaUI_che_eval(st, x); if (is.null(e)) -Inf else e$ll }
  ll_tol <- 1e-7 * max(1, abs(ll0))
  global_scale <- max(stats::median(st$vs), 1)
  for (j in which(!fixed)) {
    gj <- fin$grad[j]
    if (!is.finite(gj)) return(FALSE)
    if (th[j] == 0 && gj <= 0) next
    step_scale <- max(th[j], min(st$vs) * (if (is.null(st$n_s) || any(st$n_s > 1L)) (1 - st$rho) else 1), 1e-12)
    dir <- if (gj >= 0) 1 else -1
    steps <- dir * c(1e-7, 1e-5, 1e-3, 1e-1) * step_scale
    if (dir > 0) steps <- c(steps, c(1e-5, 1e-3, 1e-1) * max(th[j], global_scale))
    else if (th[j] > 0) steps <- c(steps, -th[j])
    for (d in steps) {
      th_try <- th; th_try[j] <- max(0, th[j] + d)
      if (th_try[j] != th[j] && ll_at(th_try) > ll0 + ll_tol) return(FALSE)
    }
    h <- max(1e-6 * max(th[j], 1e-6), 1e-9)
    if (th[j] > h) {
      th_p <- th; th_p[j] <- th[j] + h
      th_m <- th; th_m[j] <- th[j] - h
      curv <- (ll_at(th_p) - 2 * ll0 + ll_at(th_m)) / (h^2)
      if (is.finite(curv) && curv < 0) {
        th_new <- th; th_new[j] <- max(0, th[j] - gj / curv)
        if (is.finite(th_new[j]) && ll_at(th_new) > ll0 + ll_tol) return(FALSE)
      }
    }
  }
  TRUE
}

# CHE multilevel model by REML without metafor, matching metafor::rma.mv(y, V = vcalc(v, study, obs = effect,
# rho = rho), random = ~ 1 | study/effect, test = test, dfs = dfs, method = "REML") (checked against metafor 5.2.1).
# X is the full design matrix (first column the intercept); NULL fits the average effect. Rows with a missing
# value are dropped with a warning and redundant columns of X with another, as metafor does.
# Effect ids must be distinct within each study, and rho in [0, 1) (below 1 - 1e-7 when any study has
# multiple effects). Variance components that the data cannot identify are marked in sigma2_fixed: sigma^2_1
# is fixed at 0 with one study or when X spans the study indicators (a category per study, say); both
# components are marked fixed and split equally when only sigma^2_1 + sigma^2_2 is identified (one effect
# per study, or a flat ridge where R (Z Z' - I) R = 0). A flat ridge R (Z Z' - c I) R = 0 with c != 1
# leaves the fixed-effect coefficients dependent on the arbitrary ridge position and is declined with an
# error. The rest maximise the restricted likelihood on internally centred and power-of-two-scaled data,
# from the origin, each boundary face and several interior starts; the highest certified maximum wins. A fit
# that cannot be certified is an error.
metaUI_che_reml <- function(y, v, study, effect, X = NULL, rho = .6, test = "t", dfs = "contain", level = 95, start = NULL) {
  if (!is.character(test) || length(test) != 1L || !test %in% c("t", "z"))
    stop("test must be \"t\" or \"z\" for the multilevel model.", call. = FALSE)
  if (!is.character(dfs) || length(dfs) != 1L || !dfs %in% c("contain", "residual"))
    stop("dfs must be \"contain\" or \"residual\".", call. = FALSE)
  alpha <- metaUI_level_alpha(level)
  if (!is.numeric(rho) || length(rho) != 1L || !is.finite(rho) || rho < 0 || rho >= 1)
    stop("The within-study correlation must be a single number in [0, 1).", call. = FALSE)
  y <- as.numeric(y); v <- as.numeric(v); n <- length(y)
  if (length(v) != n || length(study) != n || length(effect) != n)
    stop("y, v, study and effect must have the same length.", call. = FALSE)
  if (is.null(X)) X <- matrix(1, n, 1L, dimnames = list(NULL, "intrcpt"))
  if (is.data.frame(X)) X <- as.matrix(X)
  X <- as.matrix(X)
  if (!is.numeric(X) || nrow(X) != n || !ncol(X)) stop("X must be a numeric matrix with one row per effect.", call. = FALSE)
  storage.mode(X) <- "double"
  if (is.null(colnames(X))) colnames(X) <- c("intrcpt", if (ncol(X) > 1L) paste0("X", seq_len(ncol(X) - 1L)))
  if (any(X[, 1] != 1, na.rm = TRUE)) stop("The first column of X must be the intercept.", call. = FALSE)
  keep <- !(is.na(y) | is.na(v) | is.na(study) | is.na(effect) | rowSums(is.na(X)) > 0L)
  if (!any(keep)) stop("No effects with complete data to fit the model.", call. = FALSE)
  if (!all(keep)) warning("Rows with NAs omitted from model fitting.", call. = FALSE)
  yk <- y[keep]; vk <- v[keep]; Xk <- X[keep, , drop = FALSE]
  if (any(!is.finite(yk)) || any(!is.finite(vk) | vk <= 0) || any(!is.finite(Xk)))
    stop("The model needs finite effects and moderators and positive, finite sampling variances.", call. = FALSE)
  st_id <- study[keep]
  # Studies are grouped by their values, not their printed form, so distinct numeric ids never merge.
  study_levels <- unique(st_id)
  grp <- match(st_id, study_levels)
  eid <- match(effect[keep], unique(effect[keep]))
  dup <- duplicated(cbind(grp, eid))
  if (any(dup)) stop("Effect ids repeat within a study (study ", format(st_id[which(dup)[1]]),
    "): each effect needs its own id within its study.", call. = FALSE)
  # Internal centring and power-of-two scaling: results do not depend on the units of y or of the moderators.
  # Moderators other than 0/1 indicators are centred and scaled; y is centred and divided by s, the power of
  # two nearest the larger of the median sampling SD and the residual SD, so that variances are of order 1.
  # Redundant columns are found on this scale, so that a moderator far from 0 (years, say) is not taken for
  # a multiple of the intercept.
  shift_x <- rep(0, ncol(Xk)); scale_x <- rep(1, ncol(Xk))
  if (ncol(Xk) > 1L) for (j in 2:ncol(Xk)) {
    xj <- Xk[, j]
    if (!all(xj == 0 | xj == 1)) { shift_x[j] <- mean(xj); scale_x[j] <- metaUI_pow2(stats::sd(xj)) }
  }
  Xs <- sweep(sweep(Xk, 2L, shift_x), 2L, scale_x, "/")
  qx <- qr(Xs, tol = 1e-07)
  if (qx$rank < ncol(Xs)) {
    warning("Redundant predictors dropped from the model.", call. = FALSE)
    cols <- sort(qx$pivot[seq_len(qx$rank)])
    Xk <- Xk[, cols, drop = FALSE]; Xs <- Xs[, cols, drop = FALSE]; shift_x <- shift_x[cols]; scale_x <- scale_x[cols]
  }
  k <- length(yk); p <- ncol(Xk); m <- length(study_levels); n_s <- tabulate(grp, m)
  if (any(n_s > 1L) && rho >= 1 - 1e-7)
    stop("The within-study correlation must be below 1: at ", format(rho), " the sampling covariance is (nearly) singular.", call. = FALSE)
  if (k <= 1L) stop("Processing terminated since k = 1.", call. = FALSE)
  if (k - p <= 0L) stop("Number of parameters to be estimated is larger than the number of observations.", call. = FALSE)
  centre <- mean(yk)
  qrx <- qr(Xs)
  r0 <- qr.resid(qrx, yk - centre)
  s <- metaUI_pow2(sqrt(max(stats::median(vk), sum(r0^2) / max(k - p, 1))))
  ys <- (yk - centre) / s; vs <- vk / s^2; r0 <- r0 / s
  # X %*% b = s * Xs %*% bs + centre, so b = s * T %*% bs + centre * e1.
  Tm <- diag(1 / scale_x, p); if (p > 1L) Tm[1L, 2:p] <- -shift_x[2:p] / scale_x[2:p]
  st <- list(rho = rho, grp = grp, n_s = n_s, sv = sqrt(vs), vs = vs, Xs = Xs, ys = ys)
  ll_at <- function(th) { e <- metaUI_che_eval(st, th); if (is.null(e)) -Inf else e$ll }
  # Identification.
  spans <- m == 1L || (p >= m && {
    Z <- outer(grp, seq_len(m), "==") * 1
    qr(cbind(Xs, Z), tol = 1e-07)$rank == qrx$rank
  })
  singletons <- all(n_s == 1L)
  ridge_c <- if (!spans && !singletons) metaUI_che_flat_ridge(qrx, grp, n_s) else NA_real_
  if (is.finite(ridge_c) && abs(ridge_c) <= 1e-8) { spans <- TRUE; ridge_c <- NA_real_ }
  if (is.finite(ridge_c) && abs(ridge_c - 1) > 1e-8)
    stop("The multilevel model could not be fitted: its variance components are confounded along a flat likelihood ridge.", call. = FALSE)
  ridge_flat <- is.finite(ridge_c)
  fixed <- c(spans || singletons, singletons)
  if (m == 1L) warning("Single-level factor(s) found in 'random' argument. Corresponding 'sigma2' value(s) fixed to 0.", call. = FALSE)
  hi <- 10 * max(diff(range(ys))^2, max(vs)) * k / max(k - p + 1, 1)
  face_lo <- max(min(vs) * (if (singletons) 1 else (1 - rho)) * 1e-2, 1e-14)
  candidates <- list()
  add <- function(th, conv = 0L, how) candidates[[length(candidates) + 1L]] <<- list(th = th, ll = ll_at(th), conv = conv, how = how)
  if (singletons) {
    # One effect per study: only sigma^2_1 + sigma^2_2 is identified; it is fitted as tau^2 of the
    # random-effects model (the same likelihood) and split equally, as metafor's rma.mv() reports it.
    uni <- metaUI_rma_uni_fast(ys, vs, if (p > 1L) Xs[, -1L, drop = FALSE], method = "REML", test = "z")
    add(c(uni$tau2, uni$tau2) / 2, how = "univariate")
  } else if (all(fixed)) {
    add(c(0, 0), how = "fixed")
  } else if (fixed[1]) {
    f2 <- metaUI_che_face(function(t) ll_at(c(0, t)), hi, lo = face_lo)
    add(c(0, f2$t), how = "face2")
  } else if (ridge_flat) {
    # Flat ridge where R (Z Z' - I) R = 0: only sigma^2_1 + sigma^2_2 is identified, so optimise along
    # the equal-split diagonal as metafor does.
    add(c(0, 0), how = "origin")
    f_ridge <- metaUI_che_face(function(t) ll_at(c(t / 2, t / 2)), hi, lo = face_lo)
    if (is.finite(f_ridge$t)) add(c(f_ridge$t, f_ridge$t) / 2, how = "ridge")
  } else {
    add(c(0, 0), how = "origin")
    f1 <- metaUI_che_face(function(t) ll_at(c(t, 0)), hi, lo = face_lo)
    f2 <- metaUI_che_face(function(t) ll_at(c(0, t)), hi, lo = face_lo)
    add(c(f1$t, 0), how = "face1"); add(c(0, f2$t), how = "face2")
    # Interior starts: an equal split of the residual variance beyond sampling error, and an empirical split
    # into between-study and within-study parts; also the faces' optima moved inside, and `start`.
    total <- max(sum(r0^2) / max(k - p, 1) - mean(vs), .1)
    means <- rowsum(r0, grp, reorder = FALSE)[, 1] / n_s
    between <- if (m > 1L) max(stats::var(means) - mean(vs / n_s[grp]), .05 * total) else .05 * total
    within <- if (any(n_s > 1L)) max(sum((r0 - means[grp])^2) / max(k - m, 1) - (1 - rho) * mean(vs), .05 * total) else .05 * total
    starts <- list(c(total, total) / 2, c(between, within), c(f1$t, 0) + c(0, .1 * total), c(0, f2$t) + c(.1 * total, 0))
    if (length(start) == 2L && is.numeric(start) && all(is.finite(start) & start >= 0))
      starts <- c(starts, list(pmax(start / s^2, 1e-6)))
    obj <- function(th) { e <- metaUI_che_eval(st, th); if (is.null(e)) 1e300 else -e$ll }
    gr <- function(th) { e <- metaUI_che_eval(st, th, grad = TRUE); if (is.null(e)) c(NA_real_, NA_real_) else -e$grad }
    for (th0 in starts) {
      opt <- tryCatch(stats::nlminb(th0, obj, gr, lower = c(0, 0),
        control = list(eval.max = 2000L, iter.max = 1000L, rel.tol = 1e-12)), error = function(e) NULL)
      ok <- !is.null(opt) && opt$convergence == 0L && opt$objective <= obj(th0)
      if (!ok) {
        alt <- tryCatch(stats::optim(th0, obj, gr, method = "L-BFGS-B", lower = c(0, 0),
          control = list(maxit = 2000L, factr = 10, pgtol = 0)), error = function(e) NULL)
        if (!is.null(alt) && (is.null(opt) || alt$value < opt$objective)) opt <- list(par = alt$par, convergence = alt$convergence)
      }
      if (!is.null(opt)) add(pmax(opt$par, 0), conv = as.integer(opt$convergence), how = "interior")
    }
  }
  lls <- vapply(candidates, function(x) if (x$conv == 0L && is.finite(x$ll)) x$ll else -Inf, numeric(1))
  if (all(!is.finite(lls))) stop("The multilevel model could not be fitted: the restricted likelihood could not be maximised.", call. = FALSE)
  best <- candidates[[which.max(lls)]]
  th <- best$th
  # A free component that ends within rounding of 0 is set to 0 where that does not lower the likelihood.
  if (ridge_flat) {
    if (sum(th) > 0 && sum(th) < 1e-8 && ll_at(c(0, 0)) >= ll_at(th) - 1e-12 * max(1, abs(ll_at(th)))) th <- c(0, 0)
  } else {
    for (j in which(!fixed & th > 0 & th < 1e-8)) {
      th0 <- th; th0[j] <- 0
      if (ll_at(th0) >= ll_at(th) - 1e-12 * max(1, abs(ll_at(th)))) th <- th0
    }
  }
  # Scale- and curvature-invariant certification (still checks total-variance optimality on a flat ridge).
  fin <- metaUI_che_eval(st, th, grad = TRUE, full = TRUE)
  if (is.null(fin) || any(!is.finite(th)) || any(th < 0)) stop("The multilevel model could not be fitted: its variance components are not finite.", call. = FALSE)
  if (!metaUI_che_certify(st, th, fixed, fin = fin)) {
    # Rescaled local polish for rare extreme-SE-ratio cases where the optimum sits far below the default step scale.
    sc <- max(sum(th), min(vs) * (if (singletons) 1 else (1 - rho)), 1e-12)
    if (ridge_flat) {
      u0 <- max(sum(th) / sc, 1e-3)
      opt_r <- tryCatch(stats::nlminb(u0,
        function(u) { e <- metaUI_che_eval(st, c(u, u) * (sc / 2)); if (is.null(e)) 1e300 else -e$ll },
        function(u) { e <- metaUI_che_eval(st, c(u, u) * (sc / 2), grad = TRUE); if (is.null(e)) NA_real_ else -sum(e$grad) * (sc / 2) },
        lower = 0, control = list(eval.max = 2000L, iter.max = 1000L, rel.tol = 1e-12)), error = function(e) NULL)
      if (!is.null(opt_r) && is.finite(opt_r$par) && -opt_r$objective > fin$ll) {
        th <- c(max(0, opt_r$par), max(0, opt_r$par)) * (sc / 2)
        fin <- metaUI_che_eval(st, th, grad = TRUE, full = TRUE)
      }
    } else if (fixed[1] && !fixed[2]) {
      u0 <- max(th[2] / sc, 1e-3)
      opt_r <- tryCatch(stats::nlminb(u0,
        function(u) { e <- metaUI_che_eval(st, c(0, u * sc)); if (is.null(e)) 1e300 else -e$ll },
        function(u) { e <- metaUI_che_eval(st, c(0, u * sc), grad = TRUE); if (is.null(e)) NA_real_ else -e$grad[2] * sc },
        lower = 0, control = list(eval.max = 2000L, iter.max = 1000L, rel.tol = 1e-12)), error = function(e) NULL)
      if (!is.null(opt_r) && is.finite(opt_r$par) && -opt_r$objective > fin$ll) {
        th <- c(0, max(0, opt_r$par) * sc)
        fin <- metaUI_che_eval(st, th, grad = TRUE, full = TRUE)
      }
    } else if (!any(fixed)) {
      u0 <- pmax(th / sc, ifelse(fin$grad > 0, 0.1, 0))
      opt_r <- tryCatch(stats::nlminb(u0,
        function(u) { e <- metaUI_che_eval(st, u * sc); if (is.null(e)) 1e300 else -e$ll },
        function(u) { e <- metaUI_che_eval(st, u * sc, grad = TRUE); if (is.null(e)) c(NA_real_, NA_real_) else -e$grad * sc },
        lower = c(0, 0), control = list(eval.max = 2000L, iter.max = 1000L, rel.tol = 1e-12)), error = function(e) NULL)
      if (!is.null(opt_r) && all(is.finite(opt_r$par)) && -opt_r$objective > fin$ll) {
        th <- pmax(opt_r$par, 0) * sc
        fin <- metaUI_che_eval(st, th, grad = TRUE, full = TRUE)
      }
    }
    if (is.null(fin) || !metaUI_che_certify(st, th, fixed, fin = fin))
      stop("The multilevel model could not be fitted: the maximum of the restricted likelihood could not be certified.", call. = FALSE)
  }
  if (ridge_flat) fixed <- c(TRUE, TRUE)
  A <- fin$A; bs <- fin$bs
  b <- s * c(Tm %*% bs); b[1] <- b[1] + centre
  vb <- s^2 * Tm %*% A %*% t(Tm); vb <- (vb + t(vb)) / 2
  dimnames(vb) <- list(colnames(Xk), colnames(Xk))
  se <- sqrt(diag(vb)); names(se) <- NULL
  zval <- b / se
  if (test == "t") {
    ddf <- if (dfs == "residual") rep(k - p, p) else {
      first <- match(seq_len(m), grp)
      level_study <- vapply(seq_len(p), function(j) all(Xk[, j] == Xk[first[grp], j]), logical(1))
      ifelse(level_study, m, k) - p
    }
    ddf[ddf < 1] <- 1
    pval <- 2 * stats::pt(abs(zval), df = ddf, lower.tail = FALSE)
    crit <- stats::qt(alpha / 2, df = ddf, lower.tail = FALSE)
  } else {
    ddf <- rep(NA_integer_, p)
    pval <- 2 * stats::pnorm(abs(zval), lower.tail = FALSE)
    crit <- stats::qnorm(alpha / 2, lower.tail = FALSE)
  }
  names(ddf) <- colnames(Xk)
  QM <- NA_real_; QMdf <- c(NA_integer_, NA_integer_); QMp <- NA_real_
  if (p > 1L) {
    btt <- 2:p; q <- p - 1L
    QM <- sum(bs[btt] * solve(A[btt, btt, drop = FALSE], bs[btt]))
    if (test == "t") { QM <- QM / q; QMdf <- c(q, min(ddf[btt])); QMp <- stats::pf(QM, q, QMdf[2], lower.tail = FALSE) }
    else { QMdf <- c(q, NA_integer_); QMp <- stats::pchisq(QM, q, lower.tail = FALSE) }
  }
  fe <- metaUI_che_eval(st, c(0, 0))
  QE <- max(0, fe$rWr)
  logdet_xx <- 2 * sum(log(abs(diag(qr(Xs)$qr)[seq_len(p)])))
  ll <- -1/2 * (k - p) * log(2 * base::pi) + 1/2 * logdet_xx + fin$ll - (k - p) * log(s)
  bm <- matrix(b, dimnames = list(colnames(Xk), NULL))
  structure(list(b = bm, beta = bm, se = se, zval = zval, pval = pval, ci.lb = b - crit * se, ci.ub = b + crit * se, vb = vb,
    sigma2 = th * s^2, sigma2_fixed = fixed, s.nlevels = c(m, k), k = k, p = p, m = m, method = "REML",
    test = test, dfs = dfs, ddf = ddf, level = alpha, int.only = p == 1L,
    QE = QE, QEp = if (k - p >= 1L) stats::pchisq(QE, df = k - p, lower.tail = FALSE) else NA_real_,
    QM = QM, QMdf = QMdf, QMp = QMp, ll = c(REML = ll), parms = p + if (singletons || ridge_flat) 1L else sum(!fixed),
    typical = metaUI_che_typical(st) * s^2, rho = rho,
    yi = yk, vi = vk, X = Xk, yi.f = y, not.na = keep, study = st_id, study_levels = study_levels, grp = grp,
    centre = centre, scale = s, shift_x = shift_x, scale_x = scale_x, T_mat = Tm, Xs = Xs, ys = ys, vs = vs,
    sigma2s = th, bs = bs, vbs = A, optimum = list(how = best$how, convergence = best$conv, candidates = length(candidates))), class = "metaUI_che")
}

# New moderator rows in original units, with the intercept, as predict.metaUI_rma_uni() reads newmods.
metaUI_newmods <- function(object, newmods, intercept = TRUE) {
  p <- object$p
  if (is.null(newmods)) return(if (p == 1L) matrix(1, 1L, 1L) else object$X)
  if (p == 1L) stop("Cannot specify new moderator values for models without moderators.", call. = FALSE)
  if (!is.numeric(newmods)) stop("newmods must be numeric.", call. = FALSE)
  X_new <- if (p == 2L && NCOL(newmods) == 1L) cbind(c(newmods)) else if (is.matrix(newmods)) newmods else rbind(newmods)
  if (is.matrix(newmods)) colnames(X_new) <- colnames(newmods)
  cn <- colnames(X_new)
  if (!is.null(cn) && any(nzchar(cn))) {
    target_names <- if (ncol(X_new) == p - 1L) rownames(object$beta)[-1L] else if (ncol(X_new) == p) rownames(object$beta) else NULL
    if (!is.null(target_names)) {
      if (any(!nzchar(cn)) || anyDuplicated(cn) > 0L || !all(cn %in% target_names))
        stop("newmods column names must uniquely match the model coefficients: ", paste(target_names, collapse = ", "), ".", call. = FALSE)
      X_new <- X_new[, target_names, drop = FALSE]
    }
  }
  if (ncol(X_new) == p - 1L) X_new <- cbind(if (isTRUE(intercept)) 1 else 0, X_new)
  if (ncol(X_new) != p) stop("newmods has ", ncol(X_new), " columns; the model has ", p, " coefficients (", p - 1L, " moderators).", call. = FALSE)
  X_new
}

# Predictions in the standardized coordinates of the fit: estimates, standard errors and the critical
# value's df as metafor's predict.rma() sets them for rma.mv fits (the smallest df of the coefficients
# that the new row uses), and prediction intervals with every variance component.
#' @exportS3Method stats::predict
predict.metaUI_che <- function(object, newmods = NULL, intercept = TRUE, level = (1 - object$level) * 100, transf = NULL, targs = NULL, ...) {
  alpha <- metaUI_level_alpha(level)
  X_new <- metaUI_newmods(object, newmods, intercept)
  Xs_new <- X_new %*% object$T_mat
  s <- object$scale
  pred <- s * c(Xs_new %*% object$bs) + object$centre * X_new[, 1]
  vpred <- s^2 * rowSums((Xs_new %*% object$vbs) * Xs_new)
  vpred[vpred < 0] <- NA_real_
  se <- sqrt(vpred)
  if (object$test == "t") {
    ddf <- if (length(object$ddf) == 1L) rep(object$ddf, nrow(X_new)) else
      apply(X_new, 1L, function(x) if (any(x != 0)) min(object$ddf[x != 0]) else NA_real_)
    ddf[is.na(ddf)] <- object$k - object$p
    crit <- ifelse(ddf > 0, stats::qt(alpha / 2, df = pmax(ddf, 1), lower.tail = FALSE), NA_real_)
  } else {
    ddf <- rep(NA_real_, nrow(X_new)); crit <- stats::qnorm(alpha / 2, lower.tail = FALSE)
  }
  pi_se <- sqrt(vpred + sum(object$sigma2))
  out <- list(pred = pred, se = se, ci.lb = pred - crit * se, ci.ub = pred + crit * se,
    pi.lb = pred - crit * pi_se, pi.ub = pred + crit * pi_se, ddf = ddf, level = 1 - alpha)
  if (!is.null(transf) && !isFALSE(transf)) {
    transf <- match.fun(transf)
    is_int_transf <- isNamespaceLoaded("metafor") && {
      mns <- asNamespace("metafor")
      dep <- deparse(transf)
      int_nms <- c("transf.exp.int", "transf.ilogit.int", "transf.iprobit.int", "transf.ztor.int",
        "transf.iarcsin.int", "transf.iahw.int", "transf.iabt.int", "transf.dtocles.int",
        "transf.exp.mode", "transf.ilogit.mode", "transf.iprobit.mode", "transf.ztor.mode",
        "transf.iarcsin.mode", "transf.iahw.mode", "transf.iabt.mode")
      any(vapply(int_nms, function(nm) exists(nm, envir = mns, inherits = FALSE) &&
        identical(deparse(get(nm, envir = mns, inherits = FALSE)), dep), logical(1)))
    }
    apply_tr <- function(v) vapply(v, function(x) if (is.null(targs)) transf(x) else transf(x, targs), numeric(1))
    cols <- if (is_int_transf) c("pred", "ci.lb", "ci.ub") else c("pred", "ci.lb", "ci.ub", "pi.lb", "pi.ub")
    out[cols] <- lapply(out[cols], apply_tr)
    out$se <- rep(NA_real_, length(pred))
    pairs <- if (is_int_transf) list(c("ci.lb", "ci.ub")) else list(c("ci.lb", "ci.ub"), c("pi.lb", "pi.ub"))
    for (pair in pairs) {
      lower <- pmin(out[[pair[1]]], out[[pair[2]]]); upper <- pmax(out[[pair[1]]], out[[pair[2]]])
      out[[pair[1]]] <- lower; out[[pair[2]]] <- upper
    }
    if (is_int_transf) { out$pi.lb <- NULL; out$pi.ub <- NULL }
  }
  out
}
#' @exportS3Method stats::coef
coef.metaUI_che <- function(object, ...) stats::setNames(c(object$beta), rownames(object$beta))
#' @exportS3Method stats::vcov
vcov.metaUI_che <- function(object, ...) object$vb
#' @exportS3Method stats::fitted
fitted.metaUI_che <- function(object, ...) object$scale * c(object$Xs %*% object$bs) + object$centre
#' @exportS3Method stats::residuals
residuals.metaUI_che <- function(object, ...) object$scale * (object$ys - c(object$Xs %*% object$bs))
#' @exportS3Method stats::logLik
logLik.metaUI_che <- function(object, REML = TRUE, ...) {
  if (!isTRUE(REML)) stop("logLik(REML = FALSE) is not available for REML-only metaUI_che fits.", call. = FALSE)
  structure(unname(object$ll["REML"]), nall = object$k, nobs = object$k - object$p, df = object$parms, class = "logLik")
}

# Per-study pieces of the GLS estimate at the fitted variance components, for leaving studies out with those
# components held fixed: a = 1'M_s^-1 1, c = 1'M_s^-1 (y - centre), d = (y - centre)'M_s^-1 (y - centre).
metaUI_che_blocks <- function(fit) {
  n_s <- tabulate(fit$grp, fit$m)
  st <- list(rho = fit$rho, grp = fit$grp, n_s = n_s, sv = sqrt(fit$vs), vs = fit$vs)
  ops <- metaUI_che_ops(st, fit$sigma2s)
  sy <- ops$split(fit$ys)
  bf <- ops$beta * ops$f
  s <- fit$scale
  data.frame(study = as.character(fit$study_levels), key = sprintf("g:%d", seq_len(fit$m)), n = n_s, a = bf / s^2, c = bf * sy$bar[, 1] / s,
    d = rowsum(sy$Z[, 1] * sy$NZ[, 1], fit$grp, reorder = FALSE)[, 1] + bf * sy$bar[, 1]^2, row.names = NULL, stringsAsFactors = FALSE)
}

# Cluster-robust (CR2) inference by study for a CHE fit, as clubSandwich::vcovCR(type = "CR2") with the
# fitted model as working model, and Satterthwaite df as coef_test() and linear_contrast() compute them
# (checked against clubSandwich 0.7.0). Works in the fit's standardized coordinates, so that neither large
# moderator values (years) nor small variances lose precision, and reports coefficients in original units.
# The adjustment A_j = (I - H_jj)^-1/2 (symmetric, relative to the working covariance) drops eigenvalues of
# the dimensionless leverage complement K_j = I - R_j^-T X_j B X_j' R_j^-1 below 1e-12, and evaluates G_j^-1/2
# via the SVD of Z_j = (R_j R_j') U_1 Lambda_1^1/2 with rows ordered by decreasing variance so extreme
# intra-study variance ratios do not square the condition number. With leverage 1 (a study alone in its
# category) a contrast's robust variance is 0, and its standard error and df are then NA, as are df <= 0.
# Returns the robust coefficient table (b, se, ddf, ci.lb, ci.ub, pval) with the pieces that
# metaUI_che_contrasts() and metaUI_che_htz() need: per-study EK (exact factor of E_j (M_j - X_j B X_j') E_j'),
# E_j X_j L, E_j e_j and L, with E_j = B X_j'W_j A_j, B = L L' the model-based covariance (bread) and R_j'R_j = M_j.
metaUI_che_cr2 <- function(fit) {
  if (!inherits(fit, "metaUI_che")) stop("Need a metaUI_che fit.", call. = FALSE)
  p <- fit$p; m <- fit$m; k <- fit$k; th <- fit$sigma2s; rho <- fit$rho
  Xs <- fit$Xs; vs <- fit$vs; sv <- sqrt(vs)
  e <- fit$ys - c(Xs %*% fit$bs)
  B <- fit$vbs
  L <- t(chol(B))
  rows <- split(seq_len(k), fit$grp)
  EK <- matrix(0, p, k)
  EXL <- array(0, c(p, p, m))
  Ee <- matrix(0, p, m)
  for (j in seq_len(m)) {
    i <- rows[[j]]
    if (length(i) == 1L) {
      Xj <- Xs[i, , drop = FALSE]
      Mj <- vs[i] + th[1] + th[2]
      hj <- sum((Xj %*% L)^2) / Mj
      if (1 - hj > 1e-12) {
        XWA <- t(Xj) / (Mj * sqrt(1 - hj))
        EK[, i] <- (B %*% t(Xj)) / sqrt(Mj)
      } else {
        XWA <- matrix(0, p, 1L)
      }
    } else {
      i <- i[order(vs[i], decreasing = TRUE)]
      Xj <- Xs[i, , drop = FALSE]
      Mj <- rho * tcrossprod(sv[i]) + th[1]; diag(Mj) <- vs[i] + th[1] + th[2]
      sc_j <- max(diag(Mj))
      Rj <- chol(Mj / sc_j)
      Xt <- backsolve(Rj, Xj, transpose = TRUE)
      Kj <- diag(length(i)) - tcrossprod(Xt %*% L) / sc_j
      ek <- eigen((Kj + t(Kj)) / 2, symmetric = TRUE)
      keep <- ek$values > 1e-12
      if (any(keep)) {
        # G_j = (R_j R_j') K_j (R_j R_j') = Z_j Z_j'; SVD of Z_j avoids squaring cond(M_j), and
        # G_j^-1/2 Z_j = U V' gives E_j (M_j - X_j B X_j') E_j' = B Xt' U U' Xt B / sc_j without cancellation.
        Z <- tcrossprod(Rj) %*% (ek$vectors[, keep, drop = FALSE] * rep(sqrt(ek$values[keep]), each = length(i)))
        svz <- svd(Z, nu = sum(keep), nv = 0L)
        keep_sv <- svz$d > 0
        U <- svz$u[, keep_sv, drop = FALSE]
        XWA <- crossprod(U %*% ((1 / svz$d[keep_sv]) * crossprod(U, Xt)), Rj) / sc_j
        EK[, i] <- (B %*% crossprod(Xt, U) %*% t(U)) / sqrt(sc_j)
      } else {
        XWA <- matrix(0, p, length(i))
      }
    }
    Ej <- B %*% XWA
    Ee[, j] <- Ej %*% e[i]
    EXL[, , j] <- Ej %*% Xj %*% L
  }
  Vs <- tcrossprod(Ee); Vs <- (Vs + t(Vs)) / 2
  out <- list(model = fit, cr2 = list(EK = EK, EXL = EXL, Ee = Ee, L = L, Vs = Vs), level = .05, k = k, p = p, m = m, X = fit$X, test = "t")
  class(out) <- "metaUI_che_robust"
  s <- fit$scale; Tm <- fit$T_mat
  vb <- s^2 * Tm %*% Vs %*% t(Tm); vb <- (vb + t(vb)) / 2
  dimnames(vb) <- dimnames(fit$vb)
  co <- metaUI_che_contrasts(out, diag(p), alpha = out$level)
  out[c("b", "beta", "vb", "se", "ddf", "dfs", "zval", "pval", "ci.lb", "ci.ub")] <- list(fit$b, fit$beta, vb, co$SE, co$df, co$df,
    co$Est / co$SE, ifelse(is.na(co$df), NA_real_, 2 * stats::pt(abs(co$Est / co$SE), df = pmax(co$df, 1e-300), lower.tail = FALSE)),
    co$CI_L, co$CI_U)
  out$QM <- NA_real_; out$QMdf <- c(NA_real_, NA_real_); out$QMp <- NA_real_
  out
}

# Satterthwaite df of the contrasts Cs %*% bs (rows of Cs, standardized coordinates) under CR2, as
# clubSandwich::linear_contrast(test = "Satterthwaite"): per contrast, with g_j = c'E_j(M_j - X_j B X_j')E_j'c >= 0
# (from EK without s_j - d_j cancellation) and h_j = L'X_j'E_j'c over studies,
# df = (sum g)^2 / (sum g^2 + sum_{j != l} (h_j' h_l)^2).
# Memory grows with studies x coefficients^2 at most; no studies x studies object is formed.
metaUI_che_cr2_df <- function(robust, Cs) {
  cr <- robust$cr2; p <- robust$p; m <- robust$m; grp <- robust$model$grp
  Cs <- matrix(Cs, ncol = p)
  g_mat <- matrix(t(rowsum(t((Cs %*% cr$EK)^2), grp, reorder = FALSE)), nrow = nrow(Cs))
  H <- Cs %*% matrix(cr$EXL, nrow = p)
  vapply(seq_len(nrow(Cs)), function(r) {
    gr <- g_mat[r, ]
    Hr <- matrix(H[r, ], nrow = p)
    d <- colSums(Hr^2)
    big <- which(d > 0.25 * sum(d))
    rest <- if (length(big)) setdiff(seq_len(m), big) else seq_len(m)
    off <- 0
    if (length(rest)) {
      Hrest <- Hr[, rest, drop = FALSE]
      off <- max(0, sum(tcrossprod(Hrest)^2) - sum(d[rest]^2))
      if (length(big)) off <- off + 2 * sum(crossprod(Hr[, big, drop = FALSE], Hrest)^2)
    }
    if (length(big) > 1L) {
      Gbb <- crossprod(Hr[, big, drop = FALSE]); diag(Gbb) <- 0
      off <- off + sum(Gbb^2)
    }
    sum(gr)^2 / (sum(gr^2) + off)
  }, numeric(1))
}

# Estimates, CR2 standard errors, Satterthwaite df and intervals of the contrasts C %*% beta (rows of C, original
# coefficients), as clubSandwich::linear_contrast() gives them. A contrast whose robust variance is zero up to
# machine precision or whose df is not positive has NA standard error, df and interval.
metaUI_che_contrasts <- function(robust, C, alpha = .05) {
  if (!inherits(robust, "metaUI_che_robust")) stop("Need a metaUI_che_robust fit.", call. = FALSE)
  fit <- robust$model
  C <- matrix(as.numeric(C), ncol = fit$p)
  Cs <- C %*% fit$T_mat
  df <- metaUI_che_cr2_df(robust, Cs)
  est <- fit$scale * c(Cs %*% fit$bs) + fit$centre * C[, 1]
  rvar <- if (!is.null(robust$cr2$Ee)) rowSums((Cs %*% robust$cr2$Ee)^2) else rowSums((Cs %*% robust$cr2$Vs) * Cs)
  mvar <- if (!is.null(robust$cr2$L)) rowSums((Cs %*% robust$cr2$L)^2) else rowSums((Cs %*% fit$vbs) * Cs)
  degenerate <- !is.finite(rvar) | !is.finite(df) | df <= 0 | rvar <= (.Machine$double.eps)^2 * pmax(mvar, 0)
  se <- ifelse(degenerate, NA_real_, fit$scale * sqrt(pmax(rvar, 0)))
  df[degenerate] <- NA_real_
  crit <- ifelse(is.na(df), NA_real_, stats::qt(alpha / 2, df = pmax(df, 1e-300), lower.tail = FALSE))
  data.frame(Est = est, SE = se, df = df, CI_L = est - crit * se, CI_U = est + crit * se)
}

# clubSandwich's HTZ Wald test (CR2; Tipton & Pustejovsky 2015, doi:10.3102/1076998615606099) of
# C %*% beta = 0 (rows of C, original coefficients; default: every coefficient but the intercept), as
# clubSandwich::Wald_test(test = "HTZ"), with the variance sum taken by small matrix contractions instead
# of a q x q x studies x studies array. Errors when the working or robust covariance of the constraints is
# singular, or the variance sum is degenerate.
metaUI_che_htz <- function(robust, C = NULL) {
  if (!inherits(robust, "metaUI_che_robust")) stop("Need a metaUI_che_robust fit.", call. = FALSE)
  fit <- robust$model; p <- fit$p; m <- fit$m; cr <- robust$cr2; grp <- fit$grp
  if (is.null(C)) C <- diag(p)[-1L, , drop = FALSE]
  C <- matrix(as.numeric(C), ncol = p)
  q <- nrow(C)
  if (!q || qr(C)$rank != q) stop("Invalid constraints.", call. = FALSE)
  Cs <- C %*% fit$T_mat
  CEK <- Cs %*% cr$EK
  G <- lapply(split(seq_len(fit$k), grp), function(i) tcrossprod(CEK[, i, drop = FALSE]))
  Hall <- Cs %*% matrix(cr$EXL, nrow = p)
  H <- lapply(seq_len(m), function(j) matrix(Hall[, (j - 1L) * p + seq_len(p)], nrow = q))
  Omega <- Reduce(`+`, G)
  eig <- eigen((Omega + t(Omega)) / 2, symmetric = TRUE)
  if (max(eig$values) <= 0 || min(eig$values) <= max(eig$values) * 1e-10)
    stop("Working covariance is singular or ill-conditioned.", call. = FALSE)
  Aq <- (eig$vectors * rep(1 / sqrt(eig$values), each = q)) %*% t(eig$vectors)
  H <- lapply(H, function(h) Aq %*% h)
  G <- lapply(G, function(g) Aq %*% g %*% Aq)
  # Diagonal j == l terms from G_j = D_j - H_j H_j' >= 0 (zero cancellation) plus off-diagonal j != l
  # terms with dominant H_j studies separated so ||H_1||^4 does not cancel against itself.
  total <- sum(vapply(G, function(g) sum(g^2) + sum(diag(g))^2, numeric(1)))
  h_norm2 <- vapply(H, function(h) sum(h^2), numeric(1))
  big <- which(h_norm2 > 0.25 * sum(h_norm2))
  rest <- if (length(big)) setdiff(seq_len(m), big) else seq_len(m)
  if (length(rest) > 1L) {
    K <- tcrossprod(matrix(vapply(H[rest], as.numeric, numeric(q * p)), nrow = q * p))
    dim(K) <- c(q, p, q, p)
    rest_all <- sum(K * aperm(K, c(3, 2, 1, 4))) + sum(K^2)
    rest_diag <- sum(vapply(H[rest], function(h) sum(tcrossprod(h)^2) + sum(h^2)^2, numeric(1)))
    total <- total + max(0, rest_all - rest_diag)
  }
  pair_term <- function(h1, h2) { M <- tcrossprod(h1, h2); sum(M * t(M)) + sum(diag(M))^2 }
  for (jb in big) for (jr in rest) total <- total + 2 * pair_term(H[[jb]], H[[jr]])
  if (length(big) > 1L) {
    for (a in seq_len(length(big) - 1L)) for (b in (a + 1L):length(big))
      total <- total + 2 * pair_term(H[[big[a]]], H[[big[b]]])
  }
  if (!is.finite(total) || total <= 0) stop("HTZ variance calculation is degenerate.", call. = FALSE)
  nu <- q * (q + 1) / total
  df <- nu - q + 1
  b <- c(Cs %*% fit$bs) + fit$centre / fit$scale * C[, 1]
  S <- if (!is.null(cr$Ee)) tcrossprod(Cs %*% cr$Ee) else Cs %*% cr$Vs %*% t(Cs)
  if (rcond(S) < 1e-12) stop("Robust covariance is singular or ill-conditioned.", call. = FALSE)
  Q <- sum(b * solve(S, b))
  statistic <- max(df / nu, 0) * Q / q
  data.frame(statistic = statistic, df_num = q, df_denom = df,
    p_value = if (df > 0) stats::pf(statistic, q, df, lower.tail = FALSE) else NA_real_)
}

# Egger's regression test as metafor::regtest(model = "lm") computes it (verified against metafor 5.2.1,
# bit for bit): weighted least squares of the effects on their standard errors, weights 1 / SE^2, with a
# multiplicative dispersion (`tau`, the residual standard error); meta's k.min = 3. Standard errors must
# be positive and finite.
metaUI_egger <- function(y, se) {
  valid_num <- function(x) is.numeric(x) || (is.logical(x) && all(is.na(x)))
  if (!valid_num(y) || !valid_num(se))
    stop("Egger's test needs numeric effects and standard errors.", call. = FALSE)
  if (length(y) != length(se))
    stop("Effects and standard errors must have the same length.", call. = FALSE)
  keep <- !is.na(y) & !is.na(se)
  if (any(!keep)) warning(sum(!keep), " observation(s) dropped due to missing values")
  y <- as.numeric(y[keep]); se <- as.numeric(se[keep])
  if (any(!is.finite(y)) || any(!is.finite(se) | se <= 0))
    stop("Egger's test needs finite effects and positive, finite standard errors.", call. = FALSE)
  if (length(y) < 3L) return(list(k = length(y), k.min = 3))
  if (length(unique(se)) == 1L)
    stop("Test for small-study effects not feasible as all studies have the same precision.", call. = FALSE)
  vi <- se^2
  X <- cbind(intrcpt = 1, sei = sqrt(vi))
  rank_error <- function() stop("Model matrix no longer of full rank after addition of predictor. Cannot fit model.", call. = FALSE)
  if (qr(X, tol = 1e-07)$rank < 2L) rank_error()
  fit <- stats::lm.wfit(X, y, 1 / vi)
  if (fit$rank < 2L) rank_error()
  df <- fit$df.residual
  resvar <- sum(fit$weights * fit$residuals^2) / df
  se_coef <- sqrt(diag(chol2inv(fit$qr$qr[1:2, 1:2, drop = FALSE])) * resvar)
  est <- fit$coefficients[fit$qr$pivot[1:2]]
  t_value <- est[2] / se_coef[2]
  list(estimate = c(bias = unname(est[2]), se.bias = se_coef[2]), tau = sqrt(resvar),
       statistic = unname(t_value), p.value = 2 * stats::pt(abs(unname(t_value)), df, lower.tail = FALSE))
}

# The Vevea-Hedges (1995) step-function selection model without moderators, as weightr::weightfunct()
# fits it (adapted from weightr 2.0.2, Coburn & Vevea, GPL-2 | GPL-3; verified bit for bit): one-sided
# p-values 1 - pnorm(effect / sqrt(v)) fall in the intervals (steps[j - 1], steps[j]] (the first
# p <= steps[1]), the unadjusted model is the ordinary ML random-effects (fe = FALSE) or common-effect
# (fe = TRUE) model, and both models are maximised by optim(L-BFGS-B) from weightr's starting values and
# bounds, with Wald standard errors from the numerical Hessian. weightr's dense Q test is left out.
# Stricter than weightr, so that a failed fit never shows an interval: the call stops when either
# optimisation does not converge (any optim code other than 0, such as 52, an abnormal line search),
# when either Hessian is not positive definite or gives a non-finite standard error (weightr then
# warns "NaNs produced", which metaUI also treats as a failed fit), and when a selection weight sits
# at its lower bound of 0.01. Steps must lie in (0, 1].
# The adjusted mean and its 95% Wald interval are `est`, `se`, `ci.lb` and `ci.ub`; weightr's
# `output_adj`, `output_unadj`, `adj_est`, `adj_se`, `ci.lb_adj` and related parts are kept, with named
# parameters (tau2, mean, w2, ...).
# Reliability gates for metaUI_weightfunct_fit(), split out so they can be tested deterministically
# on synthetic optim outputs independent of platform libm rounding.
metaUI_weightfunct_wald_se <- function(out, label) {
  if (!is.list(out) || !identical(as.integer(out$convergence), 0L))
    stop("The ", label, " selection-model likelihood was not maximised (optim code ", out$convergence,
      if (!is.null(out$message) && nzchar(out$message)) paste0(": ", out$message), "). Do not interpret its estimate or interval.", call. = FALSE)
  h <- out$hessian
  pd <- is.matrix(h) && nrow(h) == ncol(h) && all(is.finite(h)) && !inherits(tryCatch(chol(h), error = function(e) e), "error")
  se <- if (pd) suppressWarnings(sqrt(diag(solve(h)))) else NA_real_
  if (!pd || any(!is.finite(se)))
    stop("Unreliable fit: the ", label, " selection model's Hessian is not positive definite, so its standard errors could not be computed. Do not interpret its estimate or interval.", call. = FALSE)
  stats::setNames(se, names(out$par))
}

metaUI_weightfunct_check_bound <- function(par, weight_names, bound = 0.01, tol = 1e-8) {
  weights <- par[weight_names]
  if (any(!is.finite(weights)) || any(weights <= bound + tol))
    stop("Unreliable fit: a selection weight sits at its lower bound (", bound, "), where Wald intervals are not valid. Do not interpret its estimate or interval.", call. = FALSE)
  weights
}

metaUI_weightfunct_fit <- function(effect, v, steps = c(0.025, 1), fe = FALSE) {
  if (!is.logical(fe) || length(fe) != 1L || is.na(fe)) stop("fe must be TRUE or FALSE.", call. = FALSE)
  valid_num <- function(x) is.numeric(x) || (is.logical(x) && all(is.na(x)))
  if (!valid_num(effect) || !valid_num(v))
    stop("effect and v must be numeric.", call. = FALSE)
  if (length(effect) != length(v))
    stop("Your vector of effect sizes and your vector of sampling variances are not the same length. Please check your data.", call. = FALSE)
  if (!is.numeric(steps) || !length(steps) || anyNA(steps)) stop("p-value steps must be numbers between 0 and 1.", call. = FALSE)
  # As weightr: rows with a missing effect or variance are dropped.
  missing <- is.na(effect) | is.na(v)
  removed <- if (any(missing)) which(missing)
  effect <- as.numeric(effect[!missing]); v <- as.numeric(v[!missing])
  if (!length(effect)) stop("No effects with both an estimate and a sampling variance.", call. = FALSE)
  if (identical(effect, v))
    stop("Your vector of effect sizes is exactly the same as your vector of sampling variances. Please check your data.", call. = FALSE)
  if (min(v) < 0) stop("Sampling variances cannot be negative. Please check your data.", call. = FALSE)
  if (any(!is.finite(effect)) || any(!is.finite(v) | v <= 0))
    stop("The selection model needs finite effects and positive, finite sampling variances.", call. = FALSE)
  if (max(steps) != 1) steps <- c(steps, 1)
  if (max(steps) > 1 || min(steps) <= 0) stop("p-value steps must be bounded by 0 and 1 (a cutpoint of 0 is not allowed).", call. = FALSE)
  if (length(unique(steps)) != length(steps)) stop("Two or more p-value cutpoints are identical.", call. = FALSE)
  steps <- sort(steps)
  nsteps <- length(steps)
  if (nsteps < 2L) stop("Give at least one p-value cutpoint below 1.", call. = FALSE)
  k <- length(effect)
  si <- sqrt(v)
  p <- 1 - pnorm(effect / sqrt(v))
  # Interval j holds steps[j - 1] < p <= steps[j]; the first interval p <= steps[1].
  wt <- findInterval(p, steps[-nsteps], left.open = TRUE) + 1L
  counts <- tabulate(wt, nsteps)
  if (any(counts == 0L))
    warning("At least one of the p-value intervals contains no effect sizes, leading to estimation problems. Consider re-specifying the cutpoints.", call. = FALSE)
  if (any(counts > 0L & counts <= 3L))
    warning("At least one of the p-value intervals contains three or fewer effect sizes, which may lead to estimation problems. Consider re-specifying the cutpoints.", call. = FALSE)
  # Lower limits of the p-value intervals on the effect scale, as weightr computes them.
  cut_bi <- lapply(steps[-nsteps], function(s) -si * qnorm(s))
  first_var <- if (fe) 0L else 1L
  neglike_unadj <- function(pars) {
    eta <- if (fe) sqrt(v) else sqrt(v + pars[1])
    mn <- pars[first_var + 1L]
    1/2 * sum(((effect - mn) / eta)^2) + sum(log(eta))
  }
  neglike_adj <- function(pars) {
    vc <- if (fe) 0 else pars[1]
    mn <- pars[first_var + 1L]
    w <- c(1, pars[first_var + 1L + seq_len(nsteps - 1L)])
    a <- sum(log(w[wt]))
    eta <- if (fe) sqrt(v) else sqrt(v + vc)
    b <- 1/2 * sum(((effect - mn) / eta)^2)
    c <- sum(log(eta))
    swbij <- 0 + w[1] * (1 - pnorm((cut_bi[[1]] - mn) / eta))
    if (nsteps > 2L) for (j in 2:(nsteps - 1L))
      swbij <- swbij + w[j] * (pnorm((cut_bi[[j - 1L]] - mn) / eta) - pnorm((cut_bi[[j]] - mn) / eta))
    swbij <- swbij + w[nsteps] * pnorm((cut_bi[[nsteps - 1L]] - mn) / eta)
    -a + b + c + sum(log(swbij))
  }
  start <- c(mean(v) / 4, mean(effect), rep(0, nsteps - 1L))
  weight_names <- paste0("w", seq_len(nsteps - 1L) + 1L)
  if (fe) {
    unadj <- stats::optim(par = c(mean = start[2]), fn = neglike_unadj, lower = -Inf, method = "L-BFGS-B", hessian = TRUE)
    adj <- stats::optim(par = stats::setNames(start[-1], c("mean", weight_names)), fn = neglike_adj,
      lower = c(-Inf, rep(0.01, nsteps - 1L)), method = "L-BFGS-B", hessian = TRUE)
  } else {
    unadj <- stats::optim(par = c(tau2 = start[1], mean = start[2]), fn = neglike_unadj, lower = c(0, -Inf), method = "L-BFGS-B", hessian = TRUE)
    adj <- stats::optim(par = stats::setNames(start, c("tau2", "mean", weight_names)), fn = neglike_adj,
      lower = c(0, -Inf, rep(0.01, nsteps - 1L)), method = "L-BFGS-B", hessian = TRUE)
  }
  unadj_se <- metaUI_weightfunct_wald_se(unadj, "unadjusted")
  adj_se <- metaUI_weightfunct_wald_se(adj, "adjusted")
  weights <- metaUI_weightfunct_check_bound(adj$par, weight_names)
  z <- stats::qnorm(.975)
  est <- unname(adj$par["mean"]); se <- unname(adj_se["mean"])
  list(est = est, se = se, ci.lb = est - z * se, ci.ub = est + z * se,
    tau2 = if (fe) 0 else unname(adj$par["tau2"]), weights = weights, k = k, steps = steps, fe = fe,
    counts = counts, p = p, removed = removed,
    output_unadj = unadj, output_adj = adj,
    unadj_est = cbind(unadj$par), unadj_se = cbind(unadj_se), adj_est = cbind(adj$par), adj_se = cbind(adj_se),
    ci.lb_unadj = cbind(unadj$par - z * unadj_se), ci.ub_unadj = cbind(unadj$par + z * unadj_se),
    ci.lb_adj = cbind(adj$par - z * adj_se), ci.ub_adj = cbind(adj$par + z * adj_se))
}

# Summary-centred normal pseudo-CI; grey p < .05 contours centred on zero.
# The two centres deliberately differ, as in meta::funnel.meta.
metaUI_funnel_ticks <- function(se) {
  upper <- max(se[is.finite(se)], 0)
  ticks <- pretty(c(0, upper), n = 5)
  ticks[ticks >= 0 & ticks <= upper]
}

# The first spot whose text box holds no obstacle; failing that, the spot with the fewest.
metaUI_label_spot <- function(spots, width, height, obstacles, pad = 0) {
  inside <- vapply(seq_len(nrow(spots)), function(i) {
    left <- spots$x[i] - spots$hjust[i] * width
    sum(obstacles$x >= left - pad & obstacles$x <= left + width + pad & abs(obstacles$y - spots$y[i]) <= height / 2)
  }, numeric(1))
  spots[which.min(inside), , drop = FALSE]
}

# How each fitting scale is shown to visitors. Correlations are fitted as Fisher z and shown as r;
# odds and risk ratios are fitted as logs and shown as ratios, with no effect at 1. Slopes,
# variances and test statistics have no equivalent on the shown scale and stay on the fitting
# scale, named by `fit` (HTML) where it differs from the shown one.
metaUI_scale <- function(type) {
  type <- as.character(type[1])
  switch(type,
    ZCOR = list(type = type, fit = "Fisher <i>z</i>", back = tanh, null = 0, ratio = FALSE),
    OR = list(type = type, fit = "log odds ratio", back = exp, null = 1, ratio = TRUE, name = "odds ratio"),
    RR = list(type = type, fit = "log risk ratio", back = exp, null = 1, ratio = TRUE, name = "risk ratio"),
    list(type = type, fit = "", back = identity, null = 0, ratio = FALSE))
}
metaUI_show <- function(x, df) metaUI_scale(df$metaUI__es_type[1])$back(x)

# Correlations are fitted as Fisher's z (es_type "ZCOR") unless the authors chose the r scale ("COR"):
# supplied r and its variance, to the fitting scale.
metaUI_r_to_fit <- function(y, v, fitting) if (identical(fitting, "ZCOR")) list(y = atanh(y), v = v / (1 - y^2)^2) else list(y = y, v = v)

# Publication-bias methods assume standard errors that do not depend on the effect, which r-scale
# variances do. Correlations fitted on r (es_type "COR") go to Fisher's z for them, effect by effect and
# before any averaging, as prepare_data() would convert them; correlations of -1 or 1 have no z and are left out.
metaUI_bias_roles <- c("Trim-and-fill", "P-uniform star", "Hedges-Vevea Selection Model", "Precision Effect Test",
  "Precision Effect Estimate using Standard Error", "P-Curve (first value)", "P-Curve (last value)")
metaUI_bias_data <- function(df) {
  if (!nrow(df) || !identical(as.character(df$metaUI__es_type[1]), "COR")) return(df)
  keep <- abs(df$metaUI__effect_size) < 1
  out <- df[keep, , drop = FALSE]
  fit <- metaUI_r_to_fit(out$metaUI__effect_size, out$metaUI__variance, "ZCOR")
  out$metaUI__effect_size <- fit$y; out$metaUI__variance <- fit$v; out$metaUI__se <- sqrt(fit$v)
  out$metaUI__es_type <- rep("ZCOR", nrow(out))
  out
}
# " (Fisher z)" or " (log odds ratio)" after a statistic that stays on the fitting scale; "" otherwise.
metaUI_fit_suffix <- function(df) { fit <- metaUI_scale(df$metaUI__es_type[1])$fit; if (nzchar(fit)) paste0(" (", fit, ")") else "" }

# Ticks for a ratio axis drawn on the log scale (limits are logs): evenly spaced ratios for a
# narrow range, else the finest of 1-1.5-2-3-5-7, 1-2-5, 1-3 and 1 steps per decade that keeps n + 2 ticks at most.
metaUI_ratio_ticks <- function(limits, n = 5) {
  lo <- exp(limits[1]); hi <- exp(limits[2])
  if (diff(limits) < log(4)) { ticks <- pretty(c(lo, hi), n); return(ticks[ticks > 0 & ticks >= lo & ticks <= hi]) }
  powers <- 10^(floor(log10(lo)):ceiling(log10(hi)))
  for (steps in list(c(1, 1.5, 2, 3, 5, 7), c(1, 2, 5), c(1, 3), 1)) {
    ticks <- sort(unique(signif(as.vector(outer(steps, powers)), 6)))
    ticks <- ticks[ticks >= lo & ticks <= hi]
    if (length(ticks) <= n + 2L) break
  }
  ticks
}
metaUI_tick_labels <- function(x) metaUI_minus(format(x, trim = TRUE, drop0trailing = TRUE))

# The equivalence region for a bound: symmetric around 0, or around 1 on the log scale for ratios.
# For ratios, 0.8 and 1.25 name the same pair.
metaUI_bounds <- function(bound, ratio = FALSE) if (ratio) sort(c(1 / bound, bound)) else c(-bound, bound)

# Two decimals, or three where an interval is too narrow for two to show it.
metaUI_digits <- function(lcl, ucl) {
  width <- ucl - lcl
  if (any(is.finite(width) & width < .05)) 3L else 2L
}

# Typography shared by the base-graphics plots (forest, funnel, p-curve): sizes in points as the
# earlier ggplot2 theme set them (axis text 14 pt, titles 14.5 pt, labels about 14 pt).
metaUI_pt <- function(points) points / 12

# Draws the funnel plot on the current device with base graphics.
# width: the plot's width on screen in pixels, which sets how much of the axis a label covers.
# back: draw on the fitting scale, where the limits are straight, with the axis labelled in r
# (TRUE or "ZCOR") or as ratios ("OR", "RR").
# Returns, invisibly, what it drew: the points, the two centres, the axis ticks and the labels.
metaUI_funnel <- function(fit, xlab, colours = metaUI_plot_colours(), width = NULL, back = FALSE) {
  scale <- metaUI_scale(if (isTRUE(back)) "ZCOR" else if (is.character(back)) back else "")
  back <- !identical(scale$back, identity)
  if (is.null(width)) width <- 700
  # On phones every other tick, counted from zero, so that their labels keep apart.
  thin <- function(ticks, range) {
    if (width >= 560 || sum(ticks >= range[1] & ticks <= range[2]) <= 6L) return(ticks)
    ticks[round(ticks / diff(ticks)[1]) %% 2 == 0]
  }
  centre <- as.numeric(fit$b)
  se <- sqrt(fit$vi); yi <- as.numeric(fit$yi)
  z <- stats::qnorm(.975)
  ymax <- max(se) * 1.05; half <- z * ymax
  limits <- range(yi, centre - half, centre + half, -half, half)
  limits <- limits + c(-1, 1) * .04 * diff(limits)
  # Labels go where the data and lines leave room, for any selection.
  along <- seq(0, ymax, length.out = 80)
  obstacles <- data.frame(x = c(yi, rep(centre, 80), centre - z * along, centre + z * along), y = c(se, along, along, along))
  # A point's radius and a little air, so that no dot sits against the text.
  pad <- 6 / max(width - 70, 150) * diff(limits)
  gap <- 1.2 * pad
  text_height <- .075 * ymax
  text_width <- function(chars) chars * 7 / max(width - 70, 150) * diff(limits)
  place <- function(spots, chars) {
    label_width <- text_width(chars)
    left <- spots$x - spots$hjust * label_width
    spots <- spots[left >= limits[1] & left + label_width <= limits[2], , drop = FALSE]
    if (!nrow(spots)) return(NULL)
    spot <- metaUI_label_spot(spots, label_width, text_height, obstacles, pad)
    left <- spot$x - spot$hjust * label_width
    obstacles <<- rbind(obstacles, expand.grid(x = seq(left, left + label_width, length.out = 8), y = spot$y + c(-1, 0, 1) * text_height / 2))
    spot
  }
  # Beside a limit line, the text clears the line at the box's lower edge, where the line is furthest out.
  beside <- function(y) c(centre + z * (y + text_height / 2) + gap, centre - z * (y + text_height / 2) - gap)
  y_pooled <- text_height / 2 + .005 * ymax
  pooled_text <- paste0("pooled ", metaUI_minus(formatC(scale$back(centre), format = "f", digits = if (scale$ratio) metaUI_digits(exp(fit$ci.lb), exp(fit$ci.ub)) else metaUI_digits(fit$ci.lb, fit$ci.ub))))
  # Near the apex if there is room there, else lower down the centre line, where large datasets thin out.
  down <- seq(.3, .95, by = .13) * ymax
  pooled <- place(rbind(data.frame(x = beside(y_pooled), y = y_pooled, hjust = c(0, 1)),
    data.frame(x = rep(centre + c(1, -1) * gap, length(down)), y = rep(down, each = 2), hjust = rep(c(0, 1), length(down)))), nchar(pooled_text))
  # p < .05 in a corner of a grey region, p >= .05 in the white funnel, each wholly inside.
  corner_y <- c(.05, .05, .95, .95) * ymax
  corner <- data.frame(x = c(limits[1] + gap, limits[2] - gap, limits[1] + gap, limits[2] - gap), y = corner_y, hjust = c(0, 1, 0, 1))
  corner <- corner[abs(corner$x) - text_width(6) > z * (corner$y + text_height / 2), , drop = FALSE]
  below <- place(corner, 6)
  inner <- expand.grid(y = c(.95, .86, .77) * ymax, at = c(0, -.45, .45, -.7, .7))
  inner$x <- inner$at * z * inner$y
  inner$hjust <- .5
  inner <- inner[abs(inner$x) + text_width(6) / 2 < z * (inner$y - text_height / 2), c("x", "y", "hjust"), drop = FALSE]
  above <- place(inner, 6)
  heights <- seq(.92, .2, by = -.06) * ymax
  limit <- place(data.frame(x = c(rbind(beside(heights)[seq_along(heights)], beside(heights)[length(heights) + seq_along(heights)])),
    y = rep(heights, each = 2), hjust = rep(c(0, 1), length(heights))), 10)
  # Axis ticks: ratios and correlations are labelled on their own scale at positions on the fitting scale.
  if (scale$ratio) {
    shown <- metaUI_ratio_ticks(limits, if (width >= 560) 8 else 5)
    at <- log(shown); tick_labels <- metaUI_tick_labels(shown)
  } else if (back) {
    shown <- thin(pretty(tanh(limits), 8), tanh(limits)); shown <- shown[abs(shown) < 1]
    at <- atanh(shown); tick_labels <- metaUI_minus(format(shown, trim = TRUE))
  } else {
    at <- thin(pretty(limits, 8), limits); tick_labels <- metaUI_minus(format(at, trim = TRUE))
  }
  inside <- at >= limits[1] & at <= limits[2]
  at <- at[inside]; tick_labels <- tick_labels[inside]
  se_ticks <- metaUI_funnel_ticks(se)
  ylab <- if (back) paste0("Standard error (", gsub("</?i>", "", scale$fit), ")") else "Standard error"

  family <- metaUI_plot_font(colours)
  op <- graphics::par(mar = c(4.3, 4.9, 0.6, 1.1), bg = colours$background, fg = colours$slate, col.axis = colours$slate,
    col.lab = colours$ink, family = family, las = 1, mgp = c(3, .55, 0), tcl = -.3, xaxs = "i", yaxs = "i", xpd = FALSE)
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()
  graphics::plot.window(xlim = limits, ylim = c(ymax, 0))
  # Grey p < .05 regions outside the contour centred on zero; the summary-centred limits are dashed.
  graphics::polygon(c(limits[1], limits[1], -half, 0), c(0, ymax, ymax, 0), col = colours$shade, border = NA)
  graphics::polygon(c(limits[2], limits[2], half, 0), c(0, ymax, ymax, 0), col = colours$shade, border = NA)
  graphics::segments(centre, 0, centre, ymax, lty = 2, lwd = 1.1, col = colours$accent)
  graphics::lines(centre + c(-half, 0, half), c(ymax, 0, ymax), lty = 2, lwd = 1.1, col = colours$accent)
  graphics::points(yi, se, pch = 16, cex = 1.15, col = grDevices::adjustcolor(colours$slate, alpha.f = .6))
  label <- function(spot, text, colour) if (!is.null(spot))
    graphics::text(spot$x, spot$y, text, adj = c(spot$hjust, .5), cex = metaUI_pt(14), col = colour)
  label(below, quote(italic(p) < ".05"), colours$slate)
  label(limit, "95% limits", colours$accent)
  label(above, quote(italic(p) >= ".05"), colours$slate)
  label(pooled, pooled_text, colours$accent)
  graphics::par(xpd = NA)
  graphics::segments(limits[1], ymax, limits[2], ymax, col = colours$slate, lwd = .8)
  graphics::axis(1, at = at, labels = tick_labels, lwd = 0, lwd.ticks = .8, col.ticks = colours$slate, cex.axis = metaUI_pt(14))
  graphics::axis(2, at = se_ticks, labels = metaUI_minus(format(se_ticks, trim = TRUE)), lwd = 0, lwd.ticks = 0, cex.axis = metaUI_pt(14))
  graphics::title(xlab = metaUI_label_expr(xlab), cex.lab = metaUI_pt(14.5), line = 2.7)
  graphics::title(ylab = ylab, cex.lab = metaUI_pt(14.5), line = 3.7)
  invisible(list(points = data.frame(x = yi, y = se), summary_centre = centre, null_centre = 0, limits = limits,
    ticks = data.frame(at = at, label = tick_labels), se_ticks = se_ticks, xlab = xlab, ylab = ylab,
    labels = list(pooled = pooled, limit = limit, below = below, above = above), pooled_text = pooled_text))
}

# Effect-size labels ending in a statistic's single letter ("Hedges g", "Correlation r") set it in italics.
metaUI_label_html <- function(label) {
  sub("(^|[[:space:]])([A-Za-z])$", "\\1<i>\\2</i>", htmltools::htmlEscape(label))
}
metaUI_label_expr <- function(label) {
  if (!grepl("(^|[[:space:]])[A-Za-z]$", label)) return(label)
  rest <- sub("[[:space:]]*[A-Za-z]$", "", label)
  letter <- sub(".*([A-Za-z])$", "\\1", label)
  if (nzchar(rest)) bquote(.(rest) ~ italic(.(letter))) else bquote(italic(.(letter)))
}

# True minus signs for display; downloads keep plain numbers.
# A value that rounds to zero loses its sign: "-0.000" says nothing "0.000" does not.
metaUI_minus <- function(x) gsub("-", "\u2212", sub("^-(0(\\.0+)?)$", "\\1", x), fixed = TRUE)

# Colours and font shared by every plot. The font is resolved only when a plot is drawn
# (metaUI_plot_font()), so that opening the app loads no font or graphics-device package.
# PDF devices reject system font names, so downloads use their device default.
metaUI_plot_colours <- function(accent = "#1d5c48", ink = "#1a2530", grid = "#e3e7ea", background = "#FFFFFF",
                                slate = "#55626e", shade = "#eceff1", bars = "#b4bcc4", attention = "#8a4b00", family = NULL) {
  list(accent = accent, ink = ink, grid = grid, background = background, slate = slate,
       shade = shade, bars = bars, attention = attention, family = family)
}

# The font family of a plot: the palette's own, else the interface font (metaUI_plot_family()).
metaUI_plot_font <- function(colours = NULL) {
  if (!is.null(colours$family)) colours$family else metaUI_plot_family()
}

# Plots use the interface font where the graphics device can load it (ragg, on a server);
# elsewhere, including webR, Arial or the device default stands in. The packages are named
# through variables, so that static exports do not bundle them, and loaded at the first plot.
metaUI_plot_family <- local({
  registered <- character()
  function(font_dir = file.path("www", "fonts")) {
    regular <- file.path(font_dir, "plot-regular.ttf")
    if (!file.exists(regular)) return("Arial")
    key <- normalizePath(regular, mustWork = FALSE)
    if (!is.na(registered[key])) return(registered[[key]])
    # Registered fonts are drawn only by ragg devices (which shiny's renderPlot() uses where installed);
    # ragg itself is loaded by whichever device draws, not here.
    fonts <- "systemfonts"; device <- "ragg"
    family <- if (!nzchar(system.file(package = device)) || !requireNamespace(fonts, quietly = TRUE)) "Arial" else
      tryCatch({
        getExportedValue(fonts, "register_font")("metaUI Sans", plain = regular, bold = file.path(font_dir, "plot-bold.ttf"),
          italic = file.path(font_dir, "plot-italic.ttf"), bolditalic = file.path(font_dir, "plot-bold.ttf"))
        "metaUI Sans"
      }, error = function(e) "Arial")
    registered[[key]] <<- family
    family
  }
})

metaUI_base_par <- function(colours) {
  list(family = metaUI_plot_font(colours), col = colours$ink, col.axis = colours$slate, col.lab = colours$ink, fg = colours$slate,
       bg = colours$background, las = 1, mgp = c(2.7, .6, 0), tcl = -.25, cex = 1.08, cex.axis = 1, cex.lab = 1, font.lab = 1, bty = "n")
}

# The zcurve package draws fixed colours; recolour its own ggplot layers. Statistics are
# untouched: its annotations move out of the plot, into the "statistics" attribute.
metaUI_zcurve_plot <- function(fit, colours, narrow = FALSE) {
  family <- metaUI_plot_font(colours)
  plot <- zcurve::plot.zcurve(fit, annotation = TRUE, plot_type = "ggplot", main = "")
  is_text <- vapply(plot$layers, function(layer) inherits(layer$geom, "GeomText"), logical(1))
  statistics <- unlist(lapply(plot$layers[is_text], function(layer) as.character(layer$data$label)))
  threshold <- stats::qnorm(fit$control$sig_level / 2, lower.tail = FALSE)
  plot$layers <- lapply(plot$layers[!is_text], function(layer) {
    params <- layer$aes_params
    if (inherits(layer$geom, "GeomRect")) {
      # The package widens the last bin before the threshold. Same density, drawn as regular bins.
      bins <- layer$data
      width <- stats::median(bins$xmax - bins$xmin)
      wide <- bins$xmax - bins$xmin > 1.5 * width
      if (any(wide)) {
        extra <- bins[wide, , drop = FALSE]
        extra$xmin <- bins$xmin[wide] + width
        bins$xmax[wide] <- bins$xmin[wide] + width
        layer$data <- rbind(bins, extra)
      }
      # Both groups opaque, so the significant bars differ in hue rather than weight.
      params$fill <- if (identical(params$colour, "blue")) grDevices::colorRampPalette(c(colours$background, colours$accent))(100)[62] else colours$bars
      params$alpha <- 1
      params$colour <- colours$background
      params$linewidth <- .3
    } else if (inherits(layer$geom, "GeomVline")) {
      # The fitting threshold coincides with the significance line by default: draw one line.
      if (identical(params$colour, "blue") && isTRUE(all.equal(fit$control$a, threshold))) params$alpha <- 0
      params$colour <- colours$ink
      params$linewidth <- .4
      params$linetype <- 2
    } else {
      params$colour <- colours$ink
      params$linewidth <- .8
    }
    layer$aes_params <- params
    layer
  })
  # The threshold's labels sit above the panel, clear of any bar; on phones the statistic takes a line of its own.
  stat <- sprintf('italic(z) > "%s" * "," ~ italic(p) < "%s"', round(threshold, 2), sub("^0", "", format(fit$control$sig_level)))
  top <- if (narrow) -1.7 else -.4
  plot <- plot + ggplot2::annotate("text", x = threshold + .12, y = Inf, vjust = top, hjust = 0, size = 4.9, colour = colours$accent, family = family, parse = TRUE,
      label = if (narrow) '"significant"' else paste('"significant," ~', stat)) +
    (if (narrow) ggplot2::annotate("text", x = threshold + .12, y = Inf, vjust = -.4, hjust = 0, size = 4.9, colour = colours$accent, family = family, parse = TRUE, label = stat)) +
    ggplot2::annotate("text", x = threshold - .12, y = Inf, vjust = top, hjust = 1, size = 4.9, colour = colours$slate, family = family, parse = TRUE, label = '"not significant"') +
    metaUI_plot_theme(colours)
  # The curve's name sits beyond its end, in the right margin, clear of the data whatever
  # the selection; tests beyond the plot's end are counted beneath it.
  right <- max(ggplot2::layer_scales(plot)$x$get_limits())
  line <- plot$layers[[which(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomLine"), logical(1)))[1]]]$data
  end <- line[which.max(line$x), ]
  beyond <- sum(fit$data > right)
  plot <- plot +
    ggplot2::annotate("text", x = Inf, y = end$y, hjust = -.05, size = 4.9, colour = colours$ink, family = family, parse = TRUE, label = 'italic(z) * "-curve fit"') +
    ggplot2::theme(plot.margin = ggplot2::margin(if (narrow) 46 else 26, 66, 4, 4))
  plot$coordinates$clip <- "off"
  x_scale <- plot$scales$get_scales("x")
  # The axis title counts the tests beyond the plot's end, where no tick label can collide with it.
  note <- if (beyond > 0L) paste0(" (", beyond, if (beyond == 1L) " test" else " tests", " beyond ", format(right), " not shown)") else ""
  if (!is.null(x_scale)) x_scale$name <- bquote(italic(z) * "-score" * .(note))
  y_scale <- plot$scales$get_scales("y")
  if (!is.null(y_scale)) {
    # The package fixes its own limits and breaks; end the axis on a labelled tick above every bar.
    heights <- unlist(lapply(plot$layers, function(layer) {
      if (inherits(layer$geom, "GeomRect")) layer$data$ymax else if (inherits(layer$geom, "GeomLine")) layer$data$y
    }))
    ticks <- pretty(c(0, max(heights, na.rm = TRUE)))
    y_scale$limits <- range(ticks)
    y_scale$breaks <- ticks
    y_scale$expand <- ggplot2::expansion(mult = 0)
  }
  attr(plot, "statistics") <- gsub(" ,", ", ", statistics, fixed = TRUE)
  plot
}

# Choose non-overlapping positions for the five p-curve percentage labels against all three curves.
# Where each observed share's label goes: next to its point, clear of the observed curve and of
# the other labels. A label may cover a reference curve (its background masks the line) rather
# than drift away from its point. Sizes are in pixels of the drawn plot (width x height), converted to data units,
# so the same labels sit close to their points in narrow and wide plots.
metaUI_pcurve_label_spots <- function(d, top, width = 700, height = 400) {
  sample_curve <- function(y) {
    xs <- unlist(lapply(seq_len(nrow(d) - 1L), function(i) seq(d$p[i], d$p[i + 1L], length.out = 40L)))
    ys <- unlist(lapply(seq_len(nrow(d) - 1L), function(i) seq(y[i], y[i + 1L], length.out = 40L)))
    data.frame(x = xs, y = ys)
  }
  obs_pts <- sample_curve(d$observed)
  ref_pts <- rbind(sample_curve(d$power), sample_curve(d$flat))
  # Panel size after axis labels and the plot margins in metaUI_pcurve_plot().
  xpx <- 0.041 / max(200, width - 160)
  ypx <- top / max(200, height - 64)
  h <- 15 * ypx
  pad_x <- 3 * xpx; pad_y <- 3 * ypx
  dx_grid <- c(0, 16, -16, 28, -28, 40, -40) * xpx
  dy_grid <- c(0.75, -0.75, 1.05, -1.05, 0, 1.5, -1.5, 2.1, 2.8, 3.6, 4.4, 5.4, 6.4) * h
  placed <- data.frame(x = numeric(), y = numeric(), w = numeric())
  out_x <- out_w <- out_y <- numeric(nrow(d))
  for (i in seq_len(nrow(d))) {
    lab <- paste0(round(d$observed[i]), "%")
    w <- (7.5 * nchar(lab) + 8) * xpx
    out_w[i] <- w
    px <- d$p[i]; py <- d$observed[i]
    cand <- expand.grid(dx = dx_grid, dy = dy_grid)
    cand <- cand[!(cand$dx == 0 & cand$dy == 0), , drop = FALSE]
    cand$x <- px + cand$dx
    cand$y <- py + cand$dy
    # Keep inside the plot area; the label's padding may touch the axis, but its text stays above it.
    cand <- cand[cand$x - w / 2 >= 0.0095 & cand$x + w / 2 <= 0.0505 &
      cand$y - h / 2 >= -pad_y & cand$y + h / 2 <= top * 0.985, , drop = FALSE]
    if (!nrow(cand)) {
      out_x[i] <- px; out_y[i] <- min(top * 0.94, py + h)
      next
    }
    score <- vapply(seq_len(nrow(cand)), function(j) {
      cx <- cand$x[j]; cy <- cand$y[j]
      hit_obs <- sum(abs(obs_pts$x - cx) <= w / 2 + pad_x & abs(obs_pts$y - cy) <= h / 2 + pad_y)
      hit_ref <- sum(abs(ref_pts$x - cx) <= w / 2 & abs(ref_pts$y - cy) <= h / 2)
      hit_dot <- sum(abs(d$p - cx) <= w / 2 + 2 * pad_x & abs(d$observed - cy) <= h / 2 + 2 * pad_y)
      hit_lab <- if (nrow(placed)) sum(abs(placed$x - cx) <= (w + placed$w) / 2 + 2 * pad_x & abs(placed$y - cy) <= h * 1.15) else 0
      cross_power <- as.numeric((cy - d$power[i]) * (py - d$power[i]) < 0 && abs(py - d$power[i]) > top * 0.015)
      # Prefer the spot nearest the dot, directly above or below it when that is clear.
      dist <- ((cx - px) / (24 * xpx))^2 + ((cy - py) / h)^2
      hit_obs * 150 + hit_ref * 0.15 + hit_dot * 300 + hit_lab * 600 + cross_power * 4 + dist + if (cy < py) 0.15 else 0
    }, numeric(1))
    best <- which.min(score)
    out_x[i] <- cand$x[best]
    out_y[i] <- cand$y[best]
    placed <- rbind(placed, data.frame(x = out_x[i], y = out_y[i], w = w))
  }
  structure(data.frame(x = out_x, y = out_y), box = list(w = out_w, h = h))
}

# The p-curve's values (pcurve()$PlotData), drawn on the current device with base graphics.
# width and height: the plot's size in pixels, which places the value labels (metaUI_pcurve_label_spots()).
# Returns, invisibly, the plotted values and the positions of their labels.
metaUI_pcurve_plot <- function(data, colours, width = 700, height = 400) {
  d <- data.frame(p = data[[1]], observed = data[[2]], power = data[[3]], flat = data[[4]])
  top <- min(110, max(d$observed, d$power, d$flat) * 1.16 + 4)
  step <- top * .05
  spots <- metaUI_pcurve_label_spots(d, top, width, height)
  ends <- c(observed = d$observed[5], power = d$power[5], flat = d$flat[5])
  placed <- ends
  for (name in names(sort(ends))[-1]) placed[name] <- max(ends[name], max(placed[ends <= ends[name] & names(ends) != name]) + step * 1.1)
  family <- metaUI_plot_font(colours)
  # The margins leave about 92 pixels on the right for the curves' names (at 72 dpi, a line is 14.4 pixels).
  op <- graphics::par(mar = c(3.3, 4.9, 0.5, 6.4), bg = colours$background, fg = colours$slate, col.axis = colours$slate,
    col.lab = colours$ink, family = family, las = 1, mgp = c(3, .55, 0), tcl = -.3, xaxs = "i", yaxs = "i", xpd = FALSE)
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()
  graphics::plot.window(xlim = c(.0095, .0505), ylim = c(0, top))
  y_ticks <- seq(0, 100, 25)
  y_ticks <- y_ticks[y_ticks <= top]
  graphics::abline(h = y_ticks, col = colours$grid, lwd = 1.1)
  graphics::lines(d$p, d$flat, col = colours$slate, lty = 3, lwd = 1.9)
  graphics::lines(d$p, d$power, col = colours$slate, lty = 5, lwd = 1.9)
  graphics::lines(d$p, d$observed, col = colours$accent, lwd = 3)
  graphics::points(d$p, d$observed, pch = 16, cex = 1.05, col = colours$accent)
  graphics::par(xpd = NA)
  # Values sit near their points, clear of the observed and reference lines, on the background colour.
  values <- paste0(round(d$observed), "%")
  cex_value <- metaUI_pt(12)
  w <- graphics::strwidth(values, cex = cex_value) * 1.12
  h <- graphics::strheight("0%", cex = cex_value) * 1.5
  graphics::rect(spots$x - w / 2, spots$y - h / 2, spots$x + w / 2, spots$y + h / 2, col = colours$background, border = NA)
  graphics::text(spots$x, spots$y, values, cex = cex_value, col = colours$accent)
  graphics::text(.0511, placed[["observed"]], "Observed", adj = c(0, .5), cex = metaUI_pt(12.5), font = 2, col = colours$accent)
  graphics::text(.0511, placed[["power"]], "33% power", adj = c(0, .5), cex = metaUI_pt(12.5), col = colours$slate)
  graphics::text(.0511, placed[["flat"]], "No effect", adj = c(0, .5), cex = metaUI_pt(12.5), col = colours$slate)
  graphics::segments(.0095, 0, .0505, 0, col = colours$slate, lwd = .8)
  graphics::axis(1, at = d$p, labels = sub("^0", "", format(d$p, nsmall = 2)), lwd = 0, lwd.ticks = .8, col.ticks = colours$slate, cex.axis = metaUI_pt(14))
  graphics::axis(2, at = y_ticks, labels = paste0(y_ticks, "%"), lwd = 0, lwd.ticks = 0, cex.axis = metaUI_pt(14))
  graphics::title(xlab = quote(italic(p) * "-value"), cex.lab = metaUI_pt(14.5), line = 2.2)
  graphics::title(ylab = "Share of significant results", cex.lab = metaUI_pt(14.5), line = 3.7)
  invisible(list(values = d, labels = data.frame(x = spots$x, y = spots$y, label = values),
    legend = data.frame(label = c("Observed", "33% power", "No effect"), y = unname(placed[c("observed", "power", "flat")])), top = top))
}

# ggplot2 theme of the z-curve plot, which the zcurve package draws with ggplot2.
metaUI_plot_theme <- function(colours, family = metaUI_plot_font(colours)) {
  ggplot2::theme_minimal(base_size = 13, base_family = family) +
    ggplot2::theme(text = ggplot2::element_text(colour = colours$ink),
      axis.text = ggplot2::element_text(colour = colours$slate, size = 14),
      axis.title = ggplot2::element_text(colour = colours$ink, size = 14.5),
      plot.background = ggplot2::element_rect(fill = colours$background, colour = NA),
      panel.background = ggplot2::element_rect(fill = colours$background, colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = colours$grid, linewidth = .4),
      axis.line.x = ggplot2::element_line(colour = colours$slate, linewidth = .3),
      axis.ticks.x = ggplot2::element_line(colour = colours$slate, linewidth = .3))
}

# Correlations fitted on r get intervals symmetric around the estimate, which can pass -1 or 1.
# Displays cut such limits at the bound (`bounds`, NULL for other scales); the "truncated"
# attribute says whether any limit was cut. Downloads keep the computed limits (metaUI_truncation_label).
metaUI_interval_columns <- c("LCL", "UCL", "PI_LCL", "PI_UCL")
# For tables, `width = TRUE` keeps the computed LCL-UCL width as `computed_width` (forest marker sizes).
metaUI_truncate <- function(x, bounds, cols = metaUI_interval_columns, width = FALSE) {
  if (is.null(x)) return(x)
  if (width && !is.null(bounds)) x$computed_width <- x$UCL - x$LCL
  cut <- FALSE
  if (!is.null(bounds)) for (col in intersect(cols, names(x))) {
    out <- which(x[[col]] < bounds[1] | x[[col]] > bounds[2])
    if (length(out)) { x[[col]][out] <- pmin(pmax(x[[col]][out], bounds[1]), bounds[2]); cut <- TRUE }
  }
  attr(x, "truncated") <- cut
  x
}
metaUI_truncation_text <- "Intervals computed on the r scale are truncated to [\u22121, 1] for display; downloads keep the computed limits."
metaUI_truncation_note <- function(...) if (any(vapply(list(...), function(x) isTRUE(attr(x, "truncated")), logical(1))))
  paste0('<p class="metaui-note metaui-truncation-note">', metaUI_truncation_text, "</p>") else ""
# Downloads: the computed limits, with a column naming the rows whose limits the app shows truncated.
metaUI_truncation_label <- function(x, bounds, cols = metaUI_interval_columns) {
  if (is.null(bounds) || is.null(x) || !nrow(x)) return(x)
  out <- Reduce(`|`, lapply(intersect(cols, names(x)), function(col) !is.na(x[[col]]) & (x[[col]] < bounds[1] | x[[col]] > bounds[2])), FALSE)
  if (any(out)) x$interval_note <- ifelse(out, "Limits here pass -1 or 1 and are as computed; wherever the app shows them, it truncates them at -1 or 1.", "")
  x
}

# Shared axis for intervals drawn in table rows. Positions are percentages of the cell,
# so the drawing follows the column width and stays sharp at any pixel density.
# ratio: values are ratios, drawn on the log scale around 1, so that symmetric intervals look symmetric.
metaUI_track_scale <- function(values, ratio = FALSE) {
  null <- if (ratio) 1 else 0
  values <- c(null, values[is.finite(values) & (!ratio | values > 0)])
  position <- function(x) if (ratio) log(x) else x
  limits <- range(position(values))
  pad <- max(diff(limits), .1) * .04
  limits <- limits + c(-pad, pad)
  ticks <- if (ratio) metaUI_ratio_ticks(limits) else pretty(values, n = 5)
  ticks <- ticks[position(ticks) >= limits[1] & position(ticks) <= limits[2]]
  list(limits = limits, ticks = ticks, null = null, ratio = ratio, at = function(x) 100 * (position(x) - limits[1]) / diff(limits))
}

metaUI_track_style <- function(left, width = NULL) {
  paste0("left:", round(left, 2), "%", if (!is.null(width)) paste0(";width:", round(width, 2), "%"))
}

# band: the lower and upper equivalence bounds, shaded between.
metaUI_track_grid <- function(scale, band = NULL) {
  null <- if (is.null(scale$null)) 0 else scale$null
  paste0(
    if (!is.null(band)) { from <- max(0, scale$at(band[1])); to <- min(100, scale$at(band[2]))
      sprintf('<i class="metaui-track-band" style="%s"></i>', metaUI_track_style(from, to - from)) },
    paste(sprintf('<i class="%s" style="%s"></i>', ifelse(scale$ticks == null, "metaui-track-zero", "metaui-track-grid"),
      metaUI_track_style(scale$at(scale$ticks))), collapse = ""),
    if (!null %in% scale$ticks) sprintf('<i class="metaui-track-zero" style="%s"></i>', metaUI_track_style(scale$at(null))))
}

metaUI_track_axis <- function(scale, title) {
  paste0('<div class="metaui-track metaui-axis" aria-hidden="true"><span class="metaui-axis-title">', metaUI_label_html(title), '</span>',
    paste(sprintf('<span class="metaui-axis-tick" style="%s">%s</span>', metaUI_track_style(scale$at(scale$ticks)),
      if (isTRUE(scale$ratio)) metaUI_tick_labels(scale$ticks) else metaUI_minus(format(scale$ticks, trim = TRUE))), collapse = ""), '</div>')
}

# hollow: an outlined diamond, for an interval that includes zero.
metaUI_track_row <- function(scale, es, lcl, ucl, band = NULL, dots = NULL, dot_labels = NULL, size = NULL, ref = NULL, diamond = FALSE, combined = FALSE, dot_sizes = NULL, hollow = FALSE) {
  has_interval <- is.finite(lcl) && is.finite(ucl)
  # A diamond always spans the interval, with its tallest point at the estimate.
  spans <- diamond && is.finite(es) && has_interval && ucl > lcl
  paste0('<div class="metaui-track" aria-hidden="true">', metaUI_track_grid(scale, band),
    if (!is.null(ref) && is.finite(ref)) sprintf('<i class="metaui-track-ref" style="%s"></i>', metaUI_track_style(scale$at(ref))),
    # metaui.js spreads these beneath the interval once the row's width is known.
    if (length(dots)) paste(sprintf('<i class="metaui-track-dot" style="%s%s"%s></i>', metaUI_track_style(scale$at(dots)),
      if (length(dot_sizes)) sprintf(";width:%1$.1fpx;height:%1$.1fpx;margin:%2$.2fpx 0 0 %2$.2fpx", dot_sizes, -dot_sizes / 2) else "",
      if (length(dot_labels)) sprintf(' title="%s"', htmltools::htmlEscape(dot_labels, attribute = TRUE)) else ""), collapse = ""),
    if (spans && hollow) sprintf('<svg class="metaui-track-diamond metaui-track-hollow" style="%1$s" viewBox="0 0 100 10" preserveAspectRatio="none" aria-hidden="true"><polygon points="0.8,5 %2$.1f,0.8 99.2,5 %2$.1f,9.2" vector-effect="non-scaling-stroke"/></svg>',
      metaUI_track_style(scale$at(lcl), scale$at(ucl) - scale$at(lcl)), 100 * (scale$at(es) - scale$at(lcl)) / (scale$at(ucl) - scale$at(lcl)))
    else if (spans) sprintf('<i class="metaui-track-diamond" style="%1$s;clip-path:polygon(0 50%%,%2$.1f%% 0,100%% 50%%,%2$.1f%% 100%%)"></i>',
      metaUI_track_style(scale$at(lcl), scale$at(ucl) - scale$at(lcl)), 100 * (scale$at(es) - scale$at(lcl)) / (scale$at(ucl) - scale$at(lcl)))
    else paste0(
      if (has_interval) sprintf('<i class="metaui-track-ci" style="%s"></i>', metaUI_track_style(scale$at(lcl), scale$at(ucl) - scale$at(lcl))),
      if (is.finite(es)) sprintf('<i class="metaui-track-point%s" style="%s%s"></i>', if (combined) " metaui-track-combined" else "", metaUI_track_style(scale$at(es)),
        if (!is.null(size)) sprintf(";width:%1$.1fpx;height:%1$.1fpx;margin:%2$.2fpx 0 0 %2$.2fpx", size, -size / 2) else "")),
    "</div>")
}

# An interval several times wider than is typical in the table (an estimator that broke down on
# few studies, say) would squeeze the rest into dots. Such rows are drawn to the axis edge with
# an arrow; the primary model's interval is never clipped. Comparing with the median width keeps
# two broken estimators from shielding each other. Widths of ratios are compared on the log scale they are drawn on.
metaUI_clipped_rows <- function(table, first = integer(), times = 5, ratio = FALSE) {
  width <- ifelse(table$status == "ok", if (ratio) suppressWarnings(log(table$UCL) - log(table$LCL)) else table$UCL - table$LCL, NA_real_)
  ok <- which(is.finite(width) & width > 0)
  if (length(ok) < 3L) return(integer())
  setdiff(ok[width[ok] > times * stats::median(width[ok])], first)
}

metaUI_track_clipped <- function(scale, es, lcl, ucl, band = NULL, ref = NULL) {
  # The axis ends as values (ratios, where the axis is drawn on the log scale).
  limits <- if (isTRUE(scale$ratio)) exp(scale$limits) else scale$limits
  lo <- max(lcl, limits[1]); hi <- min(ucl, limits[2])
  inside <- is.finite(es) && es >= limits[1] && es <= limits[2]
  row <- metaUI_track_row(scale, if (inside) es else NA_real_, lo, hi, band, ref = ref)
  arrows <- paste0(if (lcl < limits[1]) '<i class="metaui-track-arrow metaui-track-arrow-left"></i>',
    if (ucl > limits[2]) '<i class="metaui-track-arrow metaui-track-arrow-right"></i>')
  sub("</div>$", paste0(arrows, "</div>"), row)
}

# First screen: the selected effects themselves, before any model is fitted.
metaUI_effects_strip <- function(values, axis_title, ratio = FALSE) {
  scale <- metaUI_track_scale(values, ratio)
  # A dot histogram: one dot per effect, stacked within narrow bins (of log ratios, for ratios).
  width <- diff(scale$limits) / 120
  bins <- round((if (ratio) log(values) else values) / width) * width
  if (ratio) bins <- exp(bins)
  rank <- stats::ave(seq_along(bins), bins, FUN = seq_along)
  step <- min(5.5, 110 / max(rank))
  height <- ceiling(max(rank) * step + 6)
  dots <- paste(sprintf('<i class="metaui-track-dot" style="%s;bottom:%.1fpx"></i>', metaUI_track_style(scale$at(bins)), (rank - 1) * step + 1), collapse = "")
  paste0('<div class="metaui-strip" role="img" aria-label="Dot histogram of every effect size in the dataset">',
    sprintf('<div class="metaui-track metaui-stack" style="height:%dpx">%s%s</div>', height, metaUI_track_grid(scale), dots), metaUI_track_axis(scale, axis_title), "</div>")
}

# What a model's k counts. Study-level fits and RVE report studies, whatever their level of fit.
metaUI_count_unit <- function(row, studies = NA) {
  if (is.na(row$k)) return("")
  if (row$aggregated || identical(as.numeric(row$k), as.numeric(studies))) return("studies")
  if ("input_rows" %in% names(row) && identical(as.numeric(row$k), as.numeric(row$input_rows))) return("effects")
  ""
}

# Plain wording for the reasons and warnings that model packages give; downloads keep the original text.
metaUI_visitor_messages <- c(
  "Minimal number of three studies" = "Needs at least three studies.",
  "computationally singular" = "This selection has too little variation to fit the model.",
  "Missing model interval" = "The model gave an estimate but no interval.",
  "Nonfinite estimate, interval, or count" = "The model gave no finite estimate.",
  "Model extraction must return one value per field" = "The model gave no usable estimate.",
  "Regression requires variable precision" = "Needs at least three studies with different standard errors.",
  "all studies have the same precision" = "Needs studies with different standard errors.",
  "correlations of -1 or 1 have no Fisher z" = "All selected correlations are \u22121 or 1, which have no Fisher z.",
  "No eligible rows" = "No effects selected.",
  "Invalid required effect/variance inputs" = "Some selected effects have no usable effect size or variance.",
  "P-curve effect estimation is available only for standardized mean differences" = "Available only for standardized mean differences.",
  "requires valid N > 2" = "Needs sample sizes above 2 for the selected studies.",
  "P-curve effect estimate fell below zero" = "The estimate fell below zero (outside p-curve\u2019s search range).",
  "fewer than two studies remain" = "Fewer than two studies remain.",
  "Bayesian analysis exceeds the configured study limit" = "This selection exceeds the Bayesian model\u2019s study cap; narrow the filters.",
  "non-finite finite-difference value" = "The model could not be fitted to so few or so similar effects.",
  "Requires explicit positive or negative effect direction" = "Requires an expected direction, which was not specified.",
  "P-curve requires explicit effect direction" = "Requires an expected direction, which was not specified.",
  "No direction-consistent first/last effects remain" = "No selected study has an effect in the expected direction.",
  "P-curve effect estimation only supported for SMD" = "Available only for standardized mean differences.",
  "Bayesian analysis requires at least two studies" = "Needs at least two studies.",
  "p-value intervals contains no effect sizes" = "No studies fall in one of the p-value ranges the model compares, so its estimate is unstable.",
  "p-value intervals contains three or fewer effect sizes" = "Few studies fall in one of the p-value ranges the model compares, so its estimate may be unstable.",
  "selection weight sits at its lower bound" = "The estimated selection weight hit its lower bound, so its interval is unreliable.",
  "selection-model likelihood was not maximised" = "The selection-model optimiser did not converge cleanly on this selection.",
  "Unreliable fit" = "The fit is unreliable: some of its standard errors could not be computed.",
  "NaNs produced" = "Some standard errors could not be computed, a sign that the fit is unreliable.",
  "Single-level factor(s) found in 'random'" = "There is only one study, so the variance between studies cannot be estimated and is set to 0.",
  "non-finite value supplied by optim" = "The model could not be fitted to so few or so similar effects.",
  "exactly singular" = "This selection has too little variation to fit the model.",
  "There must be at least 10 z-scores in the fitting range" = "Needs at least 10 significant results (1.96 < z < 6); at least 300 are recommended.",
  # Newer zcurve versions word it this way.
  "There must be at least 10 informative z-scores in the fitting range" = "Needs at least 10 significant results (1.96 < z < 6); at least 300 are recommended.",
  "Two or less significant" = "Needs at least three significant results (p < .05).",
  "Processing terminated since k <= 1" = "Needs at least two effects.",
  "Processing terminated since k = 1" = "Needs at least two effects.",
  "Robust variance estimation needs at least two studies" = "Needs at least two studies.",
  "non-conformable arguments" = "The model could not be fitted to so few effects.",
  "Small-sample degrees of freedom below 4" = "Small-sample degrees of freedom are below 4, so the interval and p-value are unreliable.")
metaUI_visitor_message <- function(x) {
  hit <- names(metaUI_visitor_messages)[vapply(names(metaUI_visitor_messages), grepl, logical(1), x = x, fixed = TRUE)]
  if (length(hit)) unname(metaUI_visitor_messages[hit[1]]) else x
}
# What visitors read for a message no entry above translates; downloads keep the message as R gave it.
metaUI_visitor_general <- "This model could not be fitted to the current selection, likely because there are too few studies or too little variation."
# Why a model was not estimated, in plain words: a warning that says what is missing, else the reason,
# else another warning, else the general sentence. `from_warning` says whether a warning supplied it.
# A failed model without any recorded reason also gets the general sentence.
metaUI_visitor_explanation <- function(reason, warnings = "") {
  reason <- if (is.null(reason) || is.na(reason)) "" else as.character(reason)
  parts <- if (!is.null(warnings) && !is.na(warnings) && nzchar(warnings)) strsplit(warnings, "; ", fixed = TRUE)[[1]] else character()
  plain <- vapply(parts, metaUI_visitor_message, character(1), USE.NAMES = FALSE)
  known <- plain != parts
  needs <- known & startsWith(plain, "Needs")
  said <- metaUI_visitor_message(reason)
  if (any(needs)) list(text = plain[needs][1], from_warning = TRUE)
  else if (!identical(said, reason)) list(text = said, from_warning = FALSE)
  else if (any(known)) list(text = plain[known][1], from_warning = TRUE)
  else list(text = metaUI_visitor_general, from_warning = FALSE)
}
metaUI_visitor_reason <- function(reason, warnings = "") metaUI_visitor_explanation(reason, warnings)$text
# A failed row's reason already says that its standard errors could not be computed.
# `except` is a plain message already shown as the failure reason, so it is not repeated.
metaUI_visitor_warnings <- function(warnings, failed = FALSE, except = "") {
  parts <- strsplit(warnings, "; ", fixed = TRUE)[[1]]
  if (failed) parts <- parts[!grepl("NaNs produced", parts, fixed = TRUE)]
  # A model that was not estimated already has a plain reason; only warnings metaUI can put in plain words add to it.
  if (failed) parts <- parts[vapply(parts, function(w) !identical(metaUI_visitor_message(w), w), logical(1))]
  # "No effects in a range" already covers "few effects in a range".
  if (any(grepl("contains no effect sizes", parts, fixed = TRUE))) parts <- parts[!grepl("three or fewer effect sizes", parts, fixed = TRUE)]
  plain <- unique(vapply(parts, metaUI_visitor_message, character(1)))
  paste(plain[plain != except], collapse = " ")
}
# A row's footnote: its warnings in plain words, without one a failed row already gives as its reason.
metaUI_visitor_footnote <- function(reason, warnings, failed) {
  if (is.null(warnings) || is.na(warnings) || !nzchar(warnings)) return("")
  if (!failed) return(metaUI_visitor_warnings(warnings))
  why <- metaUI_visitor_explanation(reason, warnings)
  metaUI_visitor_warnings(warnings, TRUE, if (why$from_warning) why$text else "")
}

# Visitor-facing table of model estimates: one row per model, every model named, with reasons
# where a model was not estimated. Downloads keep the full table.
# independent: every study contributes one effect, so effect-level and study-level models use the
# same data and the multilevel model is the standard random-effects model.
metaUI_estimates_html <- function(table, first = integer(), axis_title = "Effect size", bound = NULL, studies = NA, independent = FALSE, ratio = FALSE, primary_note = NULL) {
  digits <- metaUI_digits(table$LCL[table$status == "ok"], table$UCL[table$status == "ok"])
  fmt <- function(x) if (is.na(x)) "" else metaUI_minus(formatC(x, format = "f", digits = digits))
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  has_note <- !is.null(primary_note) && length(primary_note) == 1L && !is.na(primary_note) && nzchar(primary_note)
  # Other estimators sit under the primary analysis, grouped by the level they are fitted at.
  rest <- setdiff(seq_len(nrow(table)), first)
  order <- c(first, rest[order(table$aggregated[rest])])
  band <- if (!is.null(bound)) metaUI_bounds(bound, ratio)
  clipped <- metaUI_clipped_rows(table, first, ratio = ratio)
  shown <- setdiff(seq_len(nrow(table)), clipped)
  scale <- metaUI_track_scale(c(table$es[shown], table$LCL[shown], table$UCL[shown], band), ratio)
  types <- unique(stats::na.omit(table$interval_type[table$status == "ok"]))
  pet_peese <- if ("pet_peese_selected" %in% names(table)) which(table$pet_peese_selected %in% TRUE) else integer()
  ref <- if (length(first) && table$status[first[1]] == "ok") table$es[first[1]] else NULL
  # Warnings are footnotes, so that one long message does not break the rows.
  note_text <- vapply(seq_len(nrow(table)), function(i) metaUI_visitor_footnote(table$reason[i], table$warnings[i], table$status[i] != "ok"), character(1))
  warned <- order[nzchar(note_text[order])]
  rows <- vapply(order, function(i) {
    row <- table[i, ]
    ok <- row$status == "ok"
    # The footnote mark follows the name, so that it cannot wrap onto a line of its own.
    label <- paste0(esc(row$Model),
      if (i %in% first && has_note) paste0(' <span class="metaui-primary-note">(', esc(primary_note), ")</span>"),
      if (i %in% warned) paste0('<sup class="metaui-note-mark">', match(i, warned), "</sup>"),
      if (i %in% first) paste0(' <span class="metaui-primary-tag">primary', if (!independent) paste0(", ", if (row$aggregated) "study-level" else "effect-level", " fit"), "</span>"),
      # Confidence intervals need no note; only the rows that differ from them do.
      if (ok && length(types) > 1L && !startsWith(row$interval_type, "Confidence")) paste0('<span class="metaui-row-note">', esc(row$interval_type), "</span>"),
      if (ok && i %in% pet_peese) '<span class="metaui-row-note">PET-PEESE estimate</span>',
      if (ok && isTRUE(row$trimfill_imputed >= 0)) paste0('<span class="metaui-row-note">', format(row$trimfill_imputed, big.mark = ","), if (row$trimfill_imputed == 1) " study" else " studies", " imputed</span>"),
      if (ok && independent && row$Model == "Random-Effects Multilevel Model") '<span class="metaui-row-note">equivalent to a standard random-effects model (one effect per study)</span>',
      if (ok && independent && row$Model == "Robust Variance Estimation") '<span class="metaui-row-note">similar to the random-effects model, using a robust standard error</span>')
    # A row that is not estimated shows no numbers, even where an unreliable fit left some.
    interval <- if (!ok || (is.na(row$LCL) && is.na(row$UCL))) "" else paste0("[", fmt(row$LCL), ", ", fmt(row$UCL), "]")
    # Effect-level rows all count the effects they use: RVE reports its studies, which would read
    # as a different sample beside the multilevel rows. Downloads keep each model's own k.
    effect_level <- ok && !independent && !isTRUE(row$aggregated) && "input_rows" %in% names(row) && !is.na(row$k)
    unit <- if (!ok) "" else if (effect_level) "effects" else metaUI_count_unit(row, studies)
    k_shown <- if (!ok || is.na(row$k)) "" else format(if (effect_level) row$input_rows else row$k, big.mark = ",")
    if (k_shown == "1") unit <- c(studies = "study", effects = "effect", "")[[if (unit %in% c("studies", "effects")) unit else 3L]]
    track <- if (ok && i %in% clipped) paste0('<td class="metaui-track-cell">', metaUI_track_clipped(scale, row$es, row$LCL, row$UCL, band, ref), "</td>")
      else if (ok) paste0('<td class="metaui-track-cell">', metaUI_track_row(scale, row$es, row$LCL, row$UCL, band, ref = ref, diamond = TRUE), "</td>")
      else paste0('<td class="metaui-reason-cell"><b>', "Not estimated:</b> ", esc(metaUI_visitor_reason(row$reason, row$warnings)), metaUI_author_reason(row$reason), "</td>")
    position <- match(i, order)
    opens_group <- !independent && !(i %in% first) && (position == length(first) + 1L || table$aggregated[order[position - 1L]] != row$aggregated)
    # Methods explains the two levels; the headings stay short enough for one line on phones.
    level <- if (row$aggregated) "study-level estimators" else "effect-level estimators"
    group <- if (opens_group) paste0('<tr class="metaui-group-row"><td colspan="5">',
        if (length(first) && any(table$aggregated[first] == row$aggregated)) paste("Other", level) else paste0(toupper(substr(level, 1, 1)), substring(level, 2)),
        '</td><td class="metaui-track-cell">', metaUI_track_row(scale, NA_real_, NA_real_, NA_real_, band, ref = ref), "</td></tr>")
    paste0(group, '<tr', if (i %in% first) ' class="metaui-primary-row"', "><td>", label, '</td><td class="num">', if (ok) fmt(row$es) else "",
      '</td><td class="num">', interval, '</td><td class="num metaui-k">', k_shown,
      '</td><td class="metaui-unit">', unit, "</td>", track, "</tr>")
  }, character(1))
  interval_head <- if (length(types) && all(grepl("^Confidence", types))) "95% CI" else "95% interval"
  others <- if (length(first) && nrow(table) > 1L) paste0('<p class="metaui-note metaui-other-estimators">Other estimators rely on different assumptions and are not interchangeable with the primary model.',
    if (!is.null(ref)) paste0(" Diamonds span each model\u2019s ", interval_head, ", and the dashed line marks the primary estimate."), "</p>")
  if (length(clipped)) others <- paste0(others, '<p class="metaui-note metaui-clipped-note" role="note">Arrows mark intervals that extend beyond the axis; exact bounds appear in the table.</p>')
  pet_p <- if (length(pet_peese)) stats::na.omit(table$pet_intercept_p)[1] else NA_real_
  bias <- c(if (length(pet_peese)) paste0("Conditional PET-PEESE selects PEESE when PET\u2019s intercept differs from zero (<i>p</i> &lt; .10) and PET otherwise (here <i>p</i> ",
      if (pet_p < .001) "&lt; .001" else paste("=", sub("^0", "", formatC(pet_p, format = "f", digits = 3))), ")."),
    if ("trimfill_away_from_zero" %in% names(table) && any(table$trimfill_away_from_zero %in% TRUE & table$status == "ok"))
      paste0("Trim-and-fill imputed studies on the same side as the pooled estimate because smaller studies showed weaker effects, shifting it away from ", if (ratio) "a ratio of 1" else "zero", "."))
  bias <- if (length(bias)) paste0('<p class="metaui-note metaui-bias-notes">', paste(bias, collapse = " "), "</p>")
  notes <- if (length(warned)) paste0('<ol class="metaui-warnings">', paste0("<li>", esc(ifelse(warned %in% first & has_note, paste0(table$Model[warned], " (", primary_note, ")"), table$Model[warned])), ": ", esc(note_text[warned]), "</li>", collapse = ""), "</ol>")
  paste0('<table class="table metaui-estimates metaui-models metaui-custom"><thead><tr data-head="Model, estimate [', interval_head, ']"><th>Model</th><th class="num">Estimate</th><th class="num">',
    interval_head, '</th><th class="num metaui-k" title="Number of effects or studies the model uses; trim-and-fill counts observed studies, not imputed ones."><i>k</i></th><th></th><th class="metaui-track-cell">', metaUI_track_axis(scale, axis_title), "</th></tr></thead><tbody>",
    paste(rows, collapse = ""), '</tbody><tfoot class="metaui-phone-axis"><tr><td colspan="5"></td><td class="metaui-track-cell">', metaUI_track_axis(scale, axis_title), "</td></tr></tfoot></table>", others, bias, notes)
}

# The forest plot as a table: the same drawn axis, with exact values beside each interval,
# effects grouped under their study, and marker area following precision.
# What tells a study's effects apart: the categorical filters that differ within it.
metaUI_effect_details <- function(df) {
  cols <- names(df)[startsWith(names(df), "metaUI__filter_") & vapply(df, is.factor, logical(1))]
  out <- character(nrow(df))
  for (group in split(seq_len(nrow(df)), as.character(df$metaUI__study_id))) for (col in cols) {
    values <- as.character(df[[col]][group])
    if (length(unique(values)) > 1L) out[group] <- paste0(out[group], ifelse(nzchar(out[group]), ", ", ""), ifelse(is.na(values), "(Missing)", values))
  }
  stats::setNames(out, paste(df$metaUI__study_id, df$metaUI__effect_id))
}

# Only one page of studies is drawn and sent; sorting and paging come back to the server.
# A study sorts by its combined effect, or by its one effect: "estimate" puts the largest first,
# "estimate_low" the smallest.
metaUI_forest_sorted <- function(groups, starts, effects, studies, sort) {
  if (!sort %in% c("estimate", "estimate_low")) return(seq_along(starts))
  estimate <- ifelse(groups$lengths > 1L, studies$es[match(groups$values, studies$study)], effects$es[starts])
  order(if (sort == "estimate") -estimate else estimate, seq_along(starts))
}
# The studies in the order the forest plot pages through them.
metaUI_forest_order <- function(rows, studies = NULL, sort = "name") {
  effects <- rows[rows$kind == "Selected effect", , drop = FALSE]
  groups <- rle(as.character(effects$study))
  ends <- cumsum(groups$lengths); starts <- ends - groups$lengths + 1L
  groups$values[metaUI_forest_sorted(groups, starts, effects, studies, sort)]
}

# found: a study the visitor searched for, marked so that it stands out on its page.
metaUI_forest_html <- function(rows, axis_title, studies = NULL, details = NULL, page = 1L, sort = "name", page_size = 50L, found = NULL, ratio = FALSE, primary_model = NULL, primary_note = NULL) {
  fmt <- function(x, digits = 2L) metaUI_minus(formatC(x, format = "f", digits = digits))
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  has_note <- !is.null(primary_model) && !is.null(primary_note) && length(primary_note) == 1L && !is.na(primary_note) && nzchar(primary_note)
  summary_note <- function(name) if (has_note && identical(as.character(name), primary_model)) paste0(' <span class="metaui-primary-note">(', esc(primary_note), ")</span>") else ""
  # Combined rows count too: correlated weights can put them beyond their effects.
  scale <- metaUI_track_scale(c(rows$es, rows$LCL, rows$UCL, studies$es, studies$LCL, studies$UCL), ratio)
  summaries <- rows[rows$kind == "Model summary", , drop = FALSE]
  # A custom or Bayesian summary may not be a confidence interval, so it must not be called one.
  types <- attr(rows, "interval_types")
  other_type <- function(label) { type <- unname(types[as.character(label)]); if (length(type) && !is.na(type) && !grepl("^Confidence", type)) type else "" }
  interval_head <- if (any(nzchar(vapply(summaries$label, other_type, character(1))))) "95% interval" else "95% CI"
  effects <- rows[rows$kind == "Selected effect", , drop = FALSE]
  ref <- if (nrow(summaries)) summaries$es[1] else NULL
  # Marker size follows precision: interval width on the drawn (log, for ratios) scale.
  span <- function(lcl, ucl) if (ratio) log(ucl) - log(lcl) else ucl - lcl
  # Truncated intervals (correlations on r) carry their computed width, so that size still follows precision.
  width <- if (is.null(effects$computed_width)) span(effects$LCL, effects$UCL) else effects$computed_width
  size <- pmin(13, pmax(6, 7 * stats::median(width) / width))
  # Only model summaries are narrow enough to need more decimals; study rows stay aligned.
  values <- function(row, digits = 2L) {
    paste0('<td class="num">', fmt(row$es, digits), '</td><td class="num">[', fmt(row$LCL, digits), ", ", fmt(row$UCL, digits), "]</td>")
  }
  grid <- paste0('<td class="metaui-track-cell">', metaUI_track_row(scale, NA_real_, NA_real_, NA_real_, ref = ref), "</td>")
  summary_rows <- if (nrow(summaries)) paste(vapply(seq_len(nrow(summaries)), function(i) paste0('<tr class="metaui-primary-row"><td>', esc(summaries$label[i]), summary_note(summaries$label[i]), if (nzchar(other_type(summaries$label[i]))) paste0('<span class="metaui-row-note">', esc(other_type(summaries$label[i])), "</span>"), "</td>", values(summaries[i, ], metaUI_digits(summaries$LCL[i], summaries$UCL[i])),
    '<td class="metaui-track-cell">', metaUI_track_row(scale, summaries$es[i], summaries$LCL[i], summaries$UCL[i], ref = ref, diamond = TRUE), "</td></tr>"), character(1)), collapse = "")
  groups <- rle(as.character(effects$study))
  ends <- cumsum(groups$lengths); starts <- ends - groups$lengths + 1L
  if (is.null(studies)) studies <- data.frame(study = character(), es = numeric(), LCL = numeric(), UCL = numeric())
  study_size <- pmin(13, pmax(6, 7 * stats::median(width) / if (is.null(studies$computed_width)) span(studies$LCL, studies$UCL) else studies$computed_width))
  shown <- metaUI_forest_sorted(groups, starts, effects, studies, sort)
  pages <- max(1L, ceiling(length(shown) / page_size))
  page <- suppressWarnings(as.integer(page))
  page <- if (length(page) == 1L && !is.na(page)) max(1L, min(page, pages)) else 1L
  from <- (page - 1L) * page_size + 1L; to <- min(page * page_size, length(shown))
  author_lbl_attr <- attr(rows, "author_es_label")
  study_rows <- vapply(shown[seq(from, length.out = max(0L, to - from + 1L))], function(s) {
    index <- starts[s]:ends[s]
    one <- function(i, label, class) paste0('<tr class="', class, '" data-es="', effects$es[i], '"><td>', label, "</td>", values(effects[i, ]),
      '<td class="metaui-track-cell">', metaUI_track_row(scale, effects$es[i], effects$LCL[i], effects$UCL[i], size = size[i], ref = ref), "</td></tr>")
    name <- groups$values[s]
    mark <- if (identical(name, found)) " metaui-found" else ""
    labels <- substring(effects$label[index], nchar(name) + 3L)
    if (length(index) == 1L) {
      is_author <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) author_lbl_attr else (nzchar(trimws(labels[1])) && !grepl("^[0-9]+$", trimws(labels[1])))
      tag <- metaUI_forest_effect_tag(labels[1], effects$effect_id[index], is_author, multi_study = FALSE, capital = TRUE)
      single_lbl <- if (nzchar(tag)) paste0(esc(name), ' <span class="metaui-forest-count">\u2014 ', esc(tag), "</span>") else esc(name)
      return(one(index, single_lbl, paste0("metaui-forest-single", mark)))
    }
    # Several effects: one combined row, which opens to show them (metaui.js).
    combined <- match(name, studies$study)
    head <- paste0('<button type="button" class="metaui-forest-toggle" aria-expanded="false">', esc(name), ' <span class="metaui-forest-count">\u00b7 ', length(index), "\u00a0effects</span></button>")
    paste0(if (is.na(combined)) paste0('<tr class="metaui-forest-study', mark, '"><td colspan="3">', head, "</td>", grid, "</tr>")
      else paste0('<tr class="metaui-forest-study', mark, '" data-es="', studies$es[combined], '"><td>', head, "</td>", values(studies[combined, ]), '<td class="metaui-track-cell">',
        metaUI_track_row(scale, studies$es[combined], studies$LCL[combined], studies$UCL[combined], size = study_size[combined], ref = ref, combined = TRUE), "</td></tr>"),
      paste(vapply(seq_along(index), function(j) {
        detail <- if (is.null(details)) "" else details[paste(effects$study[index[j]], effects$effect_id[index[j]])]
        lbl_j <- trimws(labels[j])
        is_author <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) author_lbl_attr else (nzchar(lbl_j) && !grepl("^[0-9]+$", lbl_j))
        eff_txt <- metaUI_forest_effect_tag(lbl_j, effects$effect_id[index[j]], is_author, multi_study = TRUE, capital = TRUE)
        if (!nzchar(eff_txt)) eff_txt <- paste("Effect", j)
        one(index[j], paste0(esc(eff_txt), if (!is.na(detail) && nzchar(detail)) paste0(' <span class="metaui-forest-count">', esc(detail), "</span>")), "metaui-forest-effect metaui-forest-closed")
      }, character(1)), collapse = ""))
  }, character(1))
  # A menu of pages goes straight to any page; the count says which studies it holds.
  pager <- if (pages > 1L) paste0('<p class="metaui-note metaui-key metaui-forest-controls metaui-forest-pager"><button type="button" class="metaui-forest-prev" data-page="', page - 1L, '"', if (page == 1L) " disabled", '>Previous</button>',
    '<button type="button" class="metaui-forest-next" data-page="', page + 1L, '"', if (page == pages) " disabled", '>Next</button>',
    '<label class="metaui-forest-jump">Page <select class="metaui-forest-page">', paste0('<option value="', seq_len(pages), '"', ifelse(seq_len(pages) == page, " selected", ""), ">", seq_len(pages), "</option>", collapse = ""),
    "</select> of ", pages, '</label><span class="metaui-forest-status" aria-live="polite">Studies ', from, "\u2013", to, " of ", length(shown), "</span></p>") else ""
  paste0('<p class="metaui-note metaui-key metaui-forest-key"><span><i class="metaui-glyph metaui-glyph-dot"></i>Individual effect, sized by precision</span>',
    if (any(groups$lengths > 1L)) '<span><i class="metaui-glyph metaui-glyph-square"></i>Combined study effect</span>',
    '<span><i class="metaui-glyph metaui-glyph-diamond"></i>Model summary (width shows ', interval_head, ')</span>',
    if (!is.null(ref)) paste0('<span><i class="metaui-glyph metaui-glyph-dash"></i>', esc(summaries$label[1]), summary_note(summaries$label[1]), ", ", fmt(ref, metaUI_digits(summaries$LCL[1], summaries$UCL[1])), "</span>"), "</p>",
    '<p class="metaui-note metaui-key metaui-forest-controls">',
    if (any(groups$lengths > 1L)) metaUI_switch("Effects within studies", "metaui-forest-all", c(studies = "hidden", effects = "shown"), "studies"),
    metaUI_switch("Order by", "metaui-forest-sort", c(name = "study", estimate = "largest", estimate_low = "smallest"), if (sort %in% c("estimate", "estimate_low")) sort else "name"), "</p>", pager,
    '<table class="table metaui-estimates metaui-forest metaui-custom"><thead><tr data-head="Study, estimate [', interval_head, ']"><th>Study</th><th class="num">Estimate</th><th class="num">', interval_head, '</th><th class="metaui-track-cell">',
    metaUI_track_axis(scale, axis_title), "</th></tr></thead><tbody>", summary_rows, paste(study_rows, collapse = ""),
    '</tbody><tfoot><tr><td colspan="3"></td><td class="metaui-track-cell">', metaUI_track_axis(scale, axis_title), "</td></tr></tfoot></table>", pager)
}

# Category counts with bars in the table, including levels the selection leaves empty.
metaUI_bars_html <- function(counts, name) {
  other <- attr(counts, "other_levels")
  # Levels without selected effects are counted in one line instead of listed.
  # "(Missing)" marks missing values, not a substantive category.
  empty <- sum(counts$Count == 0 & as.character(counts[[name]]) != "(Missing)")
  counts <- counts[counts$Count > 0, , drop = FALSE]
  counts <- counts[order(as.character(counts[[name]]) == "(Missing)"), , drop = FALSE]
  levels <- as.character(counts[[name]])
  bucket <- levels == ".metaUI_other"
  levels[bucket] <- paste(length(other), "further categories")
  largest <- max(counts$Count, 1)
  rows <- sprintf('<tr%s><td>%s</td><td class="num">%s</td><td class="num">%s</td><td class="metaui-bar-cell" aria-hidden="true"><span class="metaui-bar" style="width:%s%%"></span></td></tr>',
    ifelse(counts$Count == 0, ' class="metaui-zero"', ifelse(levels == "(Missing)", ' class="metaui-missing"', "")), htmltools::htmlEscape(levels), format(counts$Count, big.mark = ","),
    sprintf("%.1f%%", 100 * counts$Count / max(sum(counts$Count), 1)), round(100 * counts$Count / largest, 1))
  paste0('<table class="table metaui-bars metaui-custom"><thead><tr><th><span class="sr-only">', htmltools::htmlEscape(name),
    '</span></th><th class="num">Effects</th><th class="num">Share</th><th class="metaui-bar-cell"></th></tr></thead><tbody>', paste(rows, collapse = ""), "</tbody></table>",
    if (any(bucket)) paste0('<details class="metaui-help metaui-other-levels"><summary>The ', length(other), " further categories</summary><p>", htmltools::htmlEscape(paste(other, collapse = ", ")), "</p></details>"),
    if (empty) paste0('<p class="metaui-note">', empty, if (empty == 1L) " category has" else " categories have", " no selected effects.</p>"))
}

# The effects that enter a moderator test: those with a value, leaving out a kept (Missing) category.
metaUI_moderator_rows <- function(df, moderator) {
  x <- df[[moderator]]
  keep <- !is.na(x) & !(as.character(x) %in% "(Missing)")
  df <- df[keep, , drop = FALSE]
  if (is.factor(df[[moderator]])) df[[moderator]] <- droplevels(df[[moderator]])
  df
}

# Moderator tests ---------------------------------------------------------------
# The moderator is added to the primary model where that is the authors' own effect-level metafor::rma.mv
# model, so that the test keeps its dependence structure (with metafor and clubSandwich, which such code
# needs anyway); otherwise to the default multilevel (CHE) model, fitted by metaUI_che_reml(). Either way,
# tests and intervals are cluster-robust by study (CR2 with small-sample degrees of freedom), so they allow
# for dependent effects even where the working model gets the dependence wrong.
metaUI_call_name <- function(e) {
  if (!is.call(e)) return("")
  f <- e[[1]]
  if (is.name(f)) as.character(f) else if (is.call(f) && as.character(f[[1]]) %in% c("::", ":::")) as.character(f[[3]]) else ""
}

# Model code with the moderator added to its one rma.mv call (a final robust() is dropped, as
# robust inference is added afterwards); NULL when the code has no single such call to extend.
metaUI_moderator_code <- function(code, mods, control = NULL) {
  expr <- tryCatch(parse(text = code), error = function(e) NULL)
  if (is.null(expr) || !length(expr)) return(NULL)
  found <- 0L
  walk <- function(e) {
    if (!is.call(e)) return(e)
    if (metaUI_call_name(e) == "rma.mv") { found <<- found + 1L; e$mods <- mods; if (!is.null(control)) e$control <- control; return(e) }
    for (i in seq_along(e)[-1]) if (!is.null(e[[i]])) e[[i]] <- walk(e[[i]])
    e
  }
  strip <- function(e) {
    if (metaUI_call_name(e) == "{") { e[[length(e)]] <- strip(e[[length(e)]]); e }
    else if (metaUI_call_name(e) == "robust") e[[2]] else e
  }
  expr[[length(expr)]] <- strip(expr[[length(expr)]])
  for (i in seq_along(expr)) expr[[i]] <- walk(expr[[i]])
  if (found == 1L) expr else NULL
}

# primary: list(name, code) of the authors' primary model, or NULL. start: variance components (sigma2) of
# the model without the moderator, used as a starting value. Returns the fitted model, which model it extends,
# how inference was made ("knha", "robust" or "model"), whether there is an overall test and why not where that
# is known, and, for a categorical moderator, its levels (estimate, interval, small-sample df, number of studies).
metaUI_moderator_fit <- function(df, moderator, primary = NULL, correlation = .6, start = NULL) {
  # Treatment coding, as metaUI_moderator_levels() assumes: an ordered factor would otherwise get
  # polynomial contrasts. The level order is kept.
  categorical <- is.factor(df[[moderator]])
  if (categorical) {
    df[[moderator]] <- factor(droplevels(df[[moderator]]), ordered = FALSE)
    # Set on the factor itself, so that a session's options(contrasts = ...) cannot change the coding.
    if (nlevels(df[[moderator]]) > 1L) stats::contrasts(df[[moderator]]) <- stats::contr.treatment(nlevels(df[[moderator]]))
  }
  mods <- stats::as.formula(paste0("~`", moderator, "`"))
  studies <- if (categorical) vapply(split(df$metaUI__study_id, df[[moderator]]), function(x) length(unique(x)), integer(1)) else NULL
  lv <- if (categorical) levels(df[[moderator]])
  X <- stats::model.matrix(mods, df)
  # One effect per study: clustering by study protects against nothing, and cluster-robust intervals are
  # unstable in small categories, so the moderator is added to the random-effects model with the
  # Hartung-Knapp adjustment, the inference the Summary uses.
  if (!anyDuplicated(df$metaUI__study_id)) {
    model <- NULL
    for (control in list(list(), list(stepadj = .5, maxiter = 1000L))) {
      model <- tryCatch(suppressWarnings(metaUI_rma_uni_fast(df$metaUI__effect_size, df$metaUI__variance, X[, -1L, drop = FALSE],
        method = "REML", test = "knha", control = control)), error = function(e) NULL)
      if (!is.null(model)) break
    }
    if (is.null(model)) stop("The random-effects model with the moderator could not be fitted.")
    if (model$k - model$p < 1L) stop("Too few studies for the number of categories.")
    levels <- if (categorical) cbind(metaUI_moderator_levels(model, lv), df = model$k - model$p, studies = unname(studies))
    return(list(model = model, working = "random", method = "knha", robust = FALSE, omnibus = TRUE, reason = NULL, levels = levels))
  }
  if (!is.null(primary) && !identical(primary$code, metaUI_code_multilevel)) {
    fitted <- metaUI_moderator_fit_metafor(df, moderator, primary, correlation, start, mods, categorical, studies)
    if (!is.null(fitted)) return(fitted)
  }
  working <- if (!is.null(primary) && identical(primary$code, metaUI_code_multilevel)) "primary" else "default"
  model <- metaUI_che_reml(df$metaUI__effect_size, df$metaUI__variance, df$metaUI__study_id, df$metaUI__effect_id, X,
    rho = correlation, start = start)
  if (categorical && model$p != length(lv)) stop("Moderator levels and model coefficients do not match.")
  # CR2 needs more studies than coefficients; with fewer its covariance is singular, and some intervals
  # come out NaN or meaninglessly narrow. The model-based covariance is then used, and the tab says so.
  # For a numeric moderator the CR2 covariance must also be nonsingular, judged in the fit's centred and scaled
  # coordinates, so that a moderator far from 0 (years) does not make it look singular.
  robust <- if (model$m > model$p) tryCatch(metaUI_che_cr2(model), error = function(e) NULL)
  if (!is.null(robust) && !categorical && !metaUI_moderator_valid(robust$cr2$Vs)) robust <- NULL
  if (is.null(robust)) {
    levels <- if (categorical) cbind(metaUI_moderator_levels(model, lv), df = NA_real_, studies = unname(studies))
    return(list(model = model, working = working, method = "model", robust = FALSE, omnibus = TRUE, reason = NULL, levels = levels))
  }
  q <- model$p - 1L
  levels <- NULL
  constraints <- NULL
  reason <- NULL
  if (categorical) {
    # Each level's estimate with its own small-sample df.
    L <- cbind(1, rbind(rep(0, q), diag(q)))
    lc <- metaUI_che_contrasts(robust, L)
    levels <- data.frame(level = lv, b = lc$Est, ci.lb = lc$CI_L, ci.ub = lc$CI_U, df = lc$df, studies = unname(studies))
    # A category with one study has a cluster-robust variance of zero by construction, which would let it
    # dominate the overall test; the test compares the categories with at least two studies.
    multi <- which(studies >= 2L)
    if (length(multi) < 2L) reason <- "fewer than two categories hold at least two studies" else
      if (length(multi) < length(studies)) constraints <- L[multi[-1L], , drop = FALSE] - L[rep(multi[1L], length(multi) - 1L), , drop = FALSE]
  }
  test <- if (is.null(reason)) tryCatch(metaUI_che_htz(robust, constraints), error = function(e) NULL)
  omnibus <- !is.null(test) && is.finite(test$p_value)
  if (omnibus) {
    robust$QM <- test$statistic
    robust$QMdf <- c(test$df_num, test$df_denom)
    robust$QMp <- test$p_value
  }
  list(model = robust, working = working, method = "robust", robust = TRUE, omnibus = omnibus, reason = reason, levels = levels)
}

# Whether a robust covariance is usable: finite, with positive variances, and nonsingular on the correlation scale.
metaUI_moderator_valid <- function(v) all(is.finite(v)) && all(diag(v) > 0) &&
  { e <- eigen(stats::cov2cor(v), symmetric = TRUE, only.values = TRUE)$values; min(e) > max(e) * 1e-10 }

# The moderator added to the authors' own primary rma.mv model, with metafor and clubSandwich (robust(),
# linear_contrast(), Wald_test()), which such code needs anyway. NULL when the model cannot be extended or
# fitted, so that the default multilevel model is used instead.
metaUI_moderator_fit_metafor <- function(df, moderator, primary, correlation, start, mods, categorical, studies) {
  env <- new.env(parent = environment(metaUI_moderator_fit))
  env$df <- df
  attr(env$df, "metaUI_correlation") <- correlation
  model <- NULL
  # A variance component at zero can stop the default optimizer short; more iterations, then
  # another optimizer, usually reach the same optimum.
  controls <- list(NULL, list(iter.max = 1000, rel.tol = 1e-8), list(optimizer = "BFGS"))
  if (length(start) && all(is.finite(start))) controls <- c(list(list(sigma2.init = pmax(start, 1e-6))), controls)
  for (control in controls) {
    expr <- metaUI_moderator_code(primary$code, mods, control)
    if (is.null(expr)) break
    model <- tryCatch(suppressWarnings(eval(expr, env)), error = function(e) NULL)
    if (!is.null(model)) break
  }
  if (!(inherits(model, "rma.mv") && model$k == nrow(df) && NCOL(model$X) > 1L)) return(NULL)
  working <- "primary"
  # Level estimates and intervals: CR2 with Satterthwaite df. The overall test is clubSandwich's HTZ
  # test, computed by metaUI_moderator_omnibus() because clubSandwich's own route builds a
  # q x q x studies x studies array (over 3 GB and many minutes for 33 categories on 2,628 effects).
  # The cheap robust() Wald test only fills the object's slots until it is replaced.
  robust <- metaUI_moderator_robust(model, df$metaUI__study_id)
  if (!is.null(robust) && (length(unique(df$metaUI__study_id[model$not.na])) <= NCOL(model$X) || (!categorical && !metaUI_moderator_valid(robust$vb)))) robust <- NULL
  if (is.null(robust)) {
    levels <- if (categorical) cbind(metaUI_moderator_levels(model, levels(df[[moderator]])), df = NA_real_, studies = unname(studies))
    return(list(model = model, working = working, method = "model", robust = FALSE, omnibus = TRUE, reason = NULL, levels = levels))
  }
  cluster <- df$metaUI__study_id[model$not.na]
  # robust()'s own CR2 covariance, which keeps the clubSandwich attributes the df and the overall test need.
  vcov <- if (inherits(robust$vb, "clubSandwich")) robust$vb else NULL
  q <- NCOL(model$X) - 1L
  levels <- NULL
  constraints <- NULL
  reason <- NULL
  if (categorical) {
    L <- cbind(1, rbind(rep(0, q), diag(q)))
    # Custom weights, or a failure of the bounded route, take clubSandwich's own linear_contrast().
    lc <- if (is.null(vcov)) NULL else tryCatch(if (is.null(model$W)) suppressWarnings(metaUI_moderator_contrasts(robust, L)) else stop("custom weights"), error = function(e)
      tryCatch(as.data.frame(metaUI_pkg("clubSandwich", "linear_contrast")(model, vcov = vcov, contrasts = L, test = "Satterthwaite")), error = function(e) NULL))
    levels <- if (is.null(lc)) cbind(metaUI_moderator_levels(robust, levels(df[[moderator]])), df = NA_real_, studies = unname(studies)) else
      data.frame(level = levels(df[[moderator]]), b = lc$Est, ci.lb = lc$CI_L, ci.ub = lc$CI_U, df = lc$df, studies = unname(studies))
    multi <- which(studies >= 2L)
    if (length(multi) < 2L) reason <- "fewer than two categories hold at least two studies" else
      if (length(multi) < length(studies)) constraints <- L[multi[-1L], , drop = FALSE] - L[rep(multi[1L], length(multi) - 1L), , drop = FALSE]
  }
  if (is.null(reason) && !is.null(vcov)) {
    # With very few studies the CR2 pieces can be NaN; the test is then dropped (non-finite p) without console noise.
    test <- if (is.null(model$W)) tryCatch(suppressWarnings(metaUI_moderator_omnibus(model, cluster, constraints = constraints, vcov = vcov)), error = function(e) NULL) else {
      # Custom weights (an author's W): the fast route assumes inverse-variance weights, so clubSandwich's own
      # HTZ test is used where its q x q x studies x studies array stays small (about 70 MB at most).
      if (q * length(unique(cluster)) <= 3000L) tryCatch({
        w <- metaUI_pkg("clubSandwich", "Wald_test")(model, if (is.null(constraints)) metaUI_pkg("clubSandwich", "constrain_zero")(seq_len(q) + 1L) else constraints,
          vcov = vcov, test = "HTZ")
        data.frame(statistic = w$Fstat, df_num = w$df_num, df_denom = w$df_denom, p_value = w$p_val)
      }, error = function(e) NULL) else {
        reason <- "the primary model uses its own weights, and with this many categories and studies the overall test would need too much memory"
        NULL
      }
    }
  } else test <- NULL
  omnibus <- !is.null(test) && is.finite(test$p_value)
  if (omnibus) {
    robust$QM <- test$statistic
    robust$QMdf <- c(test$df_num, test$df_denom)
    robust$QMp <- test$p_value
  }
  list(model = robust, working = working, method = "robust", robust = TRUE, omnibus = omnibus, reason = reason, levels = levels)
}

# robust() of a moderator model: CR2 by study, with Satterthwaite df for each coefficient. clubSandwich's
# own df (coef_test(), conf_int(), and linear_contrast() behind predict()) builds a studies x studies x
# coefficients array: about 600 MB for 33 categories in 640 studies. For an inverse-variance weighted fit
# robust() is therefore run with clubSandwich's naive df, and the Satterthwaite df, p-values and
# intervals are set from metaUI_cr2_contrast_df(), which agrees with clubSandwich to rounding error.
# coef_test and conf_test are set back to "Satterthwaite", so that predict() on the result gives the
# same intervals as metaUI_moderator_contrasts(). Custom weights (an author's W) keep clubSandwich's
# own route, which can still need that memory. NULL when robust() fails.
metaUI_moderator_robust <- function(model, cluster) {
  full <- function() tryCatch(suppressWarnings(metaUI_pkg("metafor", "robust")(model, cluster = cluster, clubSandwich = TRUE, wald_test = "Naive-Fp")),
    error = function(e) NULL)
  if (!is.null(model$W)) return(full())
  robust <- tryCatch(suppressWarnings(metaUI_pkg("metafor", "robust")(model, cluster = cluster, clubSandwich = TRUE, coef_test = "naive-tp", wald_test = "Naive-Fp")),
    error = function(e) NULL)
  if (is.null(robust)) return(full())
  p <- NCOL(robust$X)
  dfs <- tryCatch(suppressWarnings(metaUI_cr2_contrast_df(robust, robust$vb, diag(p))), error = function(e) NULL)
  if (is.null(dfs)) return(full())
  # As robust() fills these slots from clubSandwich's coef_test() and conf_int().
  dfs[is.na(dfs)] <- NA_real_
  beta <- as.numeric(robust$beta)
  se <- as.numeric(robust$se)
  crit <- suppressWarnings(stats::qt(robust$level / 2, df = dfs, lower.tail = FALSE))
  pval <- suppressWarnings(2 * stats::pt(abs(as.numeric(robust$zval)), df = dfs, lower.tail = FALSE))
  ci.lb <- beta - se * crit
  ci.ub <- beta + se * crit
  robust$ddf <- robust$dfs <- dfs
  robust$pval <- ifelse(is.na(pval), NA_real_, pval)
  robust$ci.lb <- ifelse(is.na(ci.lb), NA_real_, ci.lb)
  robust$ci.ub <- ifelse(is.na(ci.ub), NA_real_, ci.ub)
  robust$coef_test <- robust$conf_test <- "Satterthwaite"
  # Preserve the clubSandwich table classes, coefficient row names and version-specific columns.
  ct <- robust$sandwiches$coef_test
  ct$df_tp <- ct$p_tp <- NULL
  ct$df_Satt <- dfs
  ct$p_Satt <- robust$pval
  robust$sandwiches$coef_test <- ct
  robust$sandwiches$conf_int$df <- dfs
  robust$sandwiches$conf_int$CI_L <- robust$ci.lb
  robust$sandwiches$conf_int$CI_U <- robust$ci.ub
  robust
}

# Satterthwaite df of the linear contrasts C %*% beta (one per row of C) under CR2, as
# clubSandwich::linear_contrast(test = "Satterthwaite") computes them, for an inverse-variance weighted
# rma.mv fit or its robust() version and its clubSandwich::vcovCR(type = "CR2") covariance. Per contrast,
# df = (sum s - sum d)^2 / (sum s^2 - 2 sum s d + ||H H'||^2) over studies, the identity the RVE code
# uses: s and d are studies-length vectors and H H' is coefficients x coefficients, so no studies x
# studies object is formed. A contrast with zero robust variance (a single-study category) has no
# meaningful df; its value is a ratio of rounding errors here as in clubSandwich, and callers do not use it.
metaUI_cr2_contrast_df <- function(model, vcov, C) {
  if (!inherits(vcov, "clubSandwich") || !identical(attr(vcov, "type"), "CR2")) stop("Need CR2 vcovCR object.")
  if (!isTRUE(attr(vcov, "inverse_var")) || !is.null(model$W)) stop("Only default inverse-variance weights are supported.")
  C <- as.matrix(C)
  p <- NCOL(model$X)
  if (ncol(C) != p) stop("Contrasts and coefficients do not match.")
  cl <- attr(vcov, "cluster")
  if (length(cl) != nrow(model$X)) stop("CR2 clusters do not match model rows.")
  M <- attr(vcov, "bread") / attr(vcov, "v_scale")
  E <- Map(function(e, a) M %*% (e %*% a), attr(vcov, "est_mats"), attr(vcov, "adjustments"))
  U <- lapply(split(seq_len(nrow(model$X)), cl), function(i) model$X[i, , drop = FALSE])
  L <- t(chol(M))
  # Form the study matrices before applying the contrasts, in clubSandwich's order.
  # A raw year and its intercept can nearly cancel if C is multiplied into E first.
  s <- matrix(mapply(function(e, theta) rowSums((C %*% (e %*% t(chol(theta))))^2),
    E, attr(vcov, "target")), nrow = nrow(C))
  H <- Map(function(e, x) C %*% ((e %*% x) %*% L), E, U)
  vapply(seq_len(nrow(C)), function(k) {
    Hk <- matrix(vapply(H, function(h) h[k, ], numeric(p)), nrow = p)
    d <- colSums(Hk^2)
    sum(s[k, ] - d)^2 / (sum(s[k, ]^2) - 2 * sum(s[k, ] * d) + sum(tcrossprod(Hk)^2))
  }, numeric(1))
}

# Estimates, standard errors, Satterthwaite df and intervals of the linear contrasts C %*% beta of an
# inverse-variance weighted robust() fit from metaUI_moderator_robust(): the numbers of
# clubSandwich::linear_contrast() and of predict() on that fit, from one bounded df computation.
# Category intervals follow linear_contrast() at 95%; numeric predictions use the fitted model's level.
metaUI_moderator_contrasts <- function(model, C, alpha = .05) {
  if (!inherits(model, "robust.rma") || !identical(model$robumethod, "clubSandwich")) stop("Need a clubSandwich robust() fit.")
  C <- as.matrix(C)
  df <- metaUI_cr2_contrast_df(model, model$vb, C)
  est <- drop(C %*% as.numeric(model$beta))
  se <- sqrt(rowSums((C %*% as.matrix(model$vb)) * C))
  crit <- vapply(df, function(d) if (!is.na(d) && d > 0) stats::qt(alpha / 2, df = d, lower.tail = FALSE) else NA_real_, numeric(1))
  data.frame(Est = est, SE = se, df = df, CI_L = est - crit * se, CI_U = est + crit * se)
}

# Line of a numeric moderator: the estimate and interval at the mean of the supplied values `x` and at 40
# points across their range (pred, ci.lb, ci.ub, as predict() names them), computed afresh for each `x`.
# A CR2 fit of the multilevel model takes metaUI_che_contrasts(); a clubSandwich robust() fit with
# inverse-variance weights one metaUI_moderator_contrasts() call; other fits, or a failure there, predict().
# As in predict() on a robust fit, a missing df is an error.
metaUI_moderator_line <- function(model, x) {
  x <- x[!is.na(x)]
  grid <- seq(min(x), max(x), length.out = 40)
  at <- c(mean(x), grid)
  lc <- if (inherits(model, "metaUI_che_robust")) metaUI_che_contrasts(model, cbind(1, at), alpha = model$level) else
    if (inherits(model, "robust.rma") && is.null(model$W))
      tryCatch(suppressWarnings(metaUI_moderator_contrasts(model, cbind(1, at), alpha = model$level)), error = function(e) NULL)
  if (is.null(lc)) {
    pred <- as.data.frame(stats::predict(model, newmods = at)[c("pred", "ci.lb", "ci.ub")])
    lc <- data.frame(Est = pred$pred, CI_L = pred$ci.lb, CI_U = pred$ci.ub, df = 0)
  }
  if (anyNA(lc$df)) stop("Could not obtain the small-sample degrees of freedom.")
  out <- data.frame(pred = lc$Est, ci.lb = lc$CI_L, ci.ub = lc$CI_U)
  grid_rows <- out[-1L, , drop = FALSE]
  rownames(grid_rows) <- NULL
  list(centre = out[1L, , drop = FALSE], grid = cbind(grid_rows, mod = grid))
}

# clubSandwich's HTZ Wald test (CR2, Tipton & Pustejovsky 2015, doi:10.3102/1076998615606099) of all
# non-intercept coefficients of an inverse-variance weighted rma.mv fit (not its robust() version).
# The same statistic and df as clubSandwich::Wald_test(test = "HTZ"), with the variance sum taken by
# small matrix contractions instead of a q x q x studies x studies array; checked to agree within 1e-8.
metaUI_moderator_omnibus <- function(model, cluster, constraints = NULL, vcov = NULL) {
  if (is.null(vcov)) vcov <- metaUI_pkg("clubSandwich", "vcovCR")(model, cluster = cluster, type = "CR2")
  if (!inherits(vcov, "clubSandwich") || attr(vcov, "type") != "CR2") stop("Need CR2 vcovCR object.")
  beta <- as.numeric(stats::coef(model))
  p <- length(beta)
  if (is.null(constraints)) constraints <- diag(p)[-1L, , drop = FALSE]
  C <- as.matrix(constraints)
  q <- nrow(C)
  if (!q || ncol(C) != p || anyNA(beta) || qr(C)$rank != q) stop("Invalid constraints or aliased coefficients.")
  if (!inherits(model, "rma.mv") || inherits(model, "robust.rma") || !is.null(model$W))
    stop("Supply the original rma.mv fit with default inverse-variance weights.")
  if (!isTRUE(attr(vcov, "inverse_var"))) stop("Custom working targets are unsupported.")
  cl <- attr(vcov, "cluster")
  if (length(cluster) != nrow(model$X) || anyNA(cluster) || !identical(as.integer(factor(cluster)), as.integer(cl)))
    stop("cluster must match model rows and CR2 clusters, without missing values.")
  M <- attr(vcov, "bread") / attr(vcov, "v_scale")
  E <- Map(function(e, a) M %*% e %*% a, attr(vcov, "est_mats"), attr(vcov, "adjustments"))
  U <- lapply(split(seq_len(nrow(model$X)), cl), function(i) model$X[i, , drop = FALSE])
  G <- Map(function(e, theta) C %*% e %*% t(chol(theta)), E, attr(vcov, "target"))
  L <- t(chol(M))
  H <- Map(function(e, x) C %*% e %*% x %*% L, E, U)
  D <- lapply(G, tcrossprod)
  Omega <- Reduce("+", D) - Reduce("+", lapply(H, tcrossprod))
  eig <- eigen((Omega + t(Omega)) / 2, symmetric = TRUE)
  if (min(eig$values) <= max(eig$values) * 1e-10) stop("Working covariance is singular or ill-conditioned.")
  A <- (eig$vectors * rep(1 / sqrt(eig$values), each = q)) %*% t(eig$vectors)
  H <- lapply(H, function(h) A %*% h)
  D <- lapply(D, function(d) A %*% d %*% A)
  # K[s, a, t, b] = sum over studies of H_i[s, a] H_i[t, b]
  K <- tcrossprod(matrix(vapply(H, as.numeric, numeric(q * p)), nrow = q * p))
  dim(K) <- c(q, p, q, p)
  total <- sum(K * aperm(K, c(3, 2, 1, 4))) + sum(K^2)
  for (i in seq_along(H)) {
    HH <- tcrossprod(H[[i]])
    Di <- D[[i]]
    total <- total + sum(Di * t(Di)) - 2 * sum(Di * t(HH)) + sum(diag(Di))^2 - 2 * sum(diag(Di)) * sum(diag(HH))
  }
  if (!is.finite(total) || total <= 0) stop("HTZ variance calculation is degenerate.")
  nu <- q * (q + 1) / total
  df <- nu - q + 1
  b <- drop(C %*% beta)
  S <- C %*% vcov %*% t(C)
  if (rcond(S) < 1e-12) stop("Robust covariance is singular or ill-conditioned.")
  Q <- drop(crossprod(b, solve(S, b)))
  statistic <- max(df / nu, 0) * Q / q
  data.frame(statistic = statistic, df_num = q, df_denom = df,
    p_value = if (df > 0) stats::pf(statistic, q, df, lower.tail = FALSE) else NA_real_)
}

# Estimate and interval of each level of a categorical moderator, from the model with an intercept.
metaUI_moderator_levels <- function(model, levels) {
  if (NCOL(model$X) != length(levels)) stop("Moderator levels and model coefficients do not match.")
  newmods <- rbind(rep(0, length(levels) - 1L), diag(length(levels) - 1L))
  pred <- as.data.frame(stats::predict(model, newmods = newmods))
  data.frame(level = levels, b = pred$pred, ci.lb = pred$ci.lb, ci.ub = pred$ci.ub)
}

# Moderator levels on the same drawn axis; the dots are the selected effects themselves.
# Without the individual effects, the axis fits the level estimates and their intervals; with
# them, it covers every effect, which can leave narrow intervals as slivers.
# A level without an interval (a single study, where a cluster-robust interval does not exist) shows its
# estimate as a point and "too few studies" in place of the interval.
metaUI_moderator_html <- function(levels, estimate, lcl, ucl, k, effects, values, labels, axis_title, ref = NULL, se = NULL, show_effects = TRUE, keep_order = FALSE, ref_label = "Random-Effects Multilevel Model", ratio = FALSE) {
  no_ci <- !is.finite(lcl) | !is.finite(ucl)
  lcl[no_ci] <- NA_real_; ucl[no_ci] <- NA_real_
  digits <- metaUI_digits(lcl, ucl)
  fmt <- function(x) metaUI_minus(formatC(x, format = "f", digits = digits))
  scale <- metaUI_track_scale(c(estimate, lcl[!no_ci], ucl[!no_ci], ref, if (show_effects) values), ratio)
  # Largest estimate first, unless the author ordered the levels (metaUI_author_order); a missing-data level stays at the end.
  order <- order(levels == "(Missing)", if (keep_order) seq_along(levels) else -estimate)
  # Dots follow precision, as in the numeric moderator's plot.
  sizes <- if (is.null(se)) NULL else pmin(6.5, pmax(4, 4.5 * stats::median(se, na.rm = TRUE) / se))
  rows <- vapply(order, function(i) {
    level <- as.character(effects) == as.character(levels[i])
    level[is.na(level)] <- FALSE
    paste0("<tr><td>", htmltools::htmlEscape(levels[i]), '</td><td class="num">', fmt(estimate[i]),
      '</td><td class="num">', if (no_ci[i]) '<span class="metaui-no-ci">too few studies</span>' else paste0("[", fmt(lcl[i]), ", ", fmt(ucl[i]), "]"),
      '</td><td class="num metaui-k">', format(k[i], big.mark = ","), '</td><td class="metaui-track-cell">',
      sub("metaui-track-point\"", if (no_ci[i]) "metaui-track-point metaui-track-bare\"" else "metaui-track-point\"",
        metaUI_track_row(scale, estimate[i], lcl[i], ucl[i], dots = if (show_effects) values[level], dot_labels = if (show_effects) labels[level], ref = ref, dot_sizes = if (show_effects) sizes[level], diamond = TRUE,
          hollow = isTRUE(lcl[i] <= scale$null && ucl[i] >= scale$null)), fixed = TRUE), "</td></tr>")
  }, character(1))
  paste0('<p class="metaui-note metaui-key metaui-forest-controls">',
    metaUI_switch("Individual effects", "metaui-moderator-effects", c(hide = "hidden", show = "shown"), if (show_effects) "show" else "hide"), "</p>",
    '<table class="table metaui-estimates metaui-moderators', if (!show_effects) " metaui-moderators-plain", ' metaui-custom"><thead><tr data-head="Level, estimate [95% CI]"><th>Level</th><th class="num">Estimate</th><th class="num">95% CI</th><th class="num metaui-k"><i>k</i></th><th class="metaui-track-cell">',
    metaUI_track_axis(scale, axis_title), "</th></tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>",
    '<p class="metaui-note metaui-key metaui-forest-key">',
    '<span><i class="metaui-glyph metaui-glyph-diamond"></i>95% CI excludes ', if (ratio) "1" else "zero", '</span>',
    '<span><i class="metaui-glyph metaui-glyph-diamond-hollow"></i>95% CI includes ', if (ratio) "1" else "zero", '</span>',
    if (any(no_ci)) '<span><i class="metaui-glyph metaui-glyph-tick"></i>Estimate only (too few studies)</span>',
    if (!is.null(ref)) paste0('<span><i class="metaui-glyph metaui-glyph-dash"></i>', htmltools::htmlEscape(ref_label), " (", fmt(ref), ")</span>"),
    if (show_effects) '<span class="metaui-dots-note"><i class="metaui-glyph metaui-glyph-slate-dot"></i>Selected effects, sized by precision</span>',
    if (show_effects) '<span class="metaui-hist-note" hidden><i class="metaui-glyph metaui-glyph-bar"></i>Distribution bars (tallest bar: <span class="metaui-hist-max"></span> effects)</span>',
    "</p>")
}

# Inline SVG scatter + fitted regression band for numeric moderators (replaces plotly::ggplotly).
# Sizes dots by 1 / SE, jitters whole-number moderators deterministically without mutating .Random.seed,
# uses native SVG <title> tooltips, uniform y-axis decimals, and adapts to light/dark palettes.
metaUI_moderation_svg_html <- function(df, moderator, fitted, colours = metaUI_plot_colours(),
                                       axis_title = "Effect size", ratio_scale = FALSE) {
  if (!is.data.frame(df) || !nrow(df) || !moderator %in% names(df)) return("")
  mod_vals <- df[[moderator]]
  ok <- is.finite(mod_vals) & is.finite(df$metaUI__effect_size) & is.finite(df$metaUI__se) & df$metaUI__se > 0
  df <- df[ok, , drop = FALSE]
  mod_vals <- mod_vals[ok]
  if (!nrow(df)) return("")

  has_fit <- is.data.frame(fitted) && nrow(fitted) > 0L && all(c("mod", "pred", "ci.lb", "ci.ub") %in% names(fitted))
  if (has_fit) {
    if (!ratio_scale) fitted[c("pred", "ci.lb", "ci.ub")] <- lapply(fitted[c("pred", "ci.lb", "ci.ub")], metaUI_show, df)
    fitted <- fitted[is.finite(fitted$mod), , drop = FALSE]
    if (nrow(fitted)) fitted <- fitted[order(fitted$mod), , drop = FALSE]
  } else {
    fitted <- data.frame(mod = numeric(), pred = numeric(), ci.lb = numeric(), ci.ub = numeric())
  }

  shown <- if (ratio_scale) df$metaUI__effect_size else metaUI_show(df$metaUI__effect_size, df)
  hover_val <- metaUI_show(df$metaUI__effect_size, df)
  hover_fmt <- metaUI_minus(formatC(hover_val, format = "f", digits = 2L, decimal.mark = "."))
  hover <- paste0(as.character(df$metaUI__study_id), ": ", hover_fmt)

  # Deterministic horizontal jitter for whole-number moderators (e.g., Year), restoring .Random.seed.
  x_plot <- mod_vals
  if (all(mod_vals == round(mod_vals))) {
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
      else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
    }, add = TRUE)
    set.seed(1L)
    x_plot <- mod_vals + stats::runif(length(mod_vals), -0.3, 0.3)
  }

  prec <- 1 / df$metaUI__se
  pr <- range(prec, na.rm = TRUE)
  r_pt <- if (is.finite(diff(pr)) && diff(pr) > 0) 2.2 + 2.4 * (prec - pr[1L]) / diff(pr) else rep(3.2, length(prec))

  x_vals_all <- c(x_plot, fitted$mod)
  x_span <- range(x_vals_all[is.finite(x_vals_all)])
  x_span <- if (diff(x_span) > 0) x_span + c(-1, 1) * diff(x_span) * 0.03 else x_span + c(-1, 1) * max(0.5, abs(x_span[1L]) * 1e-6)
  y_vals_all <- c(shown, fitted$pred, fitted$ci.lb, fitted$ci.ub, 0)
  y_span <- range(y_vals_all[is.finite(y_vals_all)])
  y_span <- if (diff(y_span) > 0) y_span + c(-1, 1) * diff(y_span) * 0.04 else y_span + c(-1, 1) * max(0.5, abs(y_span[1L]) * 1e-6)

  fmt_uniform <- function(v) {
    if (!length(v)) return(character())
    if (max(abs(v), na.rm = TRUE) >= 1e6 || (any(v != 0) && min(abs(v[v != 0]), na.rm = TRUE) < 1e-4)) {
      return(metaUI_minus(format(v, trim = TRUE, drop0trailing = TRUE, decimal.mark = ".")))
    }
    if (all(abs(v - round(v)) < 1e-9)) {
      s <- formatC(round(v), format = "f", digits = 0L, decimal.mark = ".")
    } else {
      raw <- format(v, trim = TRUE, drop0trailing = TRUE, scientific = FALSE, decimal.mark = ".")
      decs <- ifelse(grepl(".", raw, fixed = TRUE), nchar(sub("^[^.]*\\.", "", raw)), 0L)
      s <- formatC(v, format = "f", digits = min(4L, max(decs)), decimal.mark = ".")
    }
    metaUI_minus(s)
  }
  svg_num <- function(x) sub("\\.?0+$", "", formatC(x, format = "f", digits = 2L, decimal.mark = "."))

  x_ticks <- pretty(range(mod_vals, na.rm = TRUE), 6)
  x_ticks <- x_ticks[x_ticks >= x_span[1L] & x_ticks <= x_span[2L]]
  if (!length(x_ticks)) {
    x_ticks <- pretty(x_span, 5)
    x_ticks <- x_ticks[x_ticks >= x_span[1L] & x_ticks <= x_span[2L]]
  }
  if (length(x_ticks) > 7L) x_ticks <- x_ticks[unique(as.integer(round(seq(1, length(x_ticks), length.out = 6L))))]
  x_labs <- metaUI_minus(format(x_ticks, trim = TRUE, drop0trailing = TRUE, decimal.mark = "."))

  if (ratio_scale) {
    yt <- metaUI_ratio_ticks(y_span, 7)
    y_ticks <- log(yt)
    keep_y <- is.finite(y_ticks) & y_ticks >= y_span[1L] & y_ticks <= y_span[2L]
    yt <- yt[keep_y]; y_ticks <- y_ticks[keep_y]
    if (!length(y_ticks)) {
      y_ticks <- pretty(y_span, 5)
      y_ticks <- y_ticks[y_ticks >= y_span[1L] & y_ticks <= y_span[2L]]
      yt <- exp(y_ticks)
    }
    if (length(y_ticks) > 7L) {
      idx_y <- unique(as.integer(round(seq(1, length(y_ticks), length.out = 6L))))
      yt <- yt[idx_y]; y_ticks <- y_ticks[idx_y]
    }
    y_labs <- metaUI_minus(format(yt, trim = TRUE, drop0trailing = TRUE, decimal.mark = "."))
  } else {
    y_ticks <- pretty(y_span, 7)
    y_ticks <- y_ticks[y_ticks >= y_span[1L] & y_ticks <= y_span[2L]]
    if (!length(y_ticks)) {
      y_ticks <- pretty(y_span, 5)
      y_ticks <- y_ticks[y_ticks >= y_span[1L] & y_ticks <= y_span[2L]]
    }
    if (length(y_ticks) > 7L) y_ticks <- y_ticks[unique(as.integer(round(seq(1, length(y_ticks), length.out = 6L))))]
    y_labs <- fmt_uniform(y_ticks)
  }

  W <- 540; H <- 340
  ml <- max(58, 28 + 7.5 * max(nchar(y_labs), 3L))
  mr <- 14; mt <- 14; mb <- 48
  pw <- W - ml - mr; ph <- H - mt - mb
  sx <- function(x) svg_num(ml + (x - x_span[1L]) / diff(x_span) * pw)
  sy <- function(y) svg_num(mt + ph - (y - y_span[1L]) / diff(y_span) * ph)
  sy_off <- function(y, dy) svg_num(mt + ph - (y - y_span[1L]) / diff(y_span) * ph + dy)

  y_grid <- if (length(y_ticks)) paste0('<line x1="', svg_num(ml), '" x2="', svg_num(W - mr), '" y1="', sy(y_ticks), '" y2="', sy(y_ticks),
                   '" stroke="', colours$grid, '" stroke-width="1"/>', collapse = "") else ""
  zero_line <- if (0 >= y_span[1L] && 0 <= y_span[2L])
    paste0('<line x1="', svg_num(ml), '" x2="', svg_num(W - mr), '" y1="', sy(0), '" y2="', sy(0),
           '" stroke="', colours$slate, '" stroke-width="1" opacity="0.7"/>') else ""
  x_axis_line <- paste0('<line x1="', svg_num(ml), '" x2="', svg_num(W - mr), '" y1="', svg_num(H - mb), '" y2="', svg_num(H - mb),
                        '" stroke="', colours$slate, '" stroke-width="1"/>')
  x_tick_marks <- if (length(x_ticks)) paste0('<line x1="', sx(x_ticks), '" x2="', sx(x_ticks),
                        '" y1="', svg_num(H - mb), '" y2="', svg_num(H - mb + 5),
                        '" stroke="', colours$slate, '" stroke-width="1"/>', collapse = "") else ""

  # Split ribbon and regression line on non-finite gaps so missing CIs never bridge across invalid regions.
  ribbon <- ""
  fit_line <- ""
  if (nrow(fitted) >= 2L) {
    ci_ok <- is.finite(fitted$ci.lb) & is.finite(fitted$ci.ub)
    if (any(ci_ok)) {
      r_ci <- rle(ci_ok)
      ends <- cumsum(r_ci$lengths); starts <- ends - r_ci$lengths + 1L
      segs <- character()
      for (b in which(r_ci$values & r_ci$lengths >= 2L)) {
        idx <- starts[b]:ends[b]
        rx <- c(sx(fitted$mod[idx]), rev(sx(fitted$mod[idx])))
        ry <- c(sy(fitted$ci.ub[idx]), rev(sy(fitted$ci.lb[idx])))
        segs <- c(segs, paste0('<polygon points="', paste(rx, ry, sep = ",", collapse = " "),
                               '" fill="', colours$accent, '" fill-opacity="0.16" stroke="none"/>'))
      }
      ribbon <- paste(segs, collapse = "")
    }
    pred_ok <- is.finite(fitted$pred)
    if (any(pred_ok)) {
      r_pr <- rle(pred_ok)
      ends <- cumsum(r_pr$lengths); starts <- ends - r_pr$lengths + 1L
      segs <- character()
      for (b in which(r_pr$values & r_pr$lengths >= 2L)) {
        idx <- starts[b]:ends[b]
        line_pts <- paste(sx(fitted$mod[idx]), sy(fitted$pred[idx]), sep = ",", collapse = " ")
        segs <- c(segs, paste0('<polyline points="', line_pts, '" fill="none" stroke="', colours$accent, '" stroke-width="2.2"/>'))
      }
      fit_line <- paste(segs, collapse = "")
    }
  }

  esc_hover <- htmltools::htmlEscape(hover)
  circles <- paste0(
    '<circle cx="', sx(x_plot), '" cy="', sy(shown), '" r="', svg_num(r_pt),
    '" fill="', colours$slate, '" fill-opacity="0.65" stroke="', colours$background,
    '" stroke-width="0.6"><title>', esc_hover, '</title></circle>',
    collapse = ""
  )

  x_lab_svg <- if (length(x_ticks)) paste0('<text x="', sx(x_ticks), '" y="', svg_num(H - mb + 20),
                      '" text-anchor="middle" font-size="13" fill="', colours$slate, '">',
                      htmltools::htmlEscape(x_labs), '</text>', collapse = "") else ""
  y_lab_svg <- if (length(y_ticks)) paste0('<text x="', svg_num(ml - 8), '" y="', sy_off(y_ticks, 4.5),
                      '" text-anchor="end" font-size="13" fill="', colours$slate, '">',
                      htmltools::htmlEscape(y_labs), '</text>', collapse = "") else ""
  mod_label <- sub("^metaUI__filter_", "", moderator)
  x_title <- paste0('<text x="', svg_num(ml + pw / 2), '" y="', svg_num(H - 6),
                    '" text-anchor="middle" font-size="14" fill="', colours$ink, '">',
                    htmltools::htmlEscape(mod_label), '</text>')
  y_title_svg <- sub("(^|[[:space:]])([A-Za-z])$", "\\1<tspan font-style=\"italic\">\\2</tspan>",
                     htmltools::htmlEscape(axis_title))
  y_title <- paste0('<text transform="rotate(-90 16 ', svg_num(mt + ph / 2), ')" x="16" y="', svg_num(mt + ph / 2),
                    '" text-anchor="middle" font-size="14" fill="', colours$ink, '">',
                    y_title_svg, '</text>')

  paste0(
    '<div class="metaui-svg-plot" style="width:100%;max-width:680px;">',
    '<svg viewBox="0 0 ', svg_num(W), ' ', svg_num(H), '" width="100%" role="img" aria-label="',
    htmltools::htmlEscape(paste(mod_label, "moderation scatter plot"), attribute = TRUE),
    '" style="display:block;background:', colours$background, ';font-family:\'metaUI Sans\',Arial,sans-serif;">',
    y_grid, zero_line, ribbon, circles, fit_line, x_axis_line, x_tick_marks, x_lab_svg, y_lab_svg, x_title, y_title,
    '</svg></div>'
  )
}

# Lightweight base-R histogram for numeric distributions on the Sample tab (avoids loading ggplot2).
# Draws 24 equal-width bins, horizontal gridlines, a full-width solid x-axis line with ticks, and "Effects" y-label.
metaUI_hist_base <- function(values, colours = metaUI_plot_colours(), bg = NA) {
  vals <- as.numeric(values)
  vals <- vals[is.finite(vals)]
  if (!length(vals)) {
    graphics::plot.new()
    return(invisible(NULL))
  }
  rng <- range(vals)
  brks <- if (diff(rng) > 0) seq(rng[1L], rng[2L], length.out = 25L) else rng[1L] + c(-1, 1) * max(0.5, abs(rng[1L]) * 1e-6)
  h <- graphics::hist(vals, breaks = brks, plot = FALSE)
  y_breaks <- unique(floor(pretty(c(0, max(h$counts)), 3L)))
  y_breaks <- y_breaks[y_breaks >= 0]
  if (length(y_breaks) < 2L) y_breaks <- unique(c(0, max(1, max(h$counts))))
  y_lim <- c(0, max(max(y_breaks), max(h$counts) * 1.04))

  y_chars <- max(nchar(format(y_breaks, trim = TRUE, scientific = FALSE)), 1L)
  mar_l <- max(3.6, 2.2 + 0.5 * y_chars)
  mtext_line <- mar_l - 1.05

  dev_name <- names(grDevices::dev.cur())[1L]
  win_gdi <- identical(.Platform$OS.type, "windows") && isTRUE(dev_name %in% c("windows", "png", "bmp", "jpeg", "tiff"))
  family <- metaUI_plot_font(colours)
  hist_family <- if (!win_gdi && nzchar(family)) family else ""
  op <- graphics::par(
    mar = c(2.4, mar_l, 0.7, 0.6), bg = bg, fg = colours$ink,
    col.axis = colours$slate, col.lab = colours$ink,
    family = hist_family,
    las = 1, cex = 0.85, mgp = c(2.4, 0.55, 0)
  )
  on.exit(graphics::par(op), add = TRUE)

  graphics::plot.new()
  graphics::plot.window(xlim = range(h$breaks), ylim = y_lim, yaxs = "i")
  grid_y <- y_breaks[y_breaks > 0]
  if (length(grid_y)) graphics::abline(h = grid_y, col = colours$grid, lwd = 0.7)
  graphics::rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1L], h$counts,
                 col = colours$bars, border = colours$background, lwd = 0.7)
  graphics::abline(h = 0, col = colours$slate, lwd = 0.95)
  graphics::axis(1, col = NA, col.ticks = colours$slate, lwd.ticks = 0.85,
                 tcl = -0.35, cex.axis = 0.95)
  graphics::axis(2, at = y_breaks, col = NA, col.ticks = NA, cex.axis = 0.95)
  graphics::mtext("Effects", side = 2, line = mtext_line, las = 0, cex = 0.92, col = colours$ink)
  invisible(h)
}

# Duval-Tweedie L0, adapted from meta 8.5.0 trimfill.meta and estimate.missing
# (Guido Schwarzer et al., GPL >= 2). Common-effect trimming, average-rank ties,
# floor(L0 + .5), and return the current solution after 50 iterations.
# Estimation uses metafor; the rank/trim iteration stays explicit.
metaUI_trimfill <- function(df, control = list(), n.iter.max = 50L) {
  y <- df$metaUI__effect_size; se <- df$metaUI__se
  # Keep meta's initial ML fit so its warnings and failures are also reported.
  initial <- metaUI_univariate(y, se, control = control)
  keep <- !is.na(y) & !is.na(se)
  if (any(!keep)) warning(sum(!keep), " observation(s) dropped due to missing values")
  y <- y[keep]; se <- se[keep]; k <- length(y)
  if (k <= 2L) {
    warning("Minimal number of three studies for trim-and-fill method")
    return(NULL)
  }
  left <- sign(metaUI_egger(y, se)$estimate[1]) == 1
  if (!left) y <- -y
  ord <- order(y); y <- y[ord]; se <- se[ord]
  centre <- stats::weighted.mean(y, 1 / se^2)
  k0 <- 0L; last <- -1L; iteration <- 0L
  while (last != k0 && k0 <= k - 1L && iteration < n.iter.max) {
    iteration <- iteration + 1L; last <- k0
    sel <- seq_len(k - k0)
    centre <- stats::weighted.mean(y[sel], 1 / se[sel]^2)
    ranks <- rank(abs(y - centre)) * sign(y - centre)
    l0 <- (4 * sum(ranks[ranks > 0]) - k * (k + 1)) / (2 * k - 1)
    k0 <- floor(max(0, l0 + .5))
  }
  k0 <- min(k0, k - 1L)
  filled <- if (k0 > 0L) seq.int(k - k0 + 1L, k) else integer()
  yy <- c(y[order(ord)], 2 * centre - y[filled])
  ss <- c(se[order(ord)], se[filled])
  if (!left) yy <- -yy
  fit <- metaUI_univariate(yy, ss, control = control)
  fit$k0 <- k0; fit$left <- unname(left); fit$n.iter <- iteration
  fit$unfilled <- as.numeric(initial$b)
  fit
}

# Vectorized truncated-normal log-likelihood of ML p-uniform* (van Aert & van Assen, 2023),
# matching puniform 0.2.8 ml_star() / ml_star_tau() without per-study mapply() overhead.
metaUI_puni_star_ll <- function(d, tau, yi, vi, ycv, sig_t = NULL, sig_f = NULL) {
  n <- length(yi)
  if (!n) return(0)
  if (is.null(sig_t) && is.null(sig_f)) {
    sig <- yi > ycv
    if (anyNA(sig)) return(NA_real_)
    sig_t <- which(sig)
    sig_f <- which(!sig)
  }
  sd <- sqrt(vi + tau^2)
  log_dens <- stats::dnorm(yi, mean = d, sd = sd, log = TRUE)
  log_norm <- numeric(n)
  if (length(sig_t)) log_norm[sig_t] <- stats::pnorm(ycv[sig_t], mean = d, sd = sd[sig_t], lower.tail = FALSE, log.p = TRUE)
  if (length(sig_f)) log_norm[sig_f] <- stats::pnorm(ycv[sig_f], mean = d, sd = sd[sig_f], lower.tail = TRUE, log.p = TRUE)
  sum(log_dens - log_norm)
}

# ML p-uniform* adapted from puniform 0.2.8 puni_star(..., method = "ML", boot = FALSE)
# (Robbie C.M. van Aert, GPL >= 2), using the vectorized log-likelihood above.
metaUI_puni_star_fit <- function(df, alpha = 0.05, side = "right") {
  # Adapted from puniform 0.2.8 puni_star(..., method = "ML") by Robbie C.M. van Aert (GPL >= 2;
  # https://github.com/RobbievanAert/puniform), vectorized in pure R under metaUI's GPL-3 licence.
  if (!is.character(side) || length(side) != 1L || !side %in% c("right", "left"))
    stop("side must be \"right\" or \"left\".", call. = FALSE)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop("alpha must be a finite number in (0, 1).", call. = FALSE)
  yi <- as.numeric(df$metaUI__effect_size)
  vi <- as.numeric(df$metaUI__variance)
  if (length(yi) != length(vi) || length(yi) < 2L)
    stop("P-uniform* requires at least two studies.", call. = FALSE)
  if (any(!is.finite(yi)) || any(!is.finite(vi)) || any(vi <= 0))
    stop("P-uniform* requires finite effects and positive variances.", call. = FALSE)
  zval <- yi / sqrt(vi)
  pval <- if (side == "right") stats::pnorm(zval, lower.tail = FALSE) else stats::pnorm(zval)
  zcv <- stats::qnorm(alpha / 2, lower.tail = FALSE)
  if (side == "left") yi <- -yi
  ycv <- zcv * sqrt(vi)
  sig <- yi > ycv
  sig_t <- which(sig)
  sig_f <- which(!sig)
  ksig <- sum(pval < alpha / 2)
  fn_par <- function(par) metaUI_puni_star_ll(par[1], par[2], yi, vi, ycv, sig_t, sig_f)
  fn_tau <- function(tau, d) metaUI_puni_star_ll(d, tau, yi, vi, ycv, sig_t, sig_f)
  fn_est <- function(d, tau) metaUI_puni_star_ll(d, tau, yi, vi, ycv, sig_t, sig_f)
  out <- stats::optim(par = c(mean(yi), stats::sd(yi)), fn = fn_par, lower = c(-Inf, 0),
    method = "L-BFGS-B", control = list(fnscale = -1, maxit = 300))
  est <- out$par[1]
  tau.est <- out$par[2]
  if (out$convergence != 0) {
    warning("Convergence code is non-zero indicating convergence issues. Try changing the control parameters 'fnscale' and 'maxit' to reach convergence.", call. = FALSE)
  }
  ll <- out$value
  if (is.na(est) && is.na(tau.est)) {
    lb <- ub <- tau.lb <- tau.ub <- NA_real_
  } else {
    chi95 <- stats::qchisq(0.95, df = 1)
    prof_est <- function(d) {
      ll0 <- stats::optimize(fn_tau, interval = c(0, 2), d = d, maximum = TRUE)$objective
      -2 * (ll0 - ll) - chi95
    }
    lb <- tryCatch(stats::uniroot(prof_est, interval = c(est - 3, est))$root, error = function(e) NA_real_)
    ub <- tryCatch(stats::uniroot(prof_est, interval = c(est, est + 3))$root, error = function(e) NA_real_)
    prof_tau <- function(tau) {
      ll0 <- stats::optimize(fn_est, interval = c(-2, 2), tau = tau, maximum = TRUE)$objective
      -2 * (ll0 - ll) - chi95
    }
    tau.lb <- if (isTRUE(prof_tau(0) < 0)) 0 else
      tryCatch(stats::uniroot(prof_tau, interval = c(max(0, tau.est - 3), tau.est))$root, error = function(e) NA_real_)
    tau.ub <- tryCatch(stats::uniroot(prof_tau, interval = c(tau.est, tau.est + 1))$root, error = function(e) NA_real_)
  }
  ll0_d <- stats::optimize(fn_tau, interval = c(0, 2), d = 0, maximum = TRUE)$objective
  L.0 <- -2 * (ll0_d - ll)
  pval.0 <- stats::pchisq(L.0, df = 1, lower.tail = FALSE)
  ll0_t <- stats::optimize(fn_est, interval = c(-2, 2), tau = 0, maximum = TRUE)$objective
  L.het <- -2 * (ll0_t - ll)
  pval.het <- 0.5 * stats::pchisq(L.het, df = 1, lower.tail = FALSE)
  if (side == "left") {
    est <- -est
    tmp <- ub
    ub <- -lb
    lb <- -tmp
  }
  structure(list(
    method = "ML", k = length(yi), ksig = ksig,
    est = est, ci.lb = lb, ci.ub = ub,
    L.0 = L.0, pval.0 = pval.0,
    tau2 = tau.est^2, tau2.lb = tau.lb^2, tau2.ub = tau.ub^2,
    L.het = L.het, pval.het = pval.het, pval.boot = NA,
    L.pb = NA, pval.pb = NA, optim.info = out
  ), metaUI_puni_star_alpha = alpha, metaUI_puni_star_side = side,
  # Intervals at other levels (metaUI_puni_star_interval()) are kept with this fit only.
  metaUI_interval_cache = new.env(parent = emptyenv()),
  class = c("metaUI_puni_star", "puni_staroutput"))
}

# P-uniform* reports only a 95% profile-likelihood interval. This repeats its profile
# (using the fit's significance threshold and side by default, or alpha = .05 two-sided) at another level.
# The paired LCL90 = ...[1] / UCL90 = ...[2] extractions share one profile: the result is kept in the
# fit's own cache (an environment that metaUI_puni_star_fit() attaches), keyed by the data it was
# computed from, so that it never outlives the fit or reaches another visitor's data.
metaUI_puni_star_interval <- function(mod, df, level = .90, alpha = NULL) {
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) || level <= 0 || level >= 1)
    stop("level must be a finite number in (0, 1).", call. = FALSE)
  if (is.null(alpha)) alpha <- attr(mod, "metaUI_puni_star_alpha")
  if (is.null(alpha)) alpha <- .05
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop("alpha must be a finite number in (0, 1).", call. = FALSE)
  yi <- as.numeric(df$metaUI__effect_size); vi <- as.numeric(df$metaUI__variance)
  side <- attr(mod, "metaUI_puni_star_side")
  if (is.null(side)) side <- "right"
  if (!is.character(side) || length(side) != 1L || !side %in% c("right", "left"))
    stop("side must be \"right\" or \"left\".", call. = FALSE)
  cache <- attr(mod, "metaUI_interval_cache")
  if (!is.environment(cache)) cache <- NULL
  key <- list(est = mod$est, tau2 = mod$tau2, yi = yi, vi = vi, level = level, alpha = alpha, side = side)
  if (!is.null(cache) && identical(cache$key, key)) return(cache$value)
  remember <- function(val) {
    if (!is.null(cache)) { cache$key <- key; cache$value <- val }
    val
  }
  if (!is.finite(mod$est) || length(yi) < 2L || length(yi) != length(vi) ||
      any(!is.finite(yi)) || any(!is.finite(vi)) || any(vi <= 0)) return(remember(c(NA_real_, NA_real_)))
  if (side == "left") yi <- -yi
  est_fit <- if (side == "left") -mod$est else mod$est
  ycv <- stats::qnorm(alpha / 2, lower.tail = FALSE) * sqrt(vi)
  sig <- yi > ycv
  if (anyNA(sig)) return(remember(c(NA_real_, NA_real_)))
  sig_t <- which(sig)
  sig_f <- which(!sig)
  fn_par <- function(par) metaUI_puni_star_ll(par[1], par[2], yi, vi, ycv, sig_t, sig_f)
  fn_tau <- function(tau, d) metaUI_puni_star_ll(d, tau, yi, vi, ycv, sig_t, sig_f)
  ll <- stats::optim(c(mean(yi), stats::sd(yi)), fn_par, lower = c(-Inf, 0),
    method = "L-BFGS-B", control = list(fnscale = -1, maxit = 300))$value
  chi_cv <- stats::qchisq(level, 1)
  profile <- function(d) -2 * (stats::optimize(fn_tau, c(0, 2), d = d, maximum = TRUE)$objective - ll) - chi_cv
  lb <- tryCatch(stats::uniroot(profile, c(est_fit - 3, est_fit))$root, error = function(e) NA_real_)
  ub <- tryCatch(stats::uniroot(profile, c(est_fit, est_fit + 3))$root, error = function(e) NA_real_)
  remember(if (side == "left") c(-ub, -lb) else c(lb, ub))
}

# Correlated and hierarchical effects (CHE; Pustejovsky & Tipton, 2022): sampling errors of effects
# from the same study correlate at the app's within-study correlation (metaUI_fit_models attaches
# it), .6 if none, as for RVE and the study-level averages. Fitted by REML with metaUI_che_reml(), as
# metafor::rma.mv() with V from metafor::vcalc() fits it. Containment degrees of freedom: t tests count
# studies rather than effects, so that many effects from few studies do not narrow the interval.
metaUI_multilevel_fit <- function(df, rho = attr(df, "metaUI_correlation")) {
  if (is.null(rho)) rho <- .6
  fit <- metaUI_che_reml(df$metaUI__effect_size, df$metaUI__variance, df$metaUI__study_id, df$metaUI__effect_id,
    rho = rho, test = "t", dfs = "contain")
  # As in metafor's fits, for authors' extractions that read other columns (mod$data).
  fit$data <- df
  fit
}

# A function of an optional package, looked up by name so that dependency scanners (renv, shinylive)
# do not list the package for apps whose code never calls it.
metaUI_pkg <- function(pkg, fun) getExportedValue(pkg, fun)

# The sampling covariance of metaUI_multilevel_fit() as a matrix, for authors' own metafor::rma.mv() models.
metaUI_che_vcov <- function(df, rho = attr(df, "metaUI_correlation")) {
  if (is.null(rho)) rho <- .6
  if (nrow(df) > 250) {
    V <- metaUI_che_vcov_sparse(df$metaUI__variance, df$metaUI__study_id, df$metaUI__effect_id, rho)
    if (!is.null(V)) return(V)
  }
  metaUI_pkg("metafor", "vcalc")(df$metaUI__variance, cluster = df$metaUI__study_id, obs = df$metaUI__effect_id,
    rho = rho, sparse = nrow(df) > 250)
}
# The sparse matrix of vcalc() above, built directly: v on the diagonal and rho * sqrt(v_i) * sqrt(v_j)
# between distinct effects of one study, in the input row order. vcalc() loops over every pair of
# effects in R; with 2,638 effects this took 0.01 s instead of 1.5 to 2.5 s, and a study with 1,200
# effects 55 MB and 0.1 s instead of 125 MB and 52 s (the result itself is 17 MB). Entries agree with
# vcalc() to about 1e-15 relative, because vcalc() forms most diagonal entries as
# v * 2 / (sqrt(2) * sqrt(2)); fitted estimates, limits and variance components to 1e-9. Returns NULL, so that
# vcalc() runs with its own checks, warnings and errors, unless the correlation is a single number in
# (0, 1) (a positive definite block for any study size; 0 would store explicit zeros), every variance
# is finite and positive, and no study repeats an effect id or has a missing id. Near singularity
# vcalc() tests the block numerically and may warn, so leave that region to it.
metaUI_che_vcov_sparse <- function(vi, study, effect, rho) {
  if (!is.numeric(rho) || is.object(rho) || !is.null(dim(rho)) || length(rho) != 1L || !is.finite(rho) ||
      rho <= 0 || 1 - rho <= max(sqrt(.Machine$double.eps), length(vi)^2 * .Machine$double.eps)) return(NULL)
  if (!is.numeric(vi) || !all(is.finite(vi) & vi > 0) || anyNA(study) || anyNA(effect)) return(NULL)
  # Distinct numeric study IDs can print alike. Let vcalc() retain their original grouping.
  if (anyDuplicated(as.character(unique(study)))) return(NULL)
  study <- as.character(study)
  if (length(study) != length(vi) || length(effect) != length(vi) ||
      anyDuplicated(data.frame(study, as.character(effect)))) return(NULL)
  k <- length(vi)
  group <- as.integer(factor(study, levels = unique(study)))
  rows <- split(seq_len(k), group)
  size <- lengths(rows, use.names = FALSE)[group]
  # Column-compressed storage: column j holds the rows of j's study in increasing order.
  i <- unlist(rows[group], use.names = FALSE)
  j <- rep.int(seq_len(k), size)
  s <- sqrt(vi)
  x <- rho * s[i] * s[j]
  diagonal <- i == j
  x[diagonal] <- vi[j[diagonal]]
  methods::new(methods::getClass("dgCMatrix", where = asNamespace("Matrix")), i = i - 1L, p = c(0L, cumsum(size)), x = x, Dim = c(k, k))
}

# The within-study correlation is the one declared for the app (metaUI_fit_models attaches it), .6 if none.
metaUI_rve_fit <- function(df) {
  # With one study robu() fails or gives a zero standard error, which would show as an interval of no width.
  if (length(unique(df$metaUI__study_id)) < 2L) stop("Robust variance estimation needs at least two studies", call. = FALSE)
  rho <- attr(df, "metaUI_correlation")
  fit <- metaUI_rve_ce(df$metaUI__effect_size, df$metaUI__variance, df$metaUI__study_id, rho = if (is.null(rho)) .6 else rho)
  # Tipton (2015): even corrected tests are unreliable below 4 small-sample degrees of freedom.
  dfs <- as.numeric(fit$reg_table$dfs[1])
  if (is.finite(dfs) && dfs < 4) warning("Small-sample degrees of freedom below 4 (df = ", formatC(dfs, format = "f", digits = 1), ")", call. = FALSE)
  fit
}

# Robust variance estimation with correlated-effects weights (Hedges, Tipton & Johnson, 2010) and the
# small-sample correction of Tipton (2015): the estimates of robumeta::robu(y ~ X, rho = rho,
# small = TRUE), which the tests check to 1e-10. robu() builds several effects-by-effects matrices,
# about 55 MB each with 2,600 effects, so one fit needed over 600 MB; this computes the same
# quantities study by study, in memory that grows linearly with the number of effects.
# The result has the parts of a robu object that metaUI and print() read.
metaUI_rve_ce <- function(y, v, study, rho = .6, X = matrix(1, length(y), 1, dimnames = list(NULL, "X.Intercept."))) {
  id <- as.integer(factor(study))
  o <- order(id)
  y <- y[o]; v <- v[o]; X <- X[o, , drop = FALSE]; id <- id[o]
  M <- length(y); N <- max(id); p1 <- ncol(X)
  k_j <- tabulate(id, N); k <- k_j[id]
  vbar <- stats::ave(v, id)
  rows <- split(seq_len(M), id)
  over_studies <- function(f) Reduce(`+`, lapply(rows, f))
  # First fit with weights 1 / (k_j * mean variance), then the moment estimator of tau^2.
  w <- 1 / (k * vbar)
  V <- solve(crossprod(X, w * X))
  e <- as.numeric(y - X %*% (V %*% crossprod(X, w * y)))
  Qe <- sum(w * e^2)
  tr <- function(A) sum(diag(A))
  XWJWX <- over_studies(function(i) tcrossprod(colSums(w[i] * X[i, , drop = FALSE])))
  XWkX <- over_studies(function(i) crossprod(X[i, , drop = FALSE], (w[i] / k[i]) * X[i, , drop = FALSE]))
  wkXJX <- over_studies(function(i) (w[i[1]] / k[i[1]]) * (tcrossprod(colSums(X[i, , drop = FALSE])) - crossprod(X[i, , drop = FALSE])))
  denom <- sum(w) - tr(V %*% XWJWX)
  term1 <- (Qe - N + tr(V %*% XWkX)) / denom
  term2 <- tr(V %*% wkXJX) / denom
  tau2 <- max(0, term1 + rho * term2)
  df_q <- N - tr(V %*% XWkX) - rho * tr(V %*% wkXJX)
  # Second fit, with tau^2 in the weights.
  rw <- 1 / (k * (vbar + tau2))
  Q <- solve(crossprod(X, rw * X))
  b <- as.numeric(Q %*% crossprod(X, rw * y))
  e <- as.numeric(y - X %*% b)
  # CR2: each study's residuals scaled by A_j = (I - X_j Q X_j' W_j)^(-1/2), with eigenvalues
  # below 1e-10 set to 0.
  meat <- matrix(0, p1, p1)
  U <- vector("list", N)
  for (j in seq_len(N)) {
    i <- rows[[j]]
    WX <- rw[i] * X[i, , drop = FALSE]
    ev <- eigen(diag(length(i)) - X[i, , drop = FALSE] %*% Q %*% t(WX), symmetric = TRUE)
    A <- ev$vectors %*% (ifelse(ev$values < 1e-10, 0, 1 / sqrt(pmax(ev$values, 1e-10))) * t(ev$vectors))
    meat <- meat + tcrossprod(crossprod(WX, A %*% e[i]))
    U[[j]] <- A %*% WX %*% Q
  }
  VR <- Q %*% meat %*% Q
  se <- sqrt(diag(VR))
  # Satterthwaite degrees of freedom: with G = W^(-1/2) [g_1 ... g_N] and g_j the j-th study's
  # column of (I - H)' A W X Q, df = tr(GG')^2 / sum((GG')^2). As Q = (X'WX)^-1, G'G equals
  # diag(s) - Z'QZ, with s_j = sum(u_j^2 / w_j) and z_j = X_j' u_j, so both terms come from
  # vectors over studies and p x p matrices, without any effects- or studies-sized matrix.
  dfs <- vapply(seq_len(p1), function(cc) {
    s <- vapply(seq_len(N), function(j) sum(U[[j]][, cc]^2 / rw[rows[[j]]]), numeric(1))
    Z <- matrix(vapply(seq_len(N), function(j) crossprod(X[rows[[j]], , drop = FALSE], U[[j]][, cc]), numeric(p1)), nrow = p1)
    QZ <- Q %*% Z
    d <- colSums(Z * QZ)                          # diagonal of Z'QZ
    QZZt <- QZ %*% t(Z)                           # p x p; tr((QZZ')^2) = sum((Z'QZ)^2)
    (sum(s) - sum(d))^2 / (sum(s^2) - 2 * sum(s * d) + sum(QZZt * t(QZZt)))
  }, numeric(1))
  t <- b / se
  prob <- 2 * (1 - stats::pt(abs(t), df = dfs))
  half <- stats::qt(.975, dfs) * se
  reg_table <- data.frame(labels = colnames(X), b.r = b, SE = se, t = t, dfs = dfs, prob = prob,
    CI.L = b - half, CI.U = b + half,
    sig = ifelse(prob < .01, "***", ifelse(prob > .01 & prob < .05, "**", ifelse(prob > .05 & prob < .1, "*", ""))))
  structure(list(reg_table = reg_table, b.r = matrix(b), VR.r = VR, dfs = dfs, k = k_j, N = N, M = M, p = p1 - 1L,
    mod_info = list(rho = rho, I.2 = max(0, (Qe - df_q) / Qe * 100), tau.sq = tau2, term1 = term1, term2 = term2),
    mod_label = c("RVE: Correlated Effects Model", "with Small-Sample Corrections"),
    mod_notice = "Note: If df < 4, do not trust the results", modelweights = "CORR", user_weighting = FALSE,
    small = TRUE, ml = stats::as.formula("y ~ 1", env = baseenv()), labels = colnames(X)), class = c("metaUI_rve", "robu"))
}

# Whether a single model row is an unchanged built-in Bayesian specification (metaUI_bayesian_spec()).
metaUI_is_builtin_bayesian <- function(spec) {
  if (!isTRUE(spec$aggregated[1])) return(FALSE)
  parsed <- metaUI_bg_parse_expr(spec$code[1])
  if (is.null(parsed) || !is.call(parsed$expr) || !identical(parsed$expr[[1L]], as.name("metaUI_bayesian_fit"))) return(FALSE)
  args <- as.list(parsed$expr)[-1L]
  if (!length(args) || !identical(args[[1L]], as.name("df"))) return(FALSE)
  named <- args[-1L]
  if (!length(named) || is.null(names(named)) || !all(names(named) %in% c("tau_scale", "max_studies")) || !"tau_scale" %in% names(named))
    return(FALSE)
  if (!all(vapply(named, function(v) is.numeric(v) && length(v) == 1L && is.finite(v), logical(1)))) return(FALSE)
  bay_ex <- c(es = "mod$qposterior(mu.p = 0.5)", LCL = "mod$qposterior(mu.p = 0.025)", UCL = "mod$qposterior(mu.p = 0.975)",
    k = "length(mod$y)", LCL90 = "mod$qposterior(mu.p = 0.05)", UCL90 = "mod$qposterior(mu.p = 0.95)")
  for (f in names(bay_ex)) {
    actual <- if (f %in% names(spec)) metaUI_bg_parse_expr(spec[[f]][1]) else NULL
    if (f %in% c("LCL90", "UCL90") && is.null(actual)) next
    if (!identical(actual, metaUI_bg_parse_expr(bay_ex[[f]]))) return(FALSE)
  }
  TRUE
}

# Whether every row in a models table is an unchanged built-in specification.
metaUI_models_builtin_only <- function(models) {
  if (!is.data.frame(models) || !nrow(models)) return(FALSE)
  rest <- setdiff(seq_len(nrow(models)), metaUI_bg_builtin_indices(models))
  !length(rest) || all(vapply(rest, function(i) metaUI_is_builtin_bayesian(models[i, , drop = FALSE]), logical(1)))
}

# Compact hash of a prepared selection for session cache keys, avoiding retaining full
# multi-megabyte data frame copies inside cache entries or opening_results.rds.
# Built-in models read only the core metaUI__* columns; custom models hash every column.
metaUI_df_hash <- function(df, all_cols = FALSE) {
  if (is.character(df) && length(df) == 1L) return(df)
  if (isTRUE(all_cols)) {
    attr(df, "metaUI_source_data") <- NULL
    attr(df, "metaUI_source_rows") <- NULL
    return(rlang::hash(list(all_cols = TRUE, df = df)))
  }
  core_cols <- intersect(c("metaUI__study_id", "metaUI__effect_id", "metaUI__effect_size",
    "metaUI__variance", "metaUI__se", "metaUI__es_type", "metaUI__display_scale",
    "metaUI__direction", "metaUI__pvalue", "metaUI__N", "metaUI__es_label",
    "metaUI__article_label"), names(df))
  rlang::hash(list(
    all_cols = FALSE,
    nrow = nrow(df),
    cols = unclass(df)[core_cols],
    comp = attr(df, "metaUI_computation"),
    applied = attr(df, "metaUI_applied_filters"),
    upload = attr(df, "metaUI_upload_info"),
    corr = attr(df, "metaUI_correlation"),
    runtime_rows = attr(df, "metaUI_runtime_rows"),
    validation = attr(df, "metaUI_validation")
  ))
}

# A least-recently-used store that the sessions of one app share, bounded by its number of entries and
# by the memory its values take (utils::object.size()); a value larger than max_bytes is not kept.
# Created in the app's global.R, so it belongs to that app and lasts only as long as its R process.
# Keys are strings (hashes) built by the caller, who also decides what may enter: the app admits only
# fits of its own published data, never uploads. max_entries = 0 keeps nothing.
metaUI_shared_cache <- function(max_entries = 3L, max_bytes = 64 * 1024^2) {
  if (length(max_entries) != 1L || !is.numeric(max_entries) || !is.finite(max_entries) || max_entries < 0)
    stop("max_entries must be a nonnegative number.")
  if (length(max_bytes) != 1L || !is.numeric(max_bytes) || is.na(max_bytes) || max_bytes < 0)
    stop("max_bytes must be a nonnegative number.")
  store <- new.env(parent = emptyenv())
  store$entries <- list() # most recently used first; each list(key, value, bytes)
  find <- function(key) which(vapply(store$entries, function(e) identical(e$key, key), logical(1)))
  list(
    get = function(key) {
      if (is.null(key) || max_entries < 1) return(NULL)
      i <- find(key)
      if (!length(i)) return(NULL)
      entry <- store$entries[[i[1]]]
      store$entries <- c(list(entry), store$entries[-i[1]])
      entry$value
    },
    put = function(key, value) {
      if (is.null(key) || max_entries < 1) return(invisible(FALSE))
      bytes <- as.numeric(utils::object.size(value))
      if (!is.finite(bytes) || bytes > max_bytes) return(invisible(FALSE))
      i <- find(key)
      entries <- c(list(list(key = key, value = value, bytes = bytes)), if (length(i)) store$entries[-i] else store$entries)
      entries <- utils::head(entries, max_entries)
      # The oldest entries leave first until the rest fit within max_bytes.
      store$entries <- entries[cumsum(vapply(entries, function(e) e$bytes, numeric(1))) <= max_bytes]
      invisible(TRUE)
    },
    size = function() list(entries = length(store$entries), bytes = sum(vapply(store$entries, function(e) e$bytes, numeric(1)))),
    keys = function() vapply(store$entries, function(e) e$key, character(1)),
    clear = function() store$entries <- list()
  )
}

# One cache per server session. Keys hash the selection data (all columns when custom models
# are present) alongside exact model specifications and settings. `shared`, if given, is
# list(store = metaUI_shared_cache(), key = function(df, models, correlation, aggregation)): a store
# that the app's sessions share, and the key under which a fit may enter it (NULL: it may not).
metaUI_fit_cache <- function(max_entries = 3L, limit = 3L, seed = NULL, shared = NULL) {
  if (length(max_entries) != 1L || !is.numeric(max_entries) || !is.finite(max_entries) ||
      max_entries < 0 || max_entries > limit || max_entries != as.integer(max_entries))
    stop("fit_cache_entries must be an integer from 0 to ", limit, ".")
  make_key <- function(df, models, correlation, aggregation) {
    all_cols <- !metaUI_models_builtin_only(models)
    list(data_hash = metaUI_df_hash(df, all_cols = all_cols), models = models,
      correlation = correlation, aggregation = aggregation)
  }
  normalize_seed <- function(s) {
    if (is.null(s)) return(NULL)
    if (is.list(s$key) && is.null(s$key[["data_hash"]]) && is.data.frame(s$key[["data"]])) {
      s$key <- make_key(s$key[["data"]], s$key$models, s$key$correlation, s$key$aggregation)
    }
    s
  }
  # The build's fit of the default selection (seed) answers even when the session keeps no fits of its own:
  # every visitor opens on it anyway. Apps that must fit afresh are built with opening_results = FALSE.
  entries <- if (is.null(seed)) list() else list(normalize_seed(seed))
  remember <- function(key, value) if (max_entries > 0L) {
    match <- which(vapply(entries, function(x) identical(x$key, key), logical(1)))
    if (length(match) > 0L) entries <<- entries[-match]
    entries <<- utils::head(c(list(list(key = key, value = value)), entries), max_entries)
  }
  shared_key <- function(df, models, correlation, aggregation) if (!is.null(shared)) shared$key(df, models, correlation, aggregation)
  # A fit another session made of the same published selection, kept by this session too once found.
  from_shared <- function(skey, key) {
    value <- if (!is.null(shared) && !is.null(skey)) shared$store$get(skey)
    if (!is.null(value)) remember(key, value)
    value
  }
  # The prediction level is fixed for an app, so it is not part of the key.
  cached <- function(df, models, correlation = .6, aggregation = "unweighted", prediction_level = 95, progress = NULL) {
    started <- proc.time()[["elapsed"]]
    key <- make_key(df, models, correlation, aggregation)
    match <- which(vapply(entries, function(x) identical(x$key, key), logical(1)))
    hit <- length(match) > 0L
    if (hit) {
      entry <- entries[[match[1]]]
      entries <<- c(list(entry), entries[-match[1]])
      result <- entry$value
    } else {
      skey <- shared_key(df, models, correlation, aggregation)
      result <- from_shared(skey, key)
      hit <- !is.null(result)
      if (!hit) {
        result <- metaUI_fit_models(df, models, correlation, aggregation, prediction_level, progress = progress)
        remember(key, result)
        if (!is.null(shared) && !is.null(skey)) shared$store$put(skey, result)
      }
    }
    result$table$cache_hit <- hit
    result$cache_hit <- hit
    result$calculation_seconds <- proc.time()[["elapsed"]] - started
    result
  }
  attr(cached, "clear") <- function() entries <<- list()
  attr(cached, "peek") <- function(df, models, correlation = .6, aggregation = "unweighted") {
    key <- make_key(df, models, correlation, aggregation)
    match <- which(vapply(entries, function(x) identical(x$key, key), logical(1)))
    if (length(match) > 0L) entries[[match[1]]]$value else from_shared(shared_key(df, models, correlation, aggregation), key)
  }
  attr(cached, "peek_model") <- function(df, model_spec, correlation = .6, aggregation = "unweighted") {
    target <- as.list(model_spec)
    dh_core <- NULL; dh_all <- NULL
    for (entry in entries) {
      if (!identical(entry$key$correlation, correlation) ||
          !identical(entry$key$aggregation, aggregation)) next
      em <- entry$key$models
      if (!is.data.frame(em) || !nrow(em)) next
      all_cols <- !metaUI_models_builtin_only(em)
      dh <- if (all_cols) {
        if (is.null(dh_all)) dh_all <- metaUI_df_hash(df, all_cols = TRUE)
        dh_all
      } else {
        if (is.null(dh_core)) dh_core <- metaUI_df_hash(df, all_cols = FALSE)
        dh_core
      }
      if (!identical(entry$key$data_hash, dh)) next
      idx <- which(vapply(seq_len(nrow(em)), function(k) {
        identical(as.list(em[k, , drop = FALSE]), target)
      }, logical(1)))
      if (length(idx) > 0L) {
        k <- idx[1]
        val <- entry$value
        if (!is.null(val$table) && nrow(val$table) >= k) {
          return(list(
            row = val$table[k, , drop = FALSE],
            fit = val$fits[[k]],
            component = val$components[[k]],
            loo = val$loo[[k]],
            part = if (length(val$rows) >= k) val$rows[[k]]
          ))
        }
      }
    }
    NULL
  }
  attr(cached, "put") <- function(df, models, correlation = .6, aggregation = "unweighted", value) {
    if (max_entries <= 0L) return(invisible(FALSE))
    remember(make_key(df, models, correlation, aggregation), value)
    if (!is.null(shared)) shared$store$put(shared_key(df, models, correlation, aggregation), value)
    invisible(TRUE)
  }
  cached
}

# The table metaUI_fit_models(df, models, ...) returns, reusing the rows of models a session has already
# fitted on identical data. Each `peekers` entry is a cache's peek_model(). A model's own row depends
# only on the data, the settings and its specification, so a reused row is the row a fresh fit returns,
# apart from fit_seconds; the others are fitted together. cache_hit marks the reused rows. Fits are not kept.
metaUI_fit_rows <- function(df, models, correlation = .6, aggregation = "unweighted", prediction_level = 95, peekers = list()) {
  rows <- lapply(seq_len(nrow(models)), function(j) {
    for (peek in peekers) {
      hit <- peek(df, models[j, , drop = FALSE], correlation, aggregation)
      if (is.data.frame(hit$part) && nrow(hit$part) == 1L) return(hit$part)
    }
    NULL
  })
  missing <- which(vapply(rows, is.null, logical(1)))
  if (length(missing) == nrow(models)) {
    table <- metaUI_fit_models(df, models, correlation, aggregation, prediction_level)$table
    table$cache_hit <- rep(FALSE, nrow(table))
    return(table)
  }
  if (length(missing)) rows[missing] <- metaUI_fit_models(df, models[missing, , drop = FALSE], correlation, aggregation, prediction_level)$rows
  # As metaUI_fit_assemble() binds them.
  table <- metaUI_bind_rows(rows)
  table$pet_peese_selected <- metaUI_pet_peese(table)
  table$role <- NULL
  table$cache_hit <- !seq_len(nrow(table)) %in% missing
  table
}

# Precomputed default analysis (opening_precompute() in the package). It answers for this
# app only while the files that determine it are unchanged, and the R and model package
# versions match the build machine; ui.R also sets the default filters, but the fit's cache
# key already checks those, so only the shown HTML depends on it.
metaUI_expr_uses_package <- function(expr, pkg) {
  if (is.call(expr)) {
    fun <- expr[[1L]]
    if (is.symbol(fun) && as.character(fun) %in% c("::", ":::") && length(expr) >= 2L) {
      ns <- expr[[2L]]
      if ((is.symbol(ns) || is.character(ns)) && identical(as.character(ns), pkg)) return(TRUE)
    }
    call_name <- if (is.symbol(fun)) as.character(fun)
      else if (is.call(fun) && is.symbol(fun[[1L]]) && as.character(fun[[1L]]) %in% c("::", ":::") &&
               length(fun) >= 3L && is.symbol(fun[[3L]])) as.character(fun[[3L]]) else ""
    if (call_name %in% c("library", "require", "requireNamespace")) {
      matched <- tryCatch(match.call(get(call_name, envir = baseenv()), expr), error = function(e) NULL)
      if (!is.null(matched)) {
        args <- as.list(matched)[-1L]
        if ("package" %in% names(args) && !identical(args[["package"]], quote(expr = ))) {
          arg_pkg <- args[["package"]]
          char_only <- "character.only" %in% names(args) &&
            !identical(args[["character.only"]], quote(expr = )) && isTRUE(args[["character.only"]])
          if (call_name == "requireNamespace") {
            if (is.character(arg_pkg) && length(arg_pkg) == 1L && identical(arg_pkg, pkg)) return(TRUE)
          } else if (!char_only && (is.symbol(arg_pkg) || is.character(arg_pkg)) &&
                     length(as.character(arg_pkg)) == 1L && identical(as.character(arg_pkg), pkg)) {
            return(TRUE)
          } else if (char_only && is.character(arg_pkg) &&
                     length(arg_pkg) == 1L && identical(arg_pkg, pkg)) {
            return(TRUE)
          }
        }
      }
    }
  }
  if (!is.call(expr) && !is.expression(expr) && !is.pairlist(expr)) return(FALSE)
  for (i in seq_along(expr)) {
    if (!identical(expr[[i]], quote(expr = )) && metaUI_expr_uses_package(expr[[i]], pkg)) return(TRUE)
  }
  FALSE
}

metaUI_opening_files <- function(dir = ".") {
  files <- c(setdiff(list.files(dir, pattern = "[.]R$"), "ui.R"), "dataset.rds")
  author_files <- setdiff(files, c("dataset.rds", "global.R", "server.R", "analysis.R", "bayesian.R",
    "code_export.R", "computations.R", "dmetar_contributions.R", "selection_links.R"))
  author_uses <- function(pkg) any(vapply(author_files, function(f) {
    parsed <- tryCatch(parse(file.path(dir, f), keep.source = FALSE), error = function(e) NULL)
    !is.null(parsed) && metaUI_expr_uses_package(parsed, pkg)
  }, logical(1)))
  # metafor, Matrix and clubSandwich fit only the authors' own models and 2x2 counts; their versions count
  # where the build listed them (dependencies.csv), and always where that list is missing.
  deps_file <- file.path(dir, "dependencies.csv")
  listed <- if (file.exists(deps_file)) tryCatch(as.character(utils::read.csv(deps_file, stringsAsFactors = FALSE)$package), error = function(e) NULL)
  backed <- c("metafor", "Matrix", "clubSandwich")
  uses_pkg <- function(pkg) (!is.null(listed) && pkg %in% listed) || author_uses(pkg)
  packages <- c(if (is.null(listed)) backed else intersect(backed, listed), if (uses_pkg("robumeta")) "robumeta",
    if (uses_pkg("puniform")) "puniform", if (uses_pkg("weightr")) "weightr", "poibin")
  versions <- vapply(packages, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), character(1))
  c(unname(tools::md5sum(file.path(dir, files))), paste(R.version$major, R.version$minor, sep = "."), paste(packages, versions))
}
metaUI_opening_load <- function(dir = ".") {
  path <- file.path(dir, "opening_results.rds")
  if (!file.exists(path)) return(NULL)
  saved <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(saved) || !identical(saved$files, metaUI_opening_files(dir))) return(NULL)
  if (!identical(saved$ui, unname(tools::md5sum(file.path(dir, "ui.R"))))) saved$html <- NULL
  # The saved Summary has no author notes; preview_app() renders it afresh (the fits are still reused).
  if (!is.null(getOption("metaUI.author"))) saved$html <- NULL
  saved
}

metaUI_reuse_fit <- function(results, models, code, df, fallback) {
  same_data <- if (!is.null(results[["fit_data_hash"]])) {
    identical(results[["fit_data_hash"]], metaUI_df_hash(df))
  } else {
    identical(results[["fit_data"]], df)
  }
  if (!same_data) return(fallback())
  idx <- which(models$code == code & !models$aggregated)
  for (i in idx) {
    if (results$table$status[i] != "ok" || results$table$reflected[i]) next
    if (!is.null(results$components[[i]])) return(results$components[[i]])
    if (!is.null(results$fits[[i]])) return(results$fits[[i]])
  }
  fallback()
}

# Typical sampling variance (k - 1) / tr(P) of an intercept-only model whose sampling covariance V
# is block-diagonal by study (metafor's I^2 for multilevel models); with independent sampling errors
# this is Higgins & Thompson's (2002) value. Solved study by study, so it stays fast for large data.
metaUI_typical_variance <- function(V, study) {
  k <- NROW(V)
  if (k < 2L || length(study) != k) return(NA_real_)
  trace <- 0; s <- numeric(k)
  for (idx in split(seq_len(k), as.character(study))) {
    W <- solve(as.matrix(V[idx, idx, drop = FALSE]))
    trace <- trace + sum(diag(W)); s[idx] <- rowSums(W)
  }
  (k - 1) / (trace - sum(s^2) / sum(s))
}

metaUI_heterogeneity <- function(mod, df) {
  # Needs replication both between and within studies, and an identified split from the fitted model.
  split_fixed <- is.logical(mod$sigma2_fixed) && length(mod$sigma2_fixed) == 2L && any(mod$sigma2_fixed)
  has_multi_study <- length(unique(df$metaUI__study_id)) > 1L
  has_within <- anyDuplicated(df$metaUI__study_id) > 0L
  identified <- has_multi_study && has_within && !split_fixed
  # A random-effects (rma.uni) fit has one variance, tau^2.
  # It is all between-study variance.
  sigma2 <- if (is.null(mod$sigma2)) mod$tau2 else mod$sigma2
  single <- length(sigma2) == 1L
  # I^2: the share of the variance of observed effects that is between true effects, against the "typical"
  # sampling variance of Higgins & Thompson (2002, doi:10.1002/sim.1186); for multilevel models, per level
  # as in Cheung (2014, doi:10.1037/a0032968). For rma.uni this equals metafor's I2.
  # A CHE model's sampling errors correlate within studies, which the typical variance takes into account.
  w <- 1 / df$metaUI__variance[is.finite(df$metaUI__variance) & df$metaUI__variance > 0]
  typical <- if (!is.null(mod$typical)) mod$typical else if (!is.null(mod$V) && NROW(mod$V) == nrow(df))
    metaUI_typical_variance(mod$V, df$metaUI__study_id) else if (length(w) > 1L) (length(w) - 1) * sum(w) / (sum(w)^2 - sum(w^2)) else NA_real_
  share <- function(x) if (is.finite(x) && is.finite(typical)) 100 * x / (sum(sigma2) + typical) else NA_real_
  data.frame(study_variance = if (single) sigma2 else if (identified) sigma2[1] else NA_real_,
    effect_variance = if (identified && !single) sigma2[2] else NA_real_,
    total_variance = sum(sigma2), Q = mod$QE, Q_p = mod$QEp,
    I2 = share(sum(sigma2)), I2_study = if (identified && !single) share(sigma2[1]) else NA_real_,
    I2_effect = if (identified && !single) share(sigma2[2]) else NA_real_,
    components = if (single) "Between studies only (one effect per study)" else if (identified) "Study and within-study effects" else if (!has_multi_study) "Split not identified: only one study" else if (!has_within) "Split not identified: one effect per study" else "Split not identified by this model")
}

# Study-level aggregation for study-level models and combined forest rows.
# "unweighted" (default): unweighted mean with correlated sampling variance
# (Borenstein et al., 2009), matching metafor::aggregate.escalc(..., struct = "CS", weighted = FALSE).
# "gls": inverse-covariance GLS average, matching
# metafor::aggregate.escalc(..., struct = "CS", weighted = TRUE). Assumes zero within-study
# true-effect heterogeneity; records negative-weight and out-of-range diagnostics as an attribute.
# "first": first selected effect from each study.
metaUI_aggregate <- function(df, correlation = .6, method = "unweighted", slim = FALSE) {
  if (!is.numeric(correlation) || length(correlation) != 1L || !is.finite(correlation) ||
      correlation < 0 || correlation >= 1) stop("Aggregation correlation must be in [0, 1).")
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !method %in% c("unweighted", "gls", "first"))
    stop("Unknown aggregation method. Use \"unweighted\", \"gls\", or \"first\".")
  if (!nrow(df)) return(df)
  groups <- split(seq_len(nrow(df)), as.character(df$metaUI__study_id))
  first_idx <- vapply(groups, `[[`, integer(1), 1L)
  if (isTRUE(slim)) {
    keep_cols <- intersect(c("metaUI__study_id", "metaUI__effect_id", "metaUI__effect_size",
      "metaUI__variance", "metaUI__se", "metaUI__es_z", "metaUI__es_type", "metaUI__display_scale",
      "metaUI__direction", "metaUI__pvalue", "metaUI__N", "metaUI__es_label",
      "metaUI__article_label"), names(df))
    out <- as.data.frame(df[first_idx, keep_cols, drop = FALSE], stringsAsFactors = FALSE)
    attr(out, "metaUI_source_data") <- NULL
  } else {
    out <- df[first_idx, , drop = FALSE]
  }
  rownames(out) <- NULL
  if (method == "first") return(out)
  yi_all <- df$metaUI__effect_size
  vi_all <- df$metaUI__variance
  n_grp <- length(groups)
  es <- numeric(n_grp)
  vr <- numeric(n_grp)
  if (method == "unweighted") {
    si_all <- sqrt(vi_all)
    for (g in seq_len(n_grp)) {
      idx <- groups[[g]]
      k <- length(idx)
      if (k == 1L) {
        es[g] <- yi_all[idx]
        vr[g] <- vi_all[idx]
      } else {
        # Exact identity for sum(tcrossprod(sqrt(vi)) * (rho + diag(1 - rho, k))) / k^2
        # Use double precision for k so large clusters (> 46,340 effects) never overflow integer.
        kd <- as.numeric(k)
        es[g] <- sum(yi_all[idx]) / kd
        vr[g] <- (correlation * (sum(si_all[idx])^2) + (1 - correlation) * sum(vi_all[idx])) / (kd * kd)
      }
    }
    out$metaUI__effect_size <- es
    out$metaUI__variance <- vr
    out$metaUI__se <- sqrt(vr)
    # Neither a p-value nor a total sample size can be inferred from effect aggregation.
    out$metaUI__pvalue <- NA_real_
    out$metaUI__N <- NA_real_
    return(out)
  }
  # method == "gls"
  study_names <- names(groups)
  infos <- vector("list", n_grp)
  for (g in seq_len(n_grp)) {
    idx <- groups[[g]]
    k <- length(idx)
    if (k == 1L) {
      es[g] <- yi_all[idx]
      vr[g] <- vi_all[idx]
    } else {
      vi <- vi_all[idx]
      yi <- yi_all[idx]
      covariance <- tcrossprod(sqrt(vi)) * (correlation + diag(1 - correlation, k))
      inverse <- chol2inv(chol(covariance))
      denom <- sum(inverse)
      vr[g] <- 1 / denom
      es[g] <- sum(inverse %*% yi) / denom
      weights <- rowSums(inverse) / denom
      infos[[g]] <- list(
        study = study_names[g],
        neg = any(weights < -1e-12),
        min_weight = min(weights),
        oor = es[g] < min(yi) - 1e-12 || es[g] > max(yi) + 1e-12
      )
    }
  }
  out$metaUI__effect_size <- es
  out$metaUI__variance <- vr
  out$metaUI__se <- sqrt(vr)
  out$metaUI__pvalue <- NA_real_
  out$metaUI__N <- NA_real_
  infos <- Filter(Negate(is.null), infos)
  neg_infos <- Filter(function(z) isTRUE(z$neg), infos)
  oor_infos <- Filter(function(z) isTRUE(z$oor), infos)
  attr(out, "metaUI_aggregation_diagnostics") <- list(
    method = "gls",
    correlation = correlation,
    multi_effect_studies = length(infos),
    n_negative_weights = length(neg_infos),
    negative_weight_studies = vapply(neg_infos, `[[`, character(1), "study"),
    n_out_of_range = length(oor_infos),
    out_of_range_studies = vapply(oor_infos, `[[`, character(1), "study"),
    min_weight = if (length(neg_infos)) min(vapply(neg_infos, `[[`, numeric(1), "min_weight")) else NA_real_
  )
  out
}

metaUI_gls_note <- function(diag) {
  if (is.null(diag) || !isTRUE(diag$n_negative_weights > 0L)) return("")
  min_w <- if (abs(diag$min_weight) < 0.01) format(signif(diag$min_weight, 2), scientific = FALSE, trim = TRUE)
    else formatC(diag$min_weight, format = "f", digits = 2)
  paste0("GLS aggregation gave negative weights in ",
    diag$n_negative_weights, " of ", diag$multi_effect_studies,
    if (diag$multi_effect_studies == 1L) " multi-effect study" else " multi-effect studies",
    if (isTRUE(diag$n_out_of_range > 0L)) paste0(" (", diag$n_out_of_range,
      if (diag$n_out_of_range == 1L) " combined estimate lies outside its study\u2019s observed effects)"
      else " combined estimates lie outside their studies\u2019 observed effects)") else "",
    " (minimum weight ", metaUI_minus(min_w), ").")
}

# Identify default estimators by their complete code, so renaming a model keeps its
# input checks and sign handling. Edited or unrecognised code returns `fallback`.
metaUI_model_role <- function(spec, fallback = spec$name) {
  normalise <- function(x) gsub("\\s+", "", x)
  defaults <- c("Random-Effects Multilevel Model" = metaUI_code_multilevel,
                "Robust Variance Estimation" = metaUI_code_rve, "Random-Effects Model" = metaUI_code_random,
                metaUI_default_code, metaUI_legacy_default_code)
  hit <- names(defaults)[normalise(defaults) == normalise(spec$code)]
  if (length(hit)) hit[1] else fallback
}

metaUI_model_reason <- function(spec, df) {
  if (!nrow(df)) return("No eligible rows")
  role <- metaUI_model_role(spec)
  if (any(!is.finite(df$metaUI__effect_size)) || any(!is.finite(df$metaUI__variance) | df$metaUI__variance <= 0))
    return("Invalid required effect/variance inputs")
  if (role %in% c("P-uniform star", "Hedges-Vevea Selection Model") &&
      !df$metaUI__direction[1] %in% c("positive", "negative"))
    return("Requires explicit positive or negative effect direction")
  if (role %in% c("P-Curve (first value)", "P-Curve (last value)")) {
    if (df$metaUI__es_type[1] != "SMD") return("P-curve effect estimation only supported for SMD")
    selection <- if (role == "P-Curve (last value)") "last" else "first"
    issue <- tryCatch({metaUI_pcurve_data(df, selection, require_N = TRUE); NULL}, error = function(e) conditionMessage(e))
    if (!is.null(issue)) return(issue)
  }
  if (role %in% c("Precision Effect Test", "Precision Effect Estimate using Standard Error")) {
    predictor <- if (role == "Precision Effect Test") sqrt(df$metaUI__variance) else df$metaUI__variance
    if (length(unique(predictor)) < 2 || nrow(df) <= 2) return("Regression requires variable precision and positive residual degrees of freedom")
  }
  NULL
}

# Shared data preparation for fitting a set of models (either all at once or incrementally).
# Study-level aggregations are computed lazily on first demand so unaggregated fits avoid
# unnecessary aggregation work.
metaUI_fit_prepare <- function(df, correlation = .6, aggregation = "unweighted", slim_agg = FALSE) {
  metaUI_validate_prepared(df)
  if (!nrow(df)) stop("No eligible rows remain after filtering.")
  cache <- new.env(parent = emptyenv())
  get_df_agg <- function() {
    if (!exists("df_agg", envir = cache, inherits = FALSE)) {
      cache$df_agg <- metaUI_aggregate(df, correlation, aggregation, slim = slim_agg)
    }
    cache$df_agg
  }
  get_bias_df <- function() {
    if (!exists("bias_df", envir = cache, inherits = FALSE)) {
      cache$bias_df <- metaUI_bias_data(df)
    }
    cache$bias_df
  }
  get_bias_agg <- function() {
    if (!exists("bias_agg", envir = cache, inherits = FALSE)) {
      # Bias analyses of correlations fitted on r use Fisher's z (metaUI_bias_data), averaged within studies after conversion.
      if (!identical(as.character(df$metaUI__es_type[1]), "COR")) {
        cache$bias_agg <- get_df_agg()
      } else {
        bdf <- get_bias_df()
        cache$bias_agg <- if (nrow(bdf)) metaUI_aggregate(bdf, correlation, aggregation, slim = slim_agg) else bdf
      }
    }
    cache$bias_agg
  }
  available_rows <- attr(df, "metaUI_runtime_rows")
  validation <- attr(df, "metaUI_validation")
  if (is.null(available_rows)) available_rows <- if (is.null(validation)) nrow(df) else validation$retained_rows
  preparation_excluded <- if (is.null(validation)) NA_integer_ else nrow(validation$exclusions)
  list(df = df, get_df_agg = get_df_agg, get_bias_df = get_bias_df, get_bias_agg = get_bias_agg,
    available_rows = available_rows, preparation_excluded = preparation_excluded)
}

# Fit a single model specification row against prepared context `ctx`.
metaUI_fit_one_model <- function(spec, ctx, correlation = .6, prediction_level = 95,
                                 parent_env = environment(metaUI_fit_models)) {
  df <- ctx$df
  available_rows <- ctx$available_rows
  preparation_excluded <- ctx$preparation_excluded
  bias <- metaUI_model_role(spec, NA_character_) %in% metaUI_bias_roles
  bias_df <- if (bias) (if (is.function(ctx$get_bias_df)) ctx$get_bias_df() else ctx$bias_df) else NULL
  x <- if (bias) {
    if (isTRUE(spec$aggregated)) {
      if (is.function(ctx$get_bias_agg)) ctx$get_bias_agg() else ctx$bias_agg
    } else bias_df
  } else if (isTRUE(spec$aggregated)) {
    if (is.function(ctx$get_df_agg)) ctx$get_df_agg() else ctx$df_agg
  } else df
  reason <- if (nrow(x)) metaUI_model_reason(spec, x) else "No eligible rows: correlations of -1 or 1 have no Fisher z"
  bayesian <- grepl("^metaUI_bayesian_fit\\(", spec$code)
  if (bayesian && nrow(x) < 2L) reason <- "Bayesian analysis requires at least two studies"
  warnings <- character()
  elapsed <- 0
  result <- c(es = NA_real_, LCL = NA_real_, UCL = NA_real_, k = NA_real_)
  status <- "unsupported"
  reflected <- FALSE
  prediction <- c(NA_real_, NA_real_)
  interval90 <- c(NA_real_, NA_real_)
  se <- NA_real_ # of the estimate, on the fitting scale, where the fit reports one
  tau <- NA_real_ # SD of true effects (all random-effect variances), intercept-only models
  role <- metaUI_model_role(spec, NA_character_)
  pet_p <- NA_real_
  trimfill_away <- NA
  trimfill_imputed <- NA_integer_
  fit_obj <- NULL
  comp_obj <- NULL
  loo_obj <- NULL
  if (is.null(reason)) {
    started <- proc.time()[["elapsed"]]
    reason <- tryCatch({
      env <- new.env(parent = parent_env)
      env$df <- x
      attr(env$df, "metaUI_correlation") <- correlation
      # Reflect the inputs only for explicitly directional, right-sided models.
      reflected <- metaUI_model_role(spec) %in% c("P-uniform star", "Hedges-Vevea Selection Model") && x$metaUI__direction[1] == "negative"
      if (reflected) env$df$metaUI__effect_size <- -env$df$metaUI__effect_size
      env$mod <- withCallingHandlers(eval(parse(text = spec$code), env), warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
      })
      candidate <- vapply(c("es", "LCL", "UCL", "k"), function(field) {
        value <- if (is.na(spec[[field]])) NA_real_ else as.numeric(eval(parse(text = spec[[field]]), env))
        if (length(value) != 1L) stop("Model extraction must return one value per field")
        value
      }, numeric(1))
      if (any(!is.finite(candidate[c("es", "k")])) || any(is.infinite(candidate[c("LCL", "UCL")]))) stop("Nonfinite estimate, interval, or count")
      for (field in c("LCL", "UCL")) if (is.na(candidate[field]) && !is.na(spec[[field]]) && spec[[field]] != "NA") stop("Missing model interval")
      result <- candidate
      if (reflected) result[c("es", "LCL", "UCL")] <- c(-result["es"], -result["UCL"], -result["LCL"])
      # The 90% interval serves only the equivalence assessment; without one, that model is not assessed there.
      fields90 <- intersect(c("LCL90", "UCL90"), names(spec))
      if (length(fields90) == 2L && !anyNA(unlist(spec[fields90]))) interval90 <- tryCatch({
        value <- suppressWarnings(vapply(fields90, function(field) as.numeric(eval(parse(text = spec[[field]]), env))[1], numeric(1)))
        if (any(!is.finite(value)) || value[1] > value[2]) c(NA_real_, NA_real_) else if (reflected) -rev(unname(value)) else unname(value)
      }, error = function(e) c(NA_real_, NA_real_))
      status <- "ok"
      # PET's test of its intercept decides the conditional PET-PEESE estimate (Stanley, 2017):
      # one-sided in the expected direction, two-sided without one.
      if (identical(role, "Precision Effect Test") && inherits(env$mod, "lm")) {
        t_value <- summary(env$mod)$coefficients[1, "t value"]
        pet_p <- switch(x$metaUI__direction[1], positive = stats::pt(t_value, env$mod$df.residual, lower.tail = FALSE),
          negative = stats::pt(t_value, env$mod$df.residual), 2 * stats::pt(-abs(t_value), env$mod$df.residual))
      }
      # Filling can move the estimate away from zero, when smaller studies show weaker effects.
      if (identical(role, "Trim-and-fill") && !is.null(env$mod$unfilled))
        trimfill_away <- env$mod$k0 > 0L && abs(as.numeric(env$mod$b)) > abs(env$mod$unfilled)
      if (identical(role, "Trim-and-fill") && is.numeric(env$mod$k0)) trimfill_imputed <- env$mod$k0
      # NaN standard errors mean the fit sits where its curvature is invalid (a variance at its
      # boundary, say): its estimate and interval are not trustworthy. Downloads keep them, marked.
      if (any(grepl("NaNs produced", warnings, fixed = TRUE))) {
        status <- "failed"
        stop("Unreliable fit: some standard errors could not be computed (NaNs produced). Do not interpret its estimate or interval.")
      }
      # Where true effects are expected to lie: the prediction interval of intercept-only metafor models.
      rma_like <- inherits(env$mod, c("rma", "metaUI_rma_uni", "metaUI_che"))
      if (rma_like && is.null(env$mod$formula.mods) && NCOL(env$mod$X) == 1L) {
        pred <- tryCatch(suppressWarnings(stats::predict(env$mod, level = prediction_level)), error = function(e) NULL)
        if (!is.null(pred$pi.lb) && all(is.finite(c(pred$pi.lb, pred$pi.ub)))) prediction <- if (reflected) -c(pred$pi.ub, pred$pi.lb) else c(pred$pi.lb, pred$pi.ub)
        tau <- sqrt(sum(if (!is.null(env$mod$sigma2)) env$mod$sigma2 else env$mod$tau2))
      }
      se <- tryCatch(as.numeric(if (rma_like) env$mod$se else if (inherits(env$mod, "robu")) env$mod$reg_table$SE else NA)[1], error = function(e) NA_real_)
      if (inherits(env$mod, "robu") && NROW(env$mod$reg_table) == 1L) tau <- tryCatch(sqrt(as.numeric(env$mod$mod_info$tau.sq)[1]), error = function(e) NA_real_)
      if (!spec$aggregated && !reflected && inherits(env$mod, "rma.mv") && identical(unname(env$mod$s.names), c("metaUI__study_id", "metaUI__study_id/metaUI__effect_id")))
        comp_obj <- list(sigma2 = env$mod$sigma2, QE = env$mod$QE, QEp = env$mod$QEp,
          typical = if (NROW(env$mod$V) == nrow(x)) metaUI_typical_variance(env$mod$V, x$metaUI__study_id))
      # The CHE fit carries its typical sampling variance (I^2), as it keeps no covariance matrix V.
      if (!spec$aggregated && !reflected && inherits(env$mod, "metaUI_che"))
        comp_obj <- list(sigma2 = env$mod$sigma2, QE = env$mod$QE, QEp = env$mod$QEp, typical = env$mod$typical)
      if (!spec$aggregated && identical(spec$code, metaUI_code_random) && inherits(env$mod, c("rma.uni", "metaUI_rma_uni")))
        comp_obj <- list(sigma2 = env$mod$tau2, QE = env$mod$QE, QEp = env$mod$QEp)
      # Keep the raw fit object only when needed downstream (Bayesian sensitivity, or unaggregated
      # summary models without extracted variance components). Dropping rma.mv once its components
      # and LOO blocks are extracted keeps Matrix/metafor objects out of caches and opening_results.rds.
      if (bayesian || (is.null(comp_obj) && !spec$aggregated && !reflected && spec$code %in% metaUI_summary_codes)) fit_obj <- env$mod
      if (!reflected && inherits(env$mod, c("rma.uni", "rma.mv", "metaUI_rma_uni", "metaUI_che"))) loo_obj <- tryCatch(metaUI_loo_blocks(env$mod, x, result[c("es", "LCL", "UCL")]),
        error = function(e) list(reason = conditionMessage(e)))
      ""
    }, error = function(e) { status <<- "failed"; conditionMessage(e) })
    elapsed <- proc.time()[["elapsed"]] - started
  }
  row <- data.frame(Model = spec$name, es = result["es"], LCL = result["LCL"], UCL = result["UCL"],
                    k = result["k"], status = status, reason = reason,
                    warnings = paste(unique(warnings), collapse = "; "),
                    filtered_rows = max(0L, available_rows - nrow(df)), preparation_excluded_rows = preparation_excluded,
                    input_rows = nrow(df), analysis_rows = nrow(x),
                    collapsed_rows = nrow(if (bias) bias_df else df) - nrow(x), bias_excluded_rows = if (bias) nrow(df) - nrow(bias_df) else 0L,
                    aggregated = spec$aggregated,
                    fit_seconds = elapsed, reflected = reflected, row.names = NULL)
  row$interval_type <- if (bayesian) "95% central credible interval (prior-dependent)" else
    if (!is.null(spec[["interval_type"]]) && !is.na(spec[["interval_type"]])) as.character(spec[["interval_type"]]) else
    if (is.na(metaUI_model_role(spec, NA_character_))) "Author-defined interval (type and coverage unknown)" else
    "Confidence interval (coverage model-dependent)"
  row$pet_intercept_p <- pet_p
  row$trimfill_away_from_zero <- trimfill_away
  row$trimfill_imputed <- trimfill_imputed
  row$k_unit <- metaUI_count_unit(row)
  row$role <- role
  row$PI_LCL <- prediction[1]; row$PI_UCL <- prediction[2]
  row$LCL90 <- interval90[1]; row$UCL90 <- interval90[2]
  row$fit_es <- row$es; row$fit_LCL <- row$LCL; row$fit_UCL <- row$UCL
  row$fit_se <- if (status == "ok") se else NA_real_
  row$fit_PI_LCL <- row$PI_LCL; row$fit_PI_UCL <- row$PI_UCL
  row$tau <- if (status == "ok") tau else NA_real_
  shown <- c("es", "LCL", "UCL", "PI_LCL", "PI_UCL", "LCL90", "UCL90")
  row[shown] <- lapply(row[shown], metaUI_show, x)
  list(row = row, fit = fit_obj, component = comp_obj, loo = loo_obj)
}

# Assemble per-model parts produced by metaUI_fit_one_model() into the metaUI_fit_models() structure.
metaUI_fit_assemble <- function(ctx, parts, models = NULL, agg = NULL) {
  table <- metaUI_bind_rows(lapply(parts, `[[`, "row"))
  if (!"role" %in% names(table) && !is.null(models) && nrow(models) == nrow(table)) {
    table$role <- vapply(seq_len(nrow(models)), function(i) metaUI_model_role(models[i, , drop = FALSE], NA_character_), character(1))
  }
  table$pet_peese_selected <- metaUI_pet_peese(table)
  table$role <- NULL
  df_agg <- if (!is.null(agg) && !is.null(agg$df_agg)) agg$df_agg else if (is.function(ctx$get_df_agg)) ctx$get_df_agg() else ctx$df_agg
  bias_agg <- if (!is.null(agg) && !is.null(agg$bias_agg)) agg$bias_agg else if (is.function(ctx$get_bias_agg)) ctx$get_bias_agg() else ctx$bias_agg
  list(
    df_agg = df_agg,
    bias_agg = bias_agg,
    table = table,
    fits = lapply(parts, `[[`, "fit"),
    components = lapply(parts, `[[`, "component"),
    loo = lapply(parts, `[[`, "loo"),
    # Each model's own row, before binding coerces column types across models (metaUI_fit_rows()).
    rows = lapply(parts, `[[`, "row"),
    fit_data = NULL,
    fit_data_hash = metaUI_df_hash(ctx$df)
  )
}

metaUI_fit_models <- function(df, models, correlation = .6, aggregation = "unweighted", prediction_level = 95, progress = NULL) {
  caller_env <- parent.env(environment())
  ctx <- metaUI_fit_prepare(df, correlation, aggregation, slim_agg = metaUI_models_builtin_only(models))
  parts <- lapply(seq_len(nrow(models)), function(i) {
    spec <- models[i, , drop = FALSE]
    if (is.function(progress)) progress(i, nrow(models), spec$name)
    metaUI_fit_one_model(spec, ctx, correlation, prediction_level, parent_env = caller_env)
  })
  metaUI_fit_assemble(ctx, parts, models)
}

# Background Summary worker helpers (used when fitting Summary in a clean Rscript subprocess on
# multi-core native R so long estimators like P-uniform* never block the Shiny worker; webR,
# single-core hosts, and shiny::testServer() fall back to in-process later::later() ticks).
metaUI_bg_order <- function(models, primary_model = NULL) {
  n <- nrow(models)
  if (n <= 1L) return(seq_len(n))
  roles <- vapply(seq_len(n), function(i) metaUI_model_role(models[i, , drop = FALSE], NA_character_), character(1))
  first <- unique(c(
    if (!is.null(primary_model)) which(models$name == primary_model),
    which(models$code %in% c(metaUI_code_multilevel, metaUI_code_random) & !models$aggregated)
  ))
  last <- setdiff(which(roles == "P-uniform star"), first)
  middle <- setdiff(seq_len(n), c(first, last))
  c(first, middle, last)
}

metaUI_bg_rscript <- function() {
  bin <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (file.exists(bin)) return(bin)
  found <- Sys.which("Rscript")
  if (nzchar(found)) unname(found) else ""
}

metaUI_bg_parse_expr <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) return(NULL)
  txt <- as.character(x[1])
  if (!nzchar(trimws(txt))) return(NULL)
  parsed <- tryCatch(parse(text = txt), error = function(e) NULL)
  if (is.null(parsed) || length(parsed) != 1L) return(list(invalid = TRUE))
  expr <- parsed[[1]]
  if (is.atomic(expr) && length(expr) == 1L && is.na(expr)) return(NULL)
  list(expr = expr)
}

metaUI_bg_builtin_indices <- function(models) {
  n <- nrow(models)
  if (!n) return(integer())
  rma_ex <- c(es = "mod$b", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k",
    LCL90 = "predict(mod, level = 90)$ci.lb", UCL90 = "predict(mod, level = 90)$ci.ub")
  robu_ex <- c(es = "as.numeric(mod$reg_table$b.r)", LCL = "mod$reg_table$CI.L",
    UCL = "mod$reg_table$CI.U", k = "sum(mod$k)",
    LCL90 = "mod$reg_table$b.r - qt(0.95, mod$reg_table$dfs) * mod$reg_table$SE",
    UCL90 = "mod$reg_table$b.r + qt(0.95, mod$reg_table$dfs) * mod$reg_table$SE")
  tf_ex <- rma_ex; tf_ex["k"] <- "mod$k - mod$k0"
  puni_ex <- c(es = "mod$est", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k",
    LCL90 = "metaUI_puni_star_interval(mod, df)[1]", UCL90 = "metaUI_puni_star_interval(mod, df)[2]")
  sel_ex <- c(es = "mod$est", LCL = "mod$ci.lb", UCL = "mod$ci.ub", k = "mod$k",
    LCL90 = "mod$est - qnorm(0.95) * mod$se", UCL90 = "mod$est + qnorm(0.95) * mod$se")
  # The extractions of the default rows before metaUI fitted the selection model itself (with weightr).
  sel_legacy_ex <- c(es = "as.numeric(mod$output_adj$par[2])", LCL = "mod$ci.lb_adj[2]",
    UCL = "mod$ci.ub_adj[2]", k = "mod$k",
    LCL90 = "mod$output_adj$par[2] - qnorm(0.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(0.975))",
    UCL90 = "mod$output_adj$par[2] + qnorm(0.95) * (mod$ci.ub_adj[2] - mod$ci.lb_adj[2]) / (2 * qnorm(0.975))")
  lm_ex <- c(es = "as.numeric(mod$coefficients[1])", LCL = "confint(mod)[1, 1]",
    UCL = "confint(mod)[1, 2]", k = "mod$df + 2",
    LCL90 = "confint(mod, level = 0.9)[1, 1]", UCL90 = "confint(mod, level = 0.9)[1, 2]")
  pcurve_ex <- c(es = "mod$dEstimate", LCL = NA_character_, UCL = NA_character_, k = "mod$kAnalyzed",
    LCL90 = NA_character_, UCL90 = NA_character_)
  expected_by_role <- list(
    "Random-Effects Multilevel Model" = rma_ex,
    "Random-Effects Model" = rma_ex,
    "Robust Variance Estimation" = robu_ex,
    "Trim-and-fill" = tf_ex,
    "P-uniform star" = puni_ex,
    "Hedges-Vevea Selection Model" = list(sel_ex, sel_legacy_ex),
    "Precision Effect Test" = lm_ex,
    "Precision Effect Estimate using Standard Error" = lm_ex,
    "P-Curve (first value)" = pcurve_ex,
    "P-Curve (last value)" = pcurve_ex
  )
  fields <- c("es", "LCL", "UCL", "k", "LCL90", "UCL90")
  keep <- vapply(seq_len(n), function(i) {
    spec <- models[i, , drop = FALSE]
    role <- metaUI_model_role(spec, NA_character_)
    if (is.na(role) || !role %in% names(expected_by_role)) return(FALSE)
    alternatives <- expected_by_role[[role]]
    if (!is.list(alternatives)) alternatives <- list(alternatives)
    any(vapply(alternatives, function(exp_ex) {
      for (f in fields) {
        actual <- if (f %in% names(spec)) metaUI_bg_parse_expr(spec[[f]][1]) else NULL
        expected <- metaUI_bg_parse_expr(exp_ex[[f]])
        if (f %in% c("LCL90", "UCL90") && is.null(actual)) next
        if (!identical(actual, expected)) return(FALSE)
      }
      TRUE
    }, logical(1)))
  }, logical(1))
  which(keep)
}

metaUI_bg_cgroup_limits <- function(cgroup_root = "/sys/fs/cgroup", proc_cgroup = "/proc/self/cgroup",
                                    proc_meminfo = "/proc/meminfo") {
  out <- list(cpus = Inf, memory_bytes = Inf)
  if (is.character(proc_meminfo) && length(proc_meminfo) && nzchar(proc_meminfo[1]) && file.exists(proc_meminfo[1])) {
    mi <- tryCatch(suppressWarnings(readLines(proc_meminfo[1], n = 20L, warn = FALSE)), error = function(e) character())
    mt <- grep("^MemTotal:[[:space:]]*[0-9]+[[:space:]]*kB[[:space:]]*$", mi, value = TRUE)
    if (length(mt)) {
      kb <- suppressWarnings(as.numeric(sub("^MemTotal:[[:space:]]*([0-9]+)[[:space:]]*kB[[:space:]]*$", "\\1", mt[1])))
      if (is.finite(kb) && kb > 0) out$memory_bytes <- min(out$memory_bytes, kb * 1024)
    }
  }
  if (!is.character(cgroup_root) || !length(cgroup_root) || !nzchar(cgroup_root[1]) || !dir.exists(cgroup_root[1])) {
    return(out)
  }
  root <- cgroup_root[1]
  read_first <- function(path) {
    if (!file.exists(path)) return(NULL)
    lines <- tryCatch(suppressWarnings(readLines(path, n = 1L, warn = FALSE)), error = function(e) character())
    if (length(lines)) trimws(lines[1]) else NULL
  }
  ancestors <- function(base, rel) {
    dirs <- base
    if (!is.null(rel) && nzchar(rel)) {
      parts <- strsplit(sub("^/+", "", rel), "/", fixed = TRUE)[[1]]
      parts <- parts[nzchar(parts) & parts != "." & parts != ".."]
      cur <- base
      for (p in parts) {
        cur <- file.path(cur, p)
        dirs <- c(dirs, cur)
      }
    }
    unique(dirs[dir.exists(dirs)])
  }
  parse_cpuset <- function(txt) {
    if (is.null(txt) || !nzchar(txt)) return(Inf)
    parts <- strsplit(txt, ",", fixed = TRUE)[[1]]
    total <- 0
    for (p in parts) {
      p <- trimws(p)
      if (!nzchar(p)) next
      if (grepl("^[0-9]+-[0-9]+$", p)) {
        b <- suppressWarnings(as.numeric(strsplit(p, "-", fixed = TRUE)[[1]]))
        if (length(b) == 2L && all(is.finite(b)) && b[2] >= b[1]) total <- total + (b[2] - b[1] + 1) else return(Inf)
      } else if (grepl("^[0-9]+$", p)) {
        total <- total + 1
      } else {
        return(Inf)
      }
    }
    if (total > 0) total else Inf
  }
  parse_mem <- function(txt) {
    if (is.null(txt) || !nzchar(txt) || identical(txt, "max")) return(Inf)
    val <- suppressWarnings(as.numeric(txt))
    # cgroup v1 reports unlimited memory with a near-LONG_MAX sentinel (~8 EiB).
    if (!is.finite(val) || val <= 0 || val >= 1e15) Inf else val
  }
  cpu_dirs <- unique(c(root, file.path(root, "cpu"), file.path(root, "cpu,cpuacct")))
  cpuset_dirs <- unique(c(root, file.path(root, "cpuset")))
  mem_dirs <- unique(c(root, file.path(root, "memory")))
  if (is.character(proc_cgroup) && length(proc_cgroup) && nzchar(proc_cgroup[1]) && file.exists(proc_cgroup[1])) {
    lines <- tryCatch(suppressWarnings(readLines(proc_cgroup[1], warn = FALSE)), error = function(e) character())
    for (ln in lines) {
      ln <- trimws(ln)
      fields <- strsplit(ln, ":", fixed = TRUE)[[1]]
      if (length(fields) < 3L) next
      ctrls <- fields[2]
      rel <- paste(fields[-(1:2)], collapse = ":")
      if (!nzchar(ctrls)) {
        v2 <- ancestors(root, rel)
        cpu_dirs <- c(cpu_dirs, v2)
        cpuset_dirs <- c(cpuset_dirs, v2)
        mem_dirs <- c(mem_dirs, v2)
      } else {
        ctrl_names <- strsplit(ctrls, ",", fixed = TRUE)[[1]]
        if ("cpu" %in% ctrl_names) {
          for (b in unique(c(file.path(root, ctrls), file.path(root, "cpu"), file.path(root, "cpu,cpuacct")))) {
            if (dir.exists(b)) cpu_dirs <- c(cpu_dirs, ancestors(b, rel))
          }
        }
        if ("cpuset" %in% ctrl_names) {
          for (b in unique(c(file.path(root, ctrls), file.path(root, "cpuset")))) {
            if (dir.exists(b)) cpuset_dirs <- c(cpuset_dirs, ancestors(b, rel))
          }
        }
        if ("memory" %in% ctrl_names) {
          for (b in unique(c(file.path(root, ctrls), file.path(root, "memory")))) {
            if (dir.exists(b)) mem_dirs <- c(mem_dirs, ancestors(b, rel))
          }
        }
      }
    }
  }
  cpu_dirs <- unique(cpu_dirs[dir.exists(cpu_dirs)])
  cpuset_dirs <- unique(cpuset_dirs[dir.exists(cpuset_dirs)])
  mem_dirs <- unique(mem_dirs[dir.exists(mem_dirs)])
  for (d in cpu_dirs) {
    v2_max <- read_first(file.path(d, "cpu.max"))
    if (!is.null(v2_max)) {
      parts <- strsplit(v2_max, "[[:space:]]+")[[1]]
      if (length(parts) >= 2L && !identical(parts[1], "max")) {
        q <- suppressWarnings(as.numeric(parts[1]))
        p <- suppressWarnings(as.numeric(parts[2]))
        if (is.finite(q) && is.finite(p) && q > 0 && p > 0) out$cpus <- min(out$cpus, q / p)
      }
    }
    q1 <- read_first(file.path(d, "cpu.cfs_quota_us"))
    p1 <- read_first(file.path(d, "cpu.cfs_period_us"))
    if (!is.null(q1) && !is.null(p1)) {
      q <- suppressWarnings(as.numeric(q1))
      p <- suppressWarnings(as.numeric(p1))
      if (is.finite(q) && is.finite(p) && q > 0 && p > 0) out$cpus <- min(out$cpus, q / p)
    }
  }
  for (d in cpuset_dirs) {
    cs <- read_first(file.path(d, "cpuset.cpus.effective"))
    if (is.null(cs) || !nzchar(cs)) cs <- read_first(file.path(d, "cpuset.cpus"))
    if (!is.null(cs) && nzchar(cs)) out$cpus <- min(out$cpus, parse_cpuset(cs))
  }
  for (d in mem_dirs) {
    for (fn in c("memory.max", "memory.limit_in_bytes")) {
      m <- read_first(file.path(d, fn))
      if (!is.null(m)) out$memory_bytes <- min(out$memory_bytes, parse_mem(m))
    }
  }
  out
}

metaUI_bg_worker_supported <- function(session = NULL, app_dir = ".",
                                       cgroup_root = "/sys/fs/cgroup",
                                       proc_cgroup = "/proc/self/cgroup",
                                       proc_meminfo = "/proc/meminfo") {
  if (grepl("emscripten", R.version$os)) return(FALSE)
  if (!is.null(session) && inherits(session, "MockShinySession")) return(FALSE)
  if (!nzchar(metaUI_bg_rscript())) return(FALSE)
  required <- c("helpers.R", "analysis.R")
  if (!all(file.exists(file.path(app_dir, required)))) return(FALSE)
  opt <- getOption("metaUI.background_worker", NULL)
  if (isFALSE(opt)) return(FALSE)
  if (isTRUE(opt)) return(TRUE)
  cores <- tryCatch(parallel::detectCores(logical = TRUE), error = function(e) 1L)
  if (!is.numeric(cores) || length(cores) != 1L || is.na(cores) || cores < 2L) return(FALSE)
  limits <- metaUI_bg_cgroup_limits(cgroup_root = cgroup_root, proc_cgroup = proc_cgroup, proc_meminfo = proc_meminfo)
  eff_cpus <- min(as.numeric(cores), limits$cpus)
  if (!is.finite(eff_cpus) || eff_cpus < 2 - 1e-9) return(FALSE)
  if (limits$memory_bytes < 1.8e9) return(FALSE)
  TRUE
}

metaUI_bg_spawn <- function(df, models, correlation = .6, aggregation = "unweighted",
                            prediction_level = 95, order_idx = seq_len(nrow(models)),
                            done_idx = integer(), app_dir = ".") {
  rscript <- metaUI_bg_rscript()
  if (!nzchar(rscript)) stop("Rscript executable not found.")
  job_dir <- tempfile("metaui-bg-")
  dir.create(job_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(
    app_dir = normalizePath(app_dir, mustWork = TRUE),
    lib_paths = .libPaths(),
    df = df,
    models = models,
    correlation = correlation,
    aggregation = aggregation,
    prediction_level = prediction_level,
    order_idx = as.integer(order_idx),
    done_idx = as.integer(done_idx)
  ), file.path(job_dir, "job.rds"))
  worker_code <- c(
    'run_worker <- function() {',
    '  args <- commandArgs(trailingOnly = TRUE)',
    '  job_dir <- args[1]',
    '  cancel_path <- file.path(job_dir, "cancel")',
    '  atomic_write_lines <- function(txt, path) {',
    '    tmp <- paste0(path, ".tmp")',
    '    writeLines(txt, tmp)',
    '    file.rename(tmp, path)',
    '  }',
    '  atomic_save_rds <- function(obj, path) {',
    '    tmp <- paste0(path, ".tmp")',
    '    saveRDS(obj, tmp)',
    '    file.rename(tmp, path)',
    '  }',
    '  on.exit(try(atomic_write_lines("1", file.path(job_dir, "exited.txt")), silent = TRUE), add = TRUE)',
    '  atomic_write_lines(as.character(Sys.getpid()), file.path(job_dir, "pid.txt"))',
    '  if (file.exists(cancel_path)) return(invisible(NULL))',
    '  tryCatch({',
    '    job <- readRDS(file.path(job_dir, "job.rds"))',
    '    if (length(job$lib_paths)) .libPaths(job$lib_paths)',
    '    setwd(job$app_dir)',
    '    blas_control <- "RhpcBLASctl"',
    '    if (!grepl("emscripten", R.version$os) && requireNamespace(blas_control, quietly = TRUE)) {',
    '      try(getExportedValue(blas_control, "blas_set_num_threads")(1L), silent = TRUE)',
    '    }',
    '    suppressPackageStartupMessages(library(shiny))',
    '    work_env <- new.env(parent = globalenv())',
    '    for (fn in c("helpers.R", "analysis.R", "bayesian.R", "dmetar_contributions.R")) {',
    '      if (file.exists(fn)) source(fn, local = work_env)',
    '    }',
    '    todo <- setdiff(job$order_idx, job$done_idx)',
    '    slim_worker <- !length(todo) || isTRUE(work_env$metaUI_models_builtin_only(job$models[todo, , drop = FALSE]))',
    '    if (!slim_worker) { dplyr_pkg <- "dplyr"; suppressPackageStartupMessages(library(dplyr_pkg, character.only = TRUE)) }',
    '    if (file.exists(cancel_path)) return(invisible(NULL))',
    '    ctx <- work_env$metaUI_fit_prepare(job$df, job$correlation, job$aggregation, slim_agg = slim_worker)',
    '    for (i in todo) {',
    '      if (file.exists(cancel_path)) return(invisible(NULL))',
    '      t0 <- proc.time()[["elapsed"]]',
    '      part <- work_env$metaUI_fit_one_model(job$models[i, , drop = FALSE], ctx, job$correlation, job$prediction_level, parent_env = work_env)',
    '      dt <- proc.time()[["elapsed"]] - t0',
    '      if (file.exists(cancel_path)) return(invisible(NULL))',
    '      atomic_save_rds(list(part = part, seconds = dt), file.path(job_dir, sprintf("part_%d.rds", i)))',
    '    }',
    '    if (file.exists(cancel_path)) return(invisible(NULL))',
    '    atomic_save_rds(list(df_agg = ctx$get_df_agg(), bias_agg = ctx$get_bias_agg()), file.path(job_dir, "agg.rds"))',
    '    atomic_write_lines("1", file.path(job_dir, "done.txt"))',
    '  }, error = function(e) {',
    '    try(atomic_save_rds(conditionMessage(e), file.path(job_dir, "error.rds")), silent = TRUE)',
    '  })',
    '  invisible(NULL)',
    '}',
    'run_worker()'
  )
  worker_script <- file.path(job_dir, "worker.R")
  writeLines(worker_code, worker_script)
  system2(rscript, c("--vanilla", worker_script, job_dir), wait = FALSE, stdout = FALSE, stderr = FALSE)
  list(dir = job_dir, started = proc.time()[["elapsed"]], pid = NULL)
}

metaUI_bg_read_pid <- function(proc) {
  if (!is.null(proc$pid)) return(proc$pid)
  pf <- file.path(proc$dir, "pid.txt")
  if (!file.exists(pf)) return(NULL)
  val <- suppressWarnings(as.integer(readLines(pf, n = 1L, warn = FALSE)))
  if (length(val) == 1L && is.finite(val) && val > 0L) val else NULL
}

metaUI_bg_pid_matches <- function(pid, job_dir) {
  if (is.null(pid) || !is.finite(pid) || pid <= 0L) return(FALSE)
  tag <- basename(job_dir)
  if (.Platform$OS.type == "unix") {
    if (dir.exists("/proc")) {
      cmd_file <- file.path("/proc", pid, "cmdline")
      if (!file.exists(cmd_file)) return(FALSE)
      raw_bytes <- tryCatch(readBin(cmd_file, what = "raw", n = 4096L), error = function(e) raw())
      if (!length(raw_bytes)) return(FALSE)
      raw_bytes[raw_bytes == as.raw(0L)] <- charToRaw(" ")
      cmd <- tryCatch(rawToChar(raw_bytes), error = function(e) "")
      return(grepl(tag, cmd, fixed = TRUE))
    }
    cmd <- tryCatch(suppressWarnings(system2("ps", c("-p", as.character(pid), "-o", "command="), stdout = TRUE, stderr = FALSE)),
      error = function(e) character())
    return(length(cmd) > 0L && any(grepl(tag, cmd, fixed = TRUE)))
  }
  !file.exists(file.path(job_dir, "exited.txt"))
}

metaUI_bg_alive <- function(proc) {
  if (is.null(proc) || is.null(proc$dir) || !dir.exists(proc$dir)) return(FALSE)
  if (file.exists(file.path(proc$dir, "exited.txt"))) return(FALSE)
  pid <- metaUI_bg_read_pid(proc)
  if (is.null(pid)) return((proc.time()[["elapsed"]] - proc$started) < 20)
  if (.Platform$OS.type == "unix") {
    if (dir.exists("/proc")) {
      st_file <- file.path("/proc", pid, "status")
      if (!file.exists(st_file)) return(FALSE)
      st <- tryCatch(readLines(st_file, warn = FALSE), error = function(e) character())
      if (any(grepl("^State:\\s*Z", st))) return(FALSE)
      return(metaUI_bg_pid_matches(pid, proc$dir))
    }
    if (!identical(suppressWarnings(system2("kill", c("-0", as.character(pid)), stdout = FALSE, stderr = FALSE)), 0L)) return(FALSE)
    return(metaUI_bg_pid_matches(pid, proc$dir))
  }
  TRUE
}

metaUI_bg_harvest <- function(proc, n_models, parts) {
  out_parts <- parts
  new_idx <- integer()
  added_seconds <- 0
  pid <- metaUI_bg_read_pid(proc)
  for (i in seq_len(n_models)) {
    if (!is.null(out_parts[[i]])) next
    pf <- file.path(proc$dir, sprintf("part_%d.rds", i))
    if (file.exists(pf)) {
      item <- tryCatch(readRDS(pf), error = function(e) NULL)
      if (!is.null(item) && !is.null(item$part)) {
        out_parts[[i]] <- item$part
        new_idx <- c(new_idx, i)
        if (is.numeric(item$seconds) && length(item$seconds) == 1L && is.finite(item$seconds)) {
          added_seconds <- added_seconds + item$seconds
        }
      }
    }
  }
  agg_path <- file.path(proc$dir, "agg.rds")
  agg <- if (file.exists(agg_path)) tryCatch(readRDS(agg_path), error = function(e) NULL) else NULL
  err_path <- file.path(proc$dir, "error.rds")
  err <- if (file.exists(err_path)) tryCatch(readRDS(err_path), error = function(e) "Background worker failed") else NULL
  list(
    parts = out_parts,
    new_idx = new_idx,
    added_seconds = added_seconds,
    agg = agg,
    done = file.exists(file.path(proc$dir, "done.txt")),
    error = err,
    exited = file.exists(file.path(proc$dir, "exited.txt")),
    pid = pid
  )
}

metaUI_bg_stop <- function(proc, remove_dir = FALSE) {
  if (is.null(proc) || is.null(proc$dir)) return(invisible(NULL))
  if (dir.exists(proc$dir)) {
    try(writeLines("1", file.path(proc$dir, "cancel")), silent = TRUE)
    if (!file.exists(file.path(proc$dir, "exited.txt"))) {
      pid <- metaUI_bg_read_pid(proc)
      if (!is.null(pid) && metaUI_bg_pid_matches(pid, proc$dir)) {
        try(tools::pskill(pid), silent = TRUE)
      }
    }
    if (isTRUE(remove_dir)) try(unlink(proc$dir, recursive = TRUE, force = TRUE), silent = TRUE)
  }
  invisible(NULL)
}

# The conditional PET-PEESE estimate (Stanley & Doucouliagos, 2014): PEESE when PET's intercept
# differs from zero at the 10% level (Stanley, 2017), PET otherwise. Marked only when both rows
# are estimated, and only for one PET and one PEESE row.
metaUI_pet_peese <- function(table) {
  selected <- rep(FALSE, nrow(table))
  ok <- table$status == "ok"
  pet <- which(ok & table$role %in% "Precision Effect Test")
  peese <- which(ok & table$role %in% "Precision Effect Estimate using Standard Error")
  if (length(pet) != 1L || length(peese) != 1L || !is.finite(table$pet_intercept_p[pet])) return(selected)
  selected[if (table$pet_intercept_p[pet] < .10) peese else pet] <- TRUE
  selected
}

metaUI_validate_prepared <- function(df) {
  required <- c("metaUI__study_id", "metaUI__effect_id", "metaUI__effect_size", "metaUI__variance",
                "metaUI__se", "metaUI__es_z", "metaUI__es_type", "metaUI__display_scale", "metaUI__direction")
  if (!all(required %in% names(df))) stop("Prepared data columns are missing; run prepare_data() first.")
  if (!nrow(df)) return(invisible(TRUE))
  for (field in c("metaUI__effect_size", "metaUI__variance", "metaUI__se"))
    if (!is.numeric(df[[field]]) || any(!is.finite(df[[field]]))) stop("Invalid prepared numeric inputs: ", field)
  if (any(df$metaUI__variance <= 0 | df$metaUI__se <= 0) ||
      any(abs(df$metaUI__se^2 - df$metaUI__variance) > 1e-6 * pmax(abs(df$metaUI__variance), df$metaUI__se^2))) stop("Prepared SE/variance contract failed.")
  if (anyNA(df$metaUI__study_id) || anyNA(df$metaUI__effect_id) ||
      any(trimws(as.character(df$metaUI__study_id)) == "") || any(trimws(as.character(df$metaUI__effect_id)) == "") ||
      anyDuplicated(df[c("metaUI__study_id", "metaUI__effect_id")])) stop("Prepared IDs must be nonmissing and unique within study.")
  for (field in c("metaUI__es_type", "metaUI__display_scale", "metaUI__direction"))
    if (anyNA(df[[field]]) || length(unique(df[[field]])) != 1L) stop("Mixed or missing prepared scale/direction metadata.")
  metric <- df$metaUI__es_type[1]
  display <- c(SMD = "SMD", ZCOR = "r", COR = "r", OR = "OR", RR = "RR")
  if (!metric %in% names(display) || df$metaUI__display_scale[1] != display[[metric]]) stop("Prepared scale contract failed.")
  if (!df$metaUI__direction[1] %in% c("unspecified", "positive", "negative")) stop("Invalid prepared direction.")
  invisible(TRUE)
}

# What a visitor may change in the workbook's dataset sheet. "Edit": read on upload. "Derived":
# recomputed from the edited columns on upload, so edits to them are ignored. "Fixed": the same in
# every row. "Other": carried with the data; the default models do not use them.
metaUI_upload_roles <- function(built) {
  specs <- metaUI_computation_specs(built)
  input_scale <- attr(built, "metaUI_validation")$input_scale
  if (is.null(input_scale)) input_scale <- built$metaUI__es_type[1]
  scales <- c(SMD = "standardized mean difference", COR = "correlation r", ZCOR = "Fisher z", OR = "log odds ratio", RR = "log risk ratio")
  scale <- scales[[input_scale]]
  fitting <- scales[[built$metaUI__es_type[1]]]
  # Effects computed from 2x2 counts are recomputed from the counts, which are the columns to edit.
  counts <- metaUI_count_columns(built)
  count_notes <- c(ai = "Events in the first group.", bi = "Non-events in the first group.", n1i = "Total in the first group.",
    ci = "Events in the second group.", di = "Non-events in the second group.", n2i = "Total in the second group.")
  count_notes <- stats::setNames(paste(count_notes[names(counts)], "A count."), counts)
  edit <- c(metaUI__study_id = "Study name or ID. Rows with the same value form one study.",
    metaUI__effect_id = "Effect ID, unique within its study. Leave it empty in a new row to number the row automatically.",
    metaUI__es_label = "Label of the effect, shown in the forest plot. Optional.",
    metaUI__input_effect = paste0("Effect size as supplied (", scale, ")."),
    metaUI__input_variance = paste0("Sampling variance of that effect size, on the same scale: the square of its standard error."),
    metaUI__pvalue = "p-value. Optional.",
    metaUI__N = "Sample size. Optional.",
    metaUI__url = "Web address or DOI of the source. Optional.",
    metaUI__article_label = "Source (article) of the study. Optional.")
  filters <- grep("^metaUI__filter_", names(built), value = TRUE)
  filter_notes <- vapply(filters, function(col) paste0("Filter and moderator \"", sub("^metaUI__filter_", "", col), "\": ",
    if (is.numeric(built[[col]])) "a number, or empty if unknown." else "a category. A new category is added to the filter."), character(1))
  alt_edit <- unlist(lapply(specs, function(x) stats::setNames(paste0(x$name, ": effect size and its sampling variance as supplied (", c("effect", "variance"), ")."), c(x$input_effect, x$input_variance))))
  derived <- c(metaUI__effect_size = paste0("Effect size on the scale the models use (", fitting, "), from metaUI__input_effect."),
    metaUI__variance = "Sampling variance on that scale, from metaUI__input_variance.",
    metaUI__se = "Standard error: the square root of metaUI__variance.",
    metaUI__es_z = "z-score of the effect against the authors' data, used by the z-score filter.")
  alt_derived <- unlist(lapply(specs, function(x) stats::setNames(paste0(x$name, ": ", c("effect size", "variance"), " on the scale the models use."), c(x$fit_effect, x$fit_variance))))
  fixed <- c(metaUI__es_type = "Effect-size scale the models use.", metaUI__display_scale = "Scale results are shown on.",
    metaUI__direction = "Direction of the effect the authors expected.")
  if (length(counts)) {
    derived <- c(stats::setNames(c(paste0("Effect size (", scale, ") computed from the counts by metafor::escalc, adding 0.5 to every cell of a table with a zero cell."),
      "Its sampling variance, computed from the counts."), c("metaUI__input_effect", "metaUI__input_variance")), derived)
    edit <- edit[!names(edit) %in% c("metaUI__input_effect", "metaUI__input_variance")]
    if (metaUI_count_N(built)) {
      derived <- c(metaUI__N = "Sample size: the total of the four counts.", derived)
      edit <- edit[names(edit) != "metaUI__N"]
    }
  }
  notes <- c(edit[names(edit) %in% names(built)], count_notes, filter_notes, alt_edit)
  roles <- data.frame(column = c(names(notes), names(derived), names(alt_derived), names(fixed)),
    role = c(rep("Edit", length(notes)), rep("Derived", length(derived) + length(alt_derived)), rep("Fixed", length(fixed))),
    notes = unname(c(notes, derived, alt_derived, fixed)), stringsAsFactors = FALSE)
  roles <- roles[roles$column %in% names(built), , drop = FALSE]
  other <- setdiff(names(built), roles$column)
  rbind(roles, data.frame(column = other, role = rep("Other", length(other)),
    notes = rep("Kept with the data. The app's default models do not use it; the authors' own models may.", length(other)), stringsAsFactors = FALSE))
}

# Log odds or risk ratios from 2x2 counts with metafor::escalc and its defaults (add = 1/2, to = "only0",
# drop00 = FALSE). `invalid` marks rows with missing, negative, fractional or impossible counts (more events than total,
# or a group with no participants);
# `double_zero` marks tables with no events, or only events, in both groups (escalc's drop00 rule).
# counts: named vector of column names in data, or named list of the count vectors themselves.
metaUI_count_effects <- function(data, counts, measure) {
  x <- lapply(counts, function(col) if (is.character(col)) as.numeric(data[[col]]) else as.numeric(col))
  cells <- list(ai = x$ai, bi = if (is.null(x$bi)) x$n1i - x$ai else x$bi, ci = x$ci, di = if (is.null(x$di)) x$n2i - x$ci else x$di)
  invalid <- !Reduce(`&`, lapply(cells, function(v) is.finite(v) & v >= 0 & v == round(v)))
  # A group with no participants gives no comparison; escalc's continuity correction would invent one.
  invalid <- invalid | (!invalid & (cells$ai + cells$bi == 0 | cells$ci + cells$di == 0))
  cells <- lapply(cells, function(v) { v[invalid] <- NA_real_; v })
  out <- suppressWarnings(metaUI_pkg("metafor", "escalc")(measure, ai = cells$ai, bi = cells$bi, ci = cells$ci, di = cells$di))
  list(yi = as.numeric(out$yi), vi = as.numeric(out$vi), invalid = invalid, total = Reduce(`+`, cells),
    double_zero = !invalid & ((cells$ai == 0 & cells$ci == 0) | (cells$bi == 0 & cells$di == 0)))
}

# Columns of 2x2 counts behind the effects, named by their metafor::escalc argument (ai, n1i, ...).
metaUI_count_columns <- function(built) {
  counts <- attr(built, "metaUI_validation")$mapping$counts
  if (is.null(counts)) return(character())
  stats::setNames(paste0("metaUI__", names(counts)), names(counts))
}

# Whether N was the total of the counts (no sample size given), and so is recomputed with them.
metaUI_count_N <- function(built) {
  mapping <- attr(built, "metaUI_validation")$mapping
  length(metaUI_count_columns(built)) > 0L && is.null(mapping$N)
}

# Methods sentence on tables with no events in either group, or with events in everyone in both groups
# (escalc's drop00 rule), for apps built from counts.
metaUI_double_zero_text <- function(built) {
  counts <- metaUI_count_columns(built)
  if (!length(counts)) return("")
  validation <- attr(built, "metaUI_validation")
  what <- "Double-zero and all-event 2\u00d72 tables"
  if (identical(validation$mapping$double_zero, "exclude")) {
    n <- sum(grepl("double_zero", validation$exclusions$reason, fixed = TRUE))
    return(paste0(what, " were excluded (", if (n) n else "none", " in these data; Cochrane Handbook). "))
  }
  n <- sum(metaUI_count_effects(built, lapply(counts, function(col) built[[col]]), built$metaUI__es_type[1])$double_zero)
  paste0(what, " were retained (", if (n) n else "none", " in these data; metafor default with +0.5 continuity correction). ",
    if (n) paste0("With 0.5 added to each cell, a double-zero table gives a ratio driven mainly by group sizes with a wide interval",
      if (built$metaUI__es_type[1] == "RR") "; an all-event table gives a risk ratio near 1 that can have a narrow interval" else "", ". ") else "")
}

# The dataset as an app holds it. `full` keeps every column of the authors' data, for the workbook,
# the selected-data downloads, uploads and code export. With slim = TRUE (apps whose models are all
# metaUI's own), `data`, which the app filters and fits, keeps only the mapped (metaUI__) columns, as a
# plain data frame with the same attributes; apps with the authors' own models analyse every column,
# since their code may read any of them. Both are marked as the published data (metaUI_is_builtin),
# which uploads never are.
# Exact signed 64-bit integer (bit64::integer64) to decimal character conversion in pure R so slim
# apps never depend on bit64 being loaded and never corrupt integer64 values into subnormal doubles.
metaUI_int64_to_char <- function(x) {
  n <- length(x)
  if (!n) return(character())
  raws <- matrix(as.integer(writeBin(unclass(x), raw(), size = 8L, endian = .Platform$endian)), nrow = 8L)
  if (.Platform$endian == "big") raws <- raws[8:1, , drop = FALSE]
  vapply(seq_len(n), function(j) {
    b <- raws[, j]
    if (b[8L] == 128L && all(b[1:7] == 0L)) return(NA_character_)
    neg <- b[8L] >= 128L
    if (neg) {
      b <- 255L - b; carry <- 1L
      for (k in 1:8) { s <- b[k] + carry; b[k] <- s %% 256L; carry <- s %/% 256L }
    }
    rem_digits <- character()
    while (any(b > 0L)) {
      rem <- 0
      for (k in 8:1) { cur <- rem * 256 + b[k]; b[k] <- floor(cur / 1e9); rem <- cur - b[k] * 1e9 }
      rem_digits <- c(sprintf("%09.0f", rem), rem_digits)
    }
    s <- if (!length(rem_digits)) "0" else sub("^0+(?=.)", "", paste(rem_digits, collapse = ""), perl = TRUE)
    if (neg) paste0("-", s) else s
  }, character(1))
}

metaUI_app_data <- function(full, slim = TRUE) {
  attr(full, "metaUI_is_builtin") <- TRUE
  if (!isTRUE(slim)) return(list(full = full, data = full))
  # Without the tibble package loaded, a tibble would behave as a data frame anyway; make that explicit.
  # Convert bit64::integer64 columns in pure R before subsetting so base `[.data.frame` never strips
  # the class into subnormal doubles when bit64 is unloaded.
  class(full) <- "data.frame"
  num_cols <- c("metaUI__effect_size", "metaUI__se", "metaUI__variance", "metaUI__pvalue",
    "metaUI__N", "metaUI__input_effect", "metaUI__input_variance", "metaUI__es_z",
    "metaUI__ai", "metaUI__bi", "metaUI__n1i", "metaUI__ci", "metaUI__di", "metaUI__n2i")
  for (j in which(vapply(full, inherits, logical(1), "integer64"))) {
    s <- metaUI_int64_to_char(full[[j]])
    nm <- names(full)[j]
    if (nm %in% num_cols) {
      full[[j]] <- as.numeric(s)
    } else if (startsWith(nm, "metaUI__filter_")) {
      num <- suppressWarnings(as.numeric(s))
      exact <- all(is.na(s) | (is.finite(num) & abs(num) <= 9007199254740992 & sprintf("%.0f", num) == s))
      full[[j]] <- if (exact) num else s
    } else {
      full[[j]] <- s
    }
  }
  data <- full[grepl("^metaUI__", names(full))]
  extra <- setdiff(names(attributes(full)), c("names", "row.names", "class"))
  attributes(data)[extra] <- attributes(full)[extra]
  list(full = full, data = data)
}

# Selected rows (`df`) with every column of the authors' data, in the order of `full`: the rows are
# matched by original row index when carried by `df_reactive` (or exact study and effect ID otherwise),
# and the analysed (metaUI__) columns are those of `df`, which may hold another effect-size computation.
# Returns `df` unchanged when it already has every column.
metaUI_restore_columns <- function(df, full) {
  missing <- setdiff(names(full), names(df))
  if (!length(missing)) return(df)
  src_rows <- attr(df, "metaUI_source_rows")
  if (!nrow(df)) {
    rows <- integer()
  } else if (is.integer(src_rows) && length(src_rows) == nrow(df) && !anyNA(src_rows) && all(src_rows >= 1L & src_rows <= nrow(full))) {
    rows <- src_rows
  } else {
    key_part <- function(v) {
      if (inherits(v, "POSIXt")) {
        out <- sprintf("t:%a", as.double(as.POSIXct(v)))
        out[is.na(v)] <- "t:NA"
        out
      } else if (inherits(v, "integer64")) {
        s <- metaUI_int64_to_char(v)
        out <- paste0("i64:", s)
        out[is.na(s)] <- "i64:NA"
        out
      } else if (is.numeric(v)) {
        out <- sprintf("n:%a", as.double(v))
        out[is.na(v)] <- "n:NA"
        out
      } else {
        s <- as.character(v)
        out <- paste0("c:", nchar(s, type = "bytes"), ":", s)
        out[is.na(s)] <- "c:NA"
        out
      }
    }
    id <- function(x) paste0(key_part(x$metaUI__study_id), "|", key_part(x$metaUI__effect_id))
    rows <- match(id(df), id(full))
    if (anyNA(rows)) stop("Selected rows are missing from the dataset.", call. = FALSE)
  }
  out <- full[rows, , drop = FALSE]
  for (col in names(df)) out[[col]] <- df[[col]]
  out <- out[c(names(full), setdiff(names(df), names(full)))]
  extra <- setdiff(names(attributes(df)), c("names", "row.names", "class", "metaUI_source_rows"))
  attributes(out)[extra] <- attributes(df)[extra]
  out
}

# The dataset sheet in the order of the roles above, so that the columns to edit come first.
metaUI_workbook_dataset <- function(data, built) {
  order <- intersect(metaUI_upload_roles(built)$column, names(data))
  data[c(order, setdiff(names(data), order))]
}

# Only the selected rows, with readable, scale-explicit column names for visitors who want a clean
# data table rather than the full round-trip workbook.
metaUI_selected_data <- function(df, source = df, built = source) {
  if (is.null(source)) source <- df
  if (is.null(built)) built <- source
  has_values <- function(col) col %in% names(df) && (any(!is.na(df[[col]])) || (col %in% names(source) && any(!is.na(source[[col]]))))
  flatten_col <- function(v) {
    if (inherits(v, "integer64")) return(metaUI_int64_to_char(v))
    if (is.matrix(v) || is.data.frame(v)) {
      m <- as.matrix(v)
      if (!nrow(m)) return(character())
      return(apply(m, 1L, function(r) paste(as.character(r), collapse = "; ")))
    }
    if (is.list(v)) {
      if (!length(v)) return(character())
      return(vapply(v, function(el) if (is.null(el) || !length(el)) NA_character_ else paste(as.character(el), collapse = "; "), character(1)))
    }
    v
  }
  id_col <- function(v) if (inherits(v, "integer64")) metaUI_int64_to_char(v) else v
  cols <- list(study = id_col(df$metaUI__study_id), effect_id = id_col(df$metaUI__effect_id))
  if (has_values("metaUI__es_label")) cols$effect_label <- df$metaUI__es_label
  if (has_values("metaUI__article_label")) cols$source <- df$metaUI__article_label
  es_type <- as.character(source$metaUI__es_type[1])
  if (identical(es_type, "ZCOR")) {
    cols$r <- metaUI_show(df$metaUI__effect_size, source)
    cols$fisher_z <- df$metaUI__effect_size
    cols$variance_z <- df$metaUI__variance
    cols$se_z <- df$metaUI__se
  } else if (identical(es_type, "COR")) {
    cols$r <- df$metaUI__effect_size
    cols$variance_r <- df$metaUI__variance
    cols$se_r <- df$metaUI__se
  } else if (identical(es_type, "OR")) {
    cols$odds_ratio <- metaUI_show(df$metaUI__effect_size, source)
    cols$log_or <- df$metaUI__effect_size
    cols$variance_log_or <- df$metaUI__variance
    cols$se_log_or <- df$metaUI__se
  } else if (identical(es_type, "RR")) {
    cols$risk_ratio <- metaUI_show(df$metaUI__effect_size, source)
    cols$log_rr <- df$metaUI__effect_size
    cols$variance_log_rr <- df$metaUI__variance
    cols$se_log_rr <- df$metaUI__se
  } else {
    cols$effect_size <- df$metaUI__effect_size
    cols$variance <- df$metaUI__variance
    cols$se <- df$metaUI__se
  }
  if (has_values("metaUI__pvalue")) cols$p_value <- df$metaUI__pvalue
  if (has_values("metaUI__N")) cols$sample_size <- df$metaUI__N
  cols$z_score <- df$metaUI__es_z
  if (has_values("metaUI__url")) cols$url <- df$metaUI__url
  counts <- metaUI_count_columns(built)
  for (nm in names(counts)) if (counts[[nm]] %in% names(df)) cols[[nm]] <- df[[counts[[nm]]]]
  filter_cols <- grep("^metaUI__filter_", names(df), value = TRUE)
  other_cols <- setdiff(names(df), grep("^metaUI__", names(df), value = TRUE))
  extra_cols <- c(filter_cols, other_cols)
  extra_names <- c(sub("^metaUI__filter_", "", filter_cols), other_cols)
  if (length(extra_cols)) {
    start <- length(cols) + 1L
    for (col in extra_cols) cols[[length(cols) + 1L]] <- df[[col]]
    names(cols)[seq(start, length.out = length(extra_cols))] <- extra_names
  }
  cols <- lapply(cols, flatten_col)
  names(cols) <- make.unique(names(cols), sep = "_")
  structure(cols, class = "data.frame", row.names = .set_row_names(nrow(df)))
}

# The instructions sheet that precedes the dataset sheet.
metaUI_workbook_instructions <- function(built) {
  roles <- metaUI_upload_roles(built)
  steps <- c("The dataset sheet holds the data behind these results. To analyse changed data, edit, add or delete rows there, save the workbook, and upload it in the app (under \"Download data or code, upload data\", choose the file and select Upload and analyze).",
    "Change only the columns marked Edit. Columns marked Derived are recomputed from them when you upload, so changes to Derived columns are ignored, and new rows can leave them empty.",
    "Columns marked Fixed are the same in every row (the effect-size scale and the expected direction); new rows can leave them empty.",
    "In a new row, leave metaUI__effect_id empty to number the effect automatically. A new category in a filter column is added to that filter and selected.",
    "The filters sheet records the selection behind these results; the app restores it after the upload. The other sheets are results and are not read back.")
  rbind(data.frame(Column = "", Role = paste("Step", seq_along(steps)), Notes = steps, stringsAsFactors = FALSE),
    data.frame(Column = roles$column, Role = roles$role, Notes = roles$notes, stringsAsFactors = FALSE))
}

# Workbook rows, as a visitor sees them: row 1 holds the column names.
metaUI_upload_rows <- function(bad) {
  rows <- which(bad) + 1L
  paste0(if (length(rows) > 1L) "rows " else "row ", paste(utils::head(rows, 5L), collapse = ", "), if (length(rows) > 5L) ", ..." else "")
}

# The edited columns are authoritative: fitting-scale effect and variance, SE and z-score are
# recomputed from them; fixed columns and empty effect IDs are filled in for new rows.
metaUI_validate_upload <- function(df, built) {
  df <- as.data.frame(df)
  if (!nrow(df)) stop("The dataset sheet has no rows.", call. = FALSE)
  roles <- metaUI_upload_roles(built)
  needed <- roles$column[roles$role %in% c("Edit", "Other") & !roles$column %in% c("metaUI__effect_id", "metaUI__es_label")]
  missing <- setdiff(needed, names(df))
  if (length(missing)) stop("The dataset sheet lacks ", if (length(missing) > 1L) "the columns " else "the column ", paste(missing, collapse = ", "),
    ". Start from a workbook downloaded from this app and keep its columns.", call. = FALSE)
  for (field in c("metaUI__es_type", "metaUI__display_scale", "metaUI__direction")) {
    value <- as.character(built[[field]][1])
    given <- if (field %in% names(df)) as.character(df[[field]]) else rep(NA_character_, nrow(df))
    other <- !is.na(given) & given != value
    if (any(other)) stop(field, " must be \"", value, "\" or empty (it is not in ", metaUI_upload_rows(other),
      "). This app cannot analyse another effect-size scale or direction.", call. = FALSE)
    df[[field]] <- value
  }
  study <- df$metaUI__study_id
  empty <- is.na(study) | trimws(as.character(study)) == ""
  if (any(empty)) stop("Every row needs a study in metaUI__study_id (empty in ", metaUI_upload_rows(empty), ").", call. = FALSE)
  if (!"metaUI__effect_id" %in% names(df)) df$metaUI__effect_id <- NA
  ids <- df$metaUI__effect_id
  added <- is.na(ids) | trimws(as.character(ids)) == ""
  if (any(added)) {
    if (is.numeric(built$metaUI__effect_id) && (is.numeric(ids) || all(is.na(ids)))) {
      ids <- as.numeric(ids)
      ids[added] <- max(c(0, built$metaUI__effect_id, ids), na.rm = TRUE) + seq_len(sum(added))
    } else {
      ids <- as.character(ids)
      taken <- unique(c(as.character(built$metaUI__effect_id), ids))
      fresh <- setdiff(paste0("added-", seq_len(sum(added) + length(taken))), taken)
      ids[added] <- fresh[seq_len(sum(added))]
    }
    df$metaUI__effect_id <- ids
  }
  repeated <- duplicated(df[c("metaUI__study_id", "metaUI__effect_id")])
  if (any(repeated)) stop("Effect IDs must be unique within each study (repeated in ", metaUI_upload_rows(repeated), ").", call. = FALSE)
  if ("metaUI__es_label" %in% names(built)) {
    if (!"metaUI__es_label" %in% names(df)) df$metaUI__es_label <- NA
    if (!metaUI_has_author_es_label(built)) {
      unlabelled <- is.na(df$metaUI__es_label) | trimws(as.character(df$metaUI__es_label)) == ""
      if (any(unlabelled)) df$metaUI__es_label[unlabelled] <- if (is.numeric(df$metaUI__es_label))
        stats::ave(seq_len(nrow(df)), as.character(df$metaUI__study_id), FUN = seq_along)[unlabelled] else as.character(df$metaUI__effect_id[unlabelled])
    }
  }
  number <- function(field, label, positive = FALSE) {
    x <- suppressWarnings(as.numeric(df[[field]]))
    bad <- !is.finite(x) | (positive & x <= 0)
    if (any(bad)) stop(field, " (", label, ") must be ", if (positive) "a positive number" else "a number", " in every row (not in ", metaUI_upload_rows(bad), ").", call. = FALSE)
    x
  }
  input_scale <- attr(built, "metaUI_validation")$input_scale
  # Effects from 2x2 counts are computed again from the (edited) counts, as prepare_data() did.
  counts <- metaUI_count_columns(built)
  if (length(counts)) {
    cells <- metaUI_count_effects(df, lapply(counts, function(col) number(col, "a count")), built$metaUI__es_type[1])
    if (any(cells$invalid)) stop("Counts must be whole numbers, not negative, events must not exceed the group total, and each group needs participants (not in ", metaUI_upload_rows(cells$invalid), ").", call. = FALSE)
    if (identical(attr(built, "metaUI_validation")$mapping$double_zero, "exclude") && any(cells$double_zero))
      stop("This app leaves out tables with no events (or only events) in both groups, and ", metaUI_upload_rows(cells$double_zero),
        " ", if (sum(cells$double_zero) > 1L) "are such tables" else "is such a table", ". Remove ", if (sum(cells$double_zero) > 1L) "them" else "it", " or change the counts.", call. = FALSE)
    df$metaUI__input_effect <- cells$yi; df$metaUI__input_variance <- cells$vi
    if (metaUI_count_N(built)) df$metaUI__N <- cells$total
  }
  # Source to fitting scale, as prepare_data() did: atanh(r), with delta-method variance, unless the app fits r.
  to_fit <- function(y, v, scale, what) {
    if (identical(scale, "COR")) {
      fitting <- built$metaUI__es_type[1]
      outside <- if (fitting == "ZCOR") abs(y) >= 1 else abs(y) > 1
      if (any(outside)) stop(what, " are correlations and must lie between -1 and 1", if (fitting == "ZCOR") " (exclusive)" else "",
        " (not in ", metaUI_upload_rows(outside), ").", call. = FALSE)
      metaUI_r_to_fit(y, v, fitting)
    } else list(y = y, v = v)
  }
  differs <- function(field, new, tolerance) {
    old <- if (field %in% names(df)) suppressWarnings(as.numeric(df[[field]])) else rep(NA_real_, length(new))
    is.na(old) | abs(old - new) > tolerance * pmax(1, abs(new))
  }
  fit <- to_fit(number("metaUI__input_effect", "effect size"), number("metaUI__input_variance", "sampling variance", TRUE), input_scale, "Effect sizes")
  recomputed <- differs("metaUI__effect_size", fit$y, 1e-8) | differs("metaUI__variance", fit$v, 1e-6) | differs("metaUI__se", sqrt(fit$v), 1e-6)
  df$metaUI__effect_size <- fit$y; df$metaUI__variance <- fit$v; df$metaUI__se <- sqrt(fit$v)
  specs <- metaUI_computation_specs(built)
  for (spec in specs) {
    alt <- to_fit(number(spec$input_effect, paste(spec$name, "effect size")), number(spec$input_variance, paste(spec$name, "variance"), TRUE), spec$input_scale, spec$name)
    recomputed <- recomputed | differs(spec$fit_effect, alt$y, 1e-8) | differs(spec$fit_variance, alt$v, 1e-6)
    df[[spec$fit_effect]] <- alt$y; df[[spec$fit_variance]] <- alt$v
  }
  # Optional inputs, as prepare_data() treats them: impossible values count as missing.
  if ("metaUI__pvalue" %in% names(df)) { p <- suppressWarnings(as.numeric(df$metaUI__pvalue)); p[!is.finite(p) | p < 0 | p > 1] <- NA_real_; df$metaUI__pvalue <- p }
  if ("metaUI__N" %in% names(df)) { n <- suppressWarnings(as.numeric(df$metaUI__N)); n[!is.finite(n) | n <= 0] <- NA_real_; df$metaUI__N <- n }
  metaUI_validate_prepared(df)
  metaUI_validate_alternatives(df, specs)
  attr(df, "metaUI_author_es_label") <- metaUI_has_author_es_label(built)
  if (length(specs)) {
    attr(df, "metaUI_alternatives") <- specs
    attr(df, "metaUI_input_scale") <- input_scale
    label <- attr(built, "metaUI_primary_label")
    attr(df, "metaUI_primary_label") <- if (is.null(label)) attr(built, "metaUI_validation")$primary_label else label
  }
  centre <- mean(built$metaUI__effect_size); spread <- stats::sd(built$metaUI__effect_size)
  degenerate <- !is.finite(spread) || spread == 0
  z <- if (degenerate) rep(0, nrow(df)) else (df$metaUI__effect_size - centre) / spread
  supplied <- if ("metaUI__es_z" %in% names(df)) suppressWarnings(as.numeric(df$metaUI__es_z)) else rep(NA_real_, nrow(df))
  disagreements <- sum(!is.finite(supplied) | abs(supplied - z) > 1e-8 * pmax(1, abs(z)))
  df$metaUI__es_z <- z
  attr(df, "metaUI_upload_derivations") <- list(z_reference_mean = centre, z_reference_sd = spread,
    supplied_z_disagreements = disagreements, recomputed_rows = sum(recomputed), added_ids = sum(added),
    rule = if (degenerate) "Built SD unavailable/zero: descriptive z=0, outlier discrimination unavailable" else "Descriptive z=(fitting effect-built mean)/built SD; saved scale preserved")
  df
}

metaUI_pcurve_data <- function(df, selection = "first", require_N = FALSE) {
  metaUI_validate_prepared(df)
  df <- metaUI_bias_data(df)
  if (!nrow(df)) stop("No eligible rows remain for p-curve.")
  # The curve and its tests use Wald z statistics (Fisher z for correlations); only the effect
  # estimate is on the d scale, so only it needs standardized mean differences.
  if (require_N && df$metaUI__es_type[1] != "SMD") stop("P-curve effect estimation is available only for standardized mean differences.")
  direction <- df$metaUI__direction[1]
  if (!direction %in% c("positive", "negative")) stop("P-curve requires explicit effect direction; it is not inferred.")
  if (!selection %in% c("first", "last")) stop("Unknown p-curve selection rule.")
  groups <- split(seq_len(nrow(df)), as.character(df$metaUI__study_id))
  idx <- vapply(groups, function(x) if (selection == "first") x[1] else utils::tail(x, 1), integer(1))
  x <- df[idx, , drop = FALSE]
  if (direction == "negative") x$metaUI__effect_size <- -x$metaUI__effect_size
  excluded <- x$metaUI__effect_size <= 0
  x <- x[!excluded, , drop = FALSE]
  if (!nrow(x)) stop("No direction-consistent first/last effects remain for p-curve.")
  if (require_N && any(!is.finite(x$metaUI__N) | x$metaUI__N <= 2)) stop("P-curve effect estimation requires valid N > 2 for selected direction-consistent effects.")
  out <- data.frame(studlab = x$metaUI__study_id, TE = x$metaUI__effect_size,
                    seTE = x$metaUI__se, n = x$metaUI__N)
  attr(out, "direction_exclusions") <- sum(excluded)
  attr(out, "selection_exclusions") <- nrow(df) - length(idx)
  out
}

metaUI_pcurve_fit <- function(df, selection = "first") {
  x <- metaUI_pcurve_data(df, selection, require_N = TRUE)
  mod <- pcurve(x, effect.estimation = TRUE, N = x$n, dmin = 0, dmax = max(x$TE))
  # The refinement step in pcurve() can leave the grid range, so dmin = 0 does not bound the result.
  if (mod$dEstimate < 0) stop("P-curve effect estimate fell below zero, outside the searched range; no estimate is reported.")
  # The fit is on the magnitude scale; its sign comes only from the declared direction.
  if (df$metaUI__direction[1] == "negative") mod$dEstimate <- -mod$dEstimate
  mod
}

# Forest rows retain fitting-scale values and add the visitor-facing scale.
# Effect intervals are normal sampling intervals, not shrunk predictions.
# Summaries are the unaggregated default multilevel/RVE fits, found by their code
# (`models` rows align with `estimates`) so renamed models are kept.
# Study-level effects (as used by the study-level models), keeping fitting-scale and display-scale values.
metaUI_forest_studies <- function(aggregated) {
  se <- aggregated$metaUI__se
  fit_es <- aggregated$metaUI__effect_size
  fit_LCL <- fit_es - stats::qnorm(.975) * se
  fit_UCL <- fit_es + stats::qnorm(.975) * se
  out <- data.frame(study = as.character(aggregated$metaUI__study_id),
    fit_es = fit_es, fit_LCL = fit_LCL, fit_UCL = fit_UCL,
    es = fit_es, LCL = fit_LCL, UCL = fit_UCL)
  out[c("es", "LCL", "UCL")] <- lapply(out[c("es", "LCL", "UCL")], metaUI_show, aggregated)
  out
}

# Whether `df` carries an author-mapped es_label (vs auto-numbered per-study row indices).
metaUI_has_author_es_label <- function(df) {
  if (is.null(df)) return(FALSE)
  flag <- attr(df, "metaUI_author_es_label")
  if (is.logical(flag) && length(flag) == 1L && !is.na(flag)) return(flag)
  val_meta <- attr(df, "metaUI_validation")
  if (!is.null(val_meta) && !is.null(val_meta$mapping) && "label" %in% names(val_meta$mapping)) {
    return(!is.na(val_meta$mapping$label))
  }
  src <- attr(df, "metaUI_source_data")
  if (!is.null(src) && !identical(src, df)) return(metaUI_has_author_es_label(src))
  "metaUI__es_label" %in% names(df) && !is.numeric(df$metaUI__es_label)
}

# Shared unambiguous effect tag for forest HTML, CSV, and PDF/PNG renderers.
metaUI_forest_effect_tag <- function(raw_lbl, effect_id, author_label = FALSE, multi_study = FALSE, capital = FALSE) {
  raw_lbl <- if (is.null(raw_lbl) || is.na(raw_lbl)) "" else trimws(as.character(raw_lbl))
  if (isTRUE(author_label) && nzchar(raw_lbl)) {
    return(paste0("Effect: ", raw_lbl))
  }
  num_id <- if (!isTRUE(author_label) && nzchar(raw_lbl)) {
    raw_lbl
  } else if (!is.null(effect_id) && !is.na(effect_id) && nzchar(trimws(as.character(effect_id)))) {
    trimws(as.character(effect_id))
  } else ""
  if (nzchar(num_id) && (isTRUE(multi_study) || (!isTRUE(author_label) && !identical(num_id, "1")))) {
    return(paste0(if (isTRUE(capital)) "Effect " else "effect ", num_id))
  }
  ""
}

# Forest plot CSV rows: matches the interactive forest table by inserting a "Combined study" row
# ahead of each multi-effect study's individual effects, followed by model summaries.
metaUI_forest_csv_rows <- function(rows, studies = NULL) {
  effects <- rows[rows$kind == "Selected effect", , drop = FALSE]
  summaries <- rows[rows$kind == "Model summary", , drop = FALSE]
  if (!nrow(effects)) return(rows)
  study_order <- unique(effects$study)
  group_id <- match(effects$study, study_order)
  counts <- tabulate(group_id, nbins = length(study_order))
  author_lbl_attr <- attr(rows, "author_es_label")
  sub_lbl <- trimws(substring(effects$label, nchar(effects$study) + 3L))
  effects$label <- vapply(seq_len(nrow(effects)), function(i) {
    is_author <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) author_lbl_attr else (nzchar(sub_lbl[i]) && !grepl("^[0-9]+$", sub_lbl[i]))
    tag <- metaUI_forest_effect_tag(sub_lbl[i], effects$effect_id[i], is_author, multi_study = counts[group_id[i]] > 1L, capital = FALSE)
    if (nzchar(tag)) paste0(effects$study[i], " \u2014 ", tag) else effects$study[i]
  }, character(1))
  if (is.null(studies) || !nrow(studies)) {
    out <- rbind(effects, summaries)
    rownames(out) <- NULL
    out$row <- rev(seq_len(nrow(out)))
    return(out)
  }
  multi <- which(counts > 1L)
  m <- match(study_order[multi], studies$study)
  keep <- !is.na(m)
  if (!any(keep)) {
    out <- rbind(effects, summaries)
    rownames(out) <- NULL
    out$row <- rev(seq_len(nrow(out)))
    return(out)
  }
  multi <- multi[keep]; m <- m[keep]
  combined <- data.frame(label = study_order[multi], kind = "Combined study", study = study_order[multi],
    effect_id = NA_character_, fit_es = studies$fit_es[m], fit_LCL = studies$fit_LCL[m], fit_UCL = studies$fit_UCL[m],
    es = studies$es[m], LCL = studies$LCL[m], UCL = studies$UCL[m], row = NA_integer_)
  body <- rbind(combined, effects)
  ord <- order(c(multi, group_id), c(rep(0L, nrow(combined)), seq_len(nrow(effects))))
  out <- rbind(body[ord, , drop = FALSE], summaries)
  rownames(out) <- NULL
  out$row <- rev(seq_len(nrow(out)))
  out
}

metaUI_forest_rows <- function(df, estimates, models = NULL, primary = NULL) {
  study_chr <- as.character(df$metaUI__study_id)
  study_num <- suppressWarnings(as.numeric(study_chr))
  study_num[!is.finite(study_num)] <- NA_real_
  df <- df[order(study_num, study_chr, suppressWarnings(as.numeric(as.character(df$metaUI__effect_id))), as.character(df$metaUI__effect_id)), , drop = FALSE]
  raw_es <- if ("metaUI__es_label" %in% names(df)) trimws(as.character(df$metaUI__es_label)) else rep("", nrow(df))
  raw_es[is.na(raw_es)] <- ""
  rows <- data.frame(label = paste(df$metaUI__study_id, raw_es, sep = ": "),
    kind = "Selected effect", study = as.character(df$metaUI__study_id),
    effect_id = as.character(df$metaUI__effect_id), fit_es = df$metaUI__effect_size,
    fit_LCL = df$metaUI__effect_size - stats::qnorm(.975) * df$metaUI__se,
    fit_UCL = df$metaUI__effect_size + stats::qnorm(.975) * df$metaUI__se)
  rows$es <- rows$fit_es; rows$LCL <- rows$fit_LCL; rows$UCL <- rows$fit_UCL
  rows[c("es", "LCL", "UCL")] <- lapply(rows[c("es", "LCL", "UCL")], metaUI_show, df)
  summary_rows <- if (!is.null(models) && nrow(models) == nrow(estimates))
    models$code %in% metaUI_summary_codes & !models$aggregated else
    estimates$Model %in% c("Random-Effects Multilevel Model", "Robust Variance Estimation", "Random-Effects Model") & !estimates$aggregated
  # The authors' primary model leads, as it does on the Summary, and sets the reference line.
  chosen <- which((summary_rows | estimates$Model %in% primary) & estimates$status == "ok")
  summaries <- estimates[chosen[order(!estimates$Model[chosen] %in% primary)], ]
  if (nrow(summaries)) rows <- rbind(rows, data.frame(label = summaries$Model,
    kind = "Model summary", study = NA_character_, effect_id = NA_character_,
    fit_es = summaries$fit_es, fit_LCL = summaries$fit_LCL, fit_UCL = summaries$fit_UCL,
    es = summaries$es, LCL = summaries$LCL, UCL = summaries$UCL))
  rows$row <- rev(seq_len(nrow(rows)))
  # Kept apart from the columns, which are also the plot data download.
  if ("interval_type" %in% names(summaries)) attr(rows, "interval_types") <- stats::setNames(summaries$interval_type, summaries$Model)
  attr(rows, "author_es_label") <- metaUI_has_author_es_label(df)
  rows
}

# The forest rows of the given studies, in that order, with the model summaries.
metaUI_forest_subset <- function(rows, order) {
  effects <- rows[rows$kind == "Selected effect" & rows$study %in% order, , drop = FALSE]
  effects <- effects[order(match(effects$study, order), seq_len(nrow(effects))), , drop = FALSE]
  out <- rbind(effects, rows[rows$kind == "Model summary", , drop = FALSE])
  attr(out, "interval_types") <- attr(rows, "interval_types")
  attr(out, "author_es_label") <- attr(rows, "author_es_label")
  out
}
# Pages for the PDF download: whole studies, in the order on screen, up to per_page effects on a page
# (a study with more effects has a page to itself).
metaUI_forest_chunks <- function(rows, order, per_page) {
  counts <- as.vector(table(factor(rows$study[rows$kind == "Selected effect"], levels = order)))
  page <- integer(length(order)); current <- 1L; used <- 0L
  for (i in seq_along(order)) {
    if (used > 0L && used + counts[i] > per_page) { current <- current + 1L; used <- 0L }
    page[i] <- current; used <- used + counts[i]
  }
  lapply(split(order, page), function(studies) metaUI_forest_subset(rows, studies))
}

# The forest plot of one page, as drawn by metaUI_forest_draw() (base graphics): which rows, labels,
# values, bands and summary diamonds it shows, and its axis. `data` holds the rows in drawing order,
# summaries first, with their final labels and y positions, so the plot can be checked without drawing.
# label_width (characters) wraps study labels onto at most two lines for narrow (phone)
# plots. Longer labels lose their middle, so the end (year, effect) still tells rows apart.
# top_axis repeats the x axis above plots taller than a screen.
# axis_title names the effect size as on screen; without it the axis gives the scale.
# capacity: rows a page has room for, so that a short last page keeps the spacing of the others.
# limits: the x range, so that the pages of one download share their axis.
# caption: a note under the plot, such as the truncation note.
metaUI_forest_plot <- function(rows, scale, colours = metaUI_plot_colours(), label_width = NULL, top_axis = FALSE, family = NULL, axis_title = NULL,
                               capacity = NULL, limits = NULL, primary_model = NULL, primary_note = NULL, caption = NULL) {
  # As on screen: model summaries first, and an effect is named by its study, with its number
  # only where the study has several.
  author_lbl_attr <- attr(rows, "author_es_label")
  rows <- rbind(rows[rows$kind == "Model summary", , drop = FALSE], rows[rows$kind != "Model summary", , drop = FALSE])
  if (!is.null(primary_model) && !is.null(primary_note) && length(primary_note) == 1L && !is.na(primary_note) && nzchar(primary_note)) {
    hit <- rows$kind == "Model summary" & as.character(rows$label) == primary_model
    rows$label[hit] <- paste0(rows$label[hit], " (", primary_note, ")")
  }
  if (is.null(family)) family <- metaUI_plot_font(colours)
  # Ratios are drawn on a log axis around 1, so that symmetric intervals look symmetric.
  ratio <- scale %in% c("OR", "RR")
  capacity <- max(nrow(rows), capacity)
  rows$row <- rev(seq_len(nrow(rows))) + capacity - nrow(rows)
  if (!is.null(rows$study)) {
    effect <- rows$kind == "Selected effect" & !is.na(rows$study)
    several <- rows$study %in% rows$study[effect][duplicated(rows$study[effect])]
    idx_eff <- which(effect)
    sub_lbl <- trimws(substring(rows$label[idx_eff], nchar(rows$study[idx_eff]) + 3L))
    rows$label[idx_eff] <- vapply(seq_along(idx_eff), function(k) {
      i <- idx_eff[k]
      is_author <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) author_lbl_attr else (nzchar(sub_lbl[k]) && !grepl("^[0-9]+$", sub_lbl[k]))
      eff_id <- if ("effect_id" %in% names(rows)) rows$effect_id[i] else NA_character_
      tag <- metaUI_forest_effect_tag(sub_lbl[k], eff_id, is_author, multi_study = several[i], capital = FALSE)
      if (nzchar(tag)) paste0(rows$study[i], ", ", tag) else rows$study[i]
    }, character(1))
  }
  # The estimate and its interval, as in the screen's columns.
  digits <- metaUI_digits(rows$LCL, rows$UCL)
  fmt <- function(x) { x <- formatC(x, format = "f", digits = digits); if (nzchar(family)) metaUI_minus(x) else x }
  values <- ifelse(is.finite(rows$es), paste0(fmt(rows$es), " [", fmt(rows$LCL), ", ", fmt(rows$UCL), "]"), "")
  if (!is.null(label_width)) rows$label <- vapply(rows$label, function(label) {
    lines <- strwrap(label, label_width)
    if (length(lines) > 2L) {
      rest <- paste(lines[-1], collapse = " ")
      tail <- substring(rest, nchar(rest) - label_width + 2L)
      lines <- c(lines[1], paste0("\u2026", if (grepl(" ", tail)) sub("^\\S*\\s+", "", tail) else tail))
    }
    paste(lines, collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
  # Bands group the effects of one study; model summaries stand apart in the accent colour.
  effects <- rows[rows$kind == "Selected effect", , drop = FALSE]
  studies <- rle(as.character(if (is.null(effects$study)) effects$label else effects$study))
  ends <- cumsum(studies$lengths); starts <- ends - studies$lengths + 1L
  shaded <- seq_along(starts) %% 2L == 0L
  bands <- data.frame(ymin = effects$row[ends[shaded]] - .5, ymax = effects$row[starts[shaded]] + .5)
  summaries <- rows[rows$kind == "Model summary", , drop = FALSE]
  # The x axis, on the log scale for ratios, from `limits` (or the values and the line of no effect)
  # with 5% to spare on each side. Limits beyond it are clipped to its edge.
  to_x <- if (ratio) function(x) ifelse(is.finite(x) & x > 0, log(pmax(x, .Machine$double.xmin)), ifelse(!is.na(x) & x <= 0, -Inf, x)) else identity
  null <- if (ratio) 1 else 0
  range_x <- if (!is.null(limits) && all(is.finite(to_x(limits)))) to_x(limits) else {
    shown <- to_x(c(rows$es, rows$LCL, rows$UCL, null))
    range(shown[is.finite(shown)])
  }
  if (!all(is.finite(range_x))) range_x <- to_x(c(null, null))
  if (diff(range_x) == 0) range_x <- range_x + c(-.5, .5)
  xlim <- range_x + c(-1, 1) * .05 * diff(range_x)
  clip <- function(x) pmin(xlim[2], pmax(xlim[1], to_x(x)))
  ticks <- if (ratio) metaUI_ratio_ticks(range_x, 6) else pretty(range_x, 5)
  at <- to_x(ticks)
  keep <- is.finite(at) & at >= xlim[1] & at <= xlim[2]
  ticks <- ticks[keep]; at <- at[keep]
  tick_labels <- { x <- format(ticks, trim = TRUE, drop0trailing = TRUE); if (nzchar(family)) metaUI_minus(x) else x }
  # As on screen, a diamond spans the interval with its tallest point at the estimate.
  diamonds <- do.call(rbind, c(list(data.frame(id = integer(), x = numeric(), y = numeric())), lapply(seq_len(nrow(summaries)), function(i) data.frame(id = i,
    x = clip(c(summaries$LCL[i], summaries$es[i], summaries$UCL[i], summaries$es[i])), y = summaries$row[i] + c(0, .32, 0, -.32)))))
  structure(list(data = rows, values = values, bands = bands, diamonds = diamonds,
    segments = data.frame(row = effects$row, x0 = clip(effects$LCL), x1 = clip(effects$UCL), es = to_x(effects$es)),
    separator = if (nrow(summaries)) min(summaries$row) - .5 else NA_real_, null = to_x(null), xlim = xlim, ylim = c(1 - .8, capacity + .8),
    ticks = data.frame(at = at, label = tick_labels), axis_title = if (is.null(axis_title)) paste0("Effect size (", scale, ")") else axis_title,
    top_axis = isTRUE(top_axis), caption = caption, colours = colours, family = family, narrow = !is.null(label_width)), class = "metaUI_forest_layout")
}

# Draws a forest layout (metaUI_forest_plot()) on the current device: labels left-aligned beside the
# panel, values in a column to its right, as in the screen's table.
metaUI_forest_draw <- function(layout) {
  colours <- layout$colours
  rows <- layout$data
  cex_label <- metaUI_pt(if (layout$narrow) 10.5 else 11.5)
  cex_value <- metaUI_pt(if (layout$narrow) 10 else 11)
  cex_axis <- metaUI_pt(14)
  op <- graphics::par(family = layout$family, bg = colours$background, fg = colours$slate, col.axis = colours$slate,
    col.lab = colours$ink, las = 1, xaxs = "i", yaxs = "i", xpd = FALSE, lheight = .9)
  on.exit(graphics::par(op), add = TRUE)
  # Margins fit the longest label and value, bounded to the device width so long labels never fail plot.new().
  dev_w <- graphics::par("fin")[1]
  value_in <- max(c(.3, graphics::strwidth(layout$values, units = "inches", cex = cex_value)), na.rm = TRUE)
  if (is.finite(dev_w) && dev_w > 0) value_in <- min(value_in, max(.3, dev_w * .35))
  max_label_in <- if (is.finite(dev_w) && dev_w > 0) max(.5, dev_w - value_in - .45 - max(1.5, dev_w * .25)) else Inf
  labels <- if (isTRUE(layout$narrow)) as.character(rows$label) else gsub("[\r\n]+", " ", as.character(rows$label))
  if (is.finite(max_label_in)) {
    too_wide <- graphics::strwidth(labels, units = "inches", cex = cex_label) > max_label_in
    if (any(too_wide, na.rm = TRUE)) {
      labels[too_wide] <- vapply(labels[too_wide], function(lbl) {
        metaUI_wrap_label_in(lbl, max_label_in, cex = cex_label, max_lines = 1L)
      }, character(1), USE.NAMES = FALSE)
    }
  }
  label_in <- min(max_label_in, max(c(.5, graphics::strwidth(labels, units = "inches", cex = cex_label)), na.rm = TRUE))
  line_in <- graphics::par("csi")
  graphics::par(mai = c((if (is.null(layout$caption)) 3.4 else 4.6) * line_in, label_in + .2, (if (layout$top_axis) 3.4 else .5) * line_in, value_in + .25))
  graphics::plot.new()
  graphics::plot.window(xlim = layout$xlim, ylim = layout$ylim)
  usr <- graphics::par("usr")
  if (nrow(layout$bands)) graphics::rect(usr[1], layout$bands$ymin, usr[2], layout$bands$ymax, col = colours$shade, border = NA)
  if (is.finite(layout$null) && layout$null >= usr[1] && layout$null <= usr[2])
    graphics::segments(layout$null, usr[3], layout$null, usr[4], col = colours$slate, lwd = 1.5)
  if (is.finite(layout$separator)) graphics::segments(usr[1], layout$separator, usr[2], layout$separator, col = colours$ink, lwd = 1.5)
  seg <- layout$segments
  ok <- is.finite(seg$x0) & is.finite(seg$x1)
  if (any(ok)) graphics::segments(seg$x0[ok], seg$row[ok], seg$x1[ok], seg$row[ok], col = colours$ink, lwd = 1.5)
  ok <- is.finite(seg$es) & seg$es >= usr[1] & seg$es <= usr[2]
  if (any(ok)) graphics::points(seg$es[ok], seg$row[ok], pch = 16, cex = .85, col = colours$ink)
  for (id in unique(layout$diamonds$id)) {
    d <- layout$diamonds[layout$diamonds$id == id, , drop = FALSE]
    if (all(is.finite(d$x))) graphics::polygon(d$x, d$y, col = colours$accent, border = NA)
  }
  graphics::par(xpd = NA)
  label_x <- graphics::grconvertX(graphics::grconvertX(usr[1], "user", "inches") - label_in - .1, "inches", "user")
  value_x <- graphics::grconvertX(graphics::grconvertX(usr[2], "user", "inches") + .12, "inches", "user")
  graphics::text(label_x, rows$row, labels, adj = c(0, .5), cex = cex_label, col = colours$ink)
  graphics::text(value_x, rows$row, layout$values, adj = c(0, .5), cex = cex_value, col = colours$ink)
  axis_at <- function(side) graphics::axis(side, at = layout$ticks$at, labels = layout$ticks$label, lwd = 0, lwd.ticks = 0,
    cex.axis = cex_axis, mgp = c(3, .5, 0))
  axis_at(1)
  graphics::segments(usr[1], usr[3], usr[2], usr[3], col = colours$slate, lwd = .8)
  graphics::title(xlab = metaUI_label_expr(layout$axis_title), cex.lab = metaUI_pt(14.5), line = 2.2)
  if (layout$top_axis) {
    axis_at(3)
    graphics::segments(usr[1], usr[4], usr[2], usr[4], col = colours$slate, lwd = .8)
    graphics::mtext(metaUI_label_expr(layout$axis_title), side = 3, line = 2.2, cex = metaUI_pt(14.5), col = colours$ink)
  }
  if (!is.null(layout$caption)) graphics::mtext(layout$caption, side = 1, line = 3.6, adj = 1, cex = metaUI_pt(10.5), col = colours$ink)
  invisible(layout)
}

# One page of the forest plot as a PNG file, `width` inches wide at `res` dots per inch. Uses ragg,
# which draws the interface font, where installed (named through a variable so static exports do
# not bundle it), and the PNG device of R otherwise.
metaUI_forest_png_write <- function(file, layout, width = 10, height = 6, res = 120) {
  device <- "ragg"
  if (requireNamespace(device, quietly = TRUE)) {
    getExportedValue(device, "agg_png")(file, width = width, height = height, units = "in", res = res, background = layout$colours$background)
  } else {
    if (!nzchar(layout$family) || identical(layout$family, "metaUI Sans")) layout$family <- ""
    grDevices::png(file, width = width, height = height, units = "in", res = res, bg = layout$colours$background)
  }
  png_dev <- grDevices::dev.cur()
  on.exit(if (png_dev %in% grDevices::dev.list()) grDevices::dev.off(png_dev), add = TRUE)
  metaUI_forest_draw(layout)
  invisible(layout)
}

# Word-wrap a label to fit within max_in inches on the active graphics device.
# Only middle-elides when a token or remainder exceeds the line budget, preserving the distinguishing tail.
metaUI_wrap_label_in <- function(txt, max_in, cex, font = 1L, max_lines = 2L, ellipsis = "\u2026") {
  if (length(txt) != 1L || is.na(txt) || !nzchar(txt)) return("")
  txt <- gsub("[[:space:]]+", " ", trimws(txt))
  if (!nzchar(txt)) return("")
  if (!is.finite(max_in) || max_in <= 0) return(txt)
  str_w <- function(s) {
    w <- graphics::strwidth(s, units = "inches", cex = cex, font = font)
    if (is.finite(w)) w else 0
  }
  if (str_w(txt) <= max_in) return(txt)

  elide_one <- function(s) {
    if (!nzchar(s) || str_w(s) <= max_in) return(s)
    nc <- nchar(s)
    sep <- paste0(" ", ellipsis, " ")
    lo <- 2L; hi <- max(2L, nc - 1L)
    best <- ellipsis
    while (lo <= hi) {
      mid <- (lo + hi) %/% 2L
      n_left <- max(1L, as.integer(mid * 0.35))
      n_right <- max(1L, mid - n_left)
      cand <- paste0(trimws(substr(s, 1L, n_left)), sep, trimws(substr(s, max(1L, nc - n_right + 1L), nc)))
      if (str_w(cand) <= max_in) {
        best <- cand
        lo <- mid + 1L
      } else {
        hi <- mid - 1L
      }
    }
    best
  }

  if (max_lines <= 1L) return(elide_one(txt))

  words <- strsplit(txt, " ", fixed = TRUE)[[1L]]
  lines <- character()
  cur <- ""
  for (wd in words) {
    cand <- if (nzchar(cur)) paste(cur, wd) else wd
    if (str_w(cand) <= max_in) {
      cur <- cand
    } else if (!nzchar(cur)) {
      cur <- wd
    } else {
      lines <- c(lines, cur)
      cur <- wd
    }
  }
  if (nzchar(cur)) lines <- c(lines, cur)
  if (length(lines) <= max_lines) {
    return(vapply(lines, elide_one, character(1), USE.NAMES = FALSE))
  }
  head_lines <- vapply(lines[seq_len(max_lines - 1L)], elide_one, character(1), USE.NAMES = FALSE)
  tail_txt <- paste(lines[seq.int(max_lines, length(lines))], collapse = " ")
  c(head_lines, elide_one(tail_txt))
}

# Group forest rows into model summaries + study blocks (bold header row for multi-effect studies,
# single row for single-effect studies) so PDF exports avoid repeating study names on every line.
metaUI_forest_pdf_build <- function(rows, order = NULL, primary_model = NULL, primary_note = NULL, emdash = " \u2014 ") {
  author_lbl_attr <- attr(rows, "author_es_label")
  summaries <- rows[rows$kind == "Model summary", , drop = FALSE]
  if (!is.null(primary_model) && !is.null(primary_note) && length(primary_note) == 1L &&
      !is.na(primary_note) && nzchar(primary_note)) {
    hit <- as.character(summaries$label) == primary_model
    summaries$label[hit] <- paste0(summaries$label[hit], " (", primary_note, ")")
  }
  effects <- rows[rows$kind == "Selected effect", , drop = FALSE]
  if (!nrow(effects)) return(list(summaries = summaries, groups = list()))
  study_key <- if (is.null(effects$study) || all(is.na(effects$study))) as.character(effects$label) else as.character(effects$study)
  if (is.null(order)) order <- unique(study_key)
  study_split <- split(seq_len(nrow(effects)), factor(study_key, levels = order))
  study_split <- study_split[lengths(study_split) > 0L]

  groups <- lapply(names(study_split), function(st) {
    idx <- study_split[[st]]
    sub_df <- effects[idx, , drop = FALSE]
    n <- nrow(sub_df)
    raw_lbl <- as.character(sub_df$label)
    prefix <- paste0(st, ": ")
    has_pref <- startsWith(raw_lbl, prefix)
    eff_sub <- ifelse(has_pref, trimws(substring(raw_lbl, nchar(prefix) + 1L)), raw_lbl)
    eff_ids <- if ("effect_id" %in% names(sub_df)) as.character(sub_df$effect_id) else rep(NA_character_, n)

    if (n == 1L) {
      is_auth <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) {
        author_lbl_attr
      } else (nzchar(eff_sub[1L]) && !grepl("^[0-9]+$", eff_sub[1L]))
      lbl <- if (is_auth && nzchar(eff_sub[1L]) && (has_pref[1L] || !identical(eff_sub[1L], st))) {
        paste0(st, emdash, eff_sub[1L])
      } else if (!is_auth && nzchar(eff_sub[1L]) && !identical(eff_sub[1L], "1")) {
        paste0(st, emdash, "Effect ", eff_sub[1L])
      } else {
        st
      }
      list(study = st, multi = FALSE, rows = data.frame(
        type = "effect", label = lbl, es = sub_df$es, LCL = sub_df$LCL, UCL = sub_df$UCL,
        indent = FALSE, stringsAsFactors = FALSE
      ))
    } else {
      is_auth <- if (is.logical(author_lbl_attr) && length(author_lbl_attr) == 1L && !is.na(author_lbl_attr)) {
        author_lbl_attr
      } else any(nzchar(eff_sub) & !grepl("^[0-9]+$", eff_sub))
      eff_labels <- if (is_auth) {
        ifelse(nzchar(eff_sub), eff_sub, ifelse(!is.na(eff_ids) & nzchar(eff_ids), paste0("Effect ", eff_ids), paste0("Effect ", seq_len(n))))
      } else {
        num_lbl <- ifelse(nzchar(eff_sub), eff_sub, ifelse(!is.na(eff_ids) & nzchar(eff_ids), eff_ids, as.character(seq_len(n))))
        paste0("Effect ", num_lbl)
      }
      list(study = st, multi = TRUE, rows = data.frame(
        type = "effect", label = eff_labels, es = sub_df$es, LCL = sub_df$LCL, UCL = sub_df$UCL,
        indent = TRUE, stringsAsFactors = FALSE
      ))
    }
  })

  list(summaries = summaries, groups = groups)
}

# Write the multi-page forest plot PDF directly with base graphics (Cairo PDF with plain PDF fallback).
# Always uses ISO A4: portrait (210 x 297 mm) for compact labels, landscape (297 x 210 mm) when the
# 90th-percentile effect label exceeds 48 characters. Gridlines and x-axis stop cleanly beneath the last row.
metaUI_forest_pdf_write <- function(file, rows, order = NULL, scale, colours = metaUI_plot_colours(),
                                    family = "", axis_title = NULL, primary_model = NULL, primary_note = NULL,
                                    truncated_caption = FALSE, max_rows = 60L, use_cairo = TRUE) {
  ratio <- scale %in% c("OR", "RR")
  tx <- if (ratio) function(x) {
    out <- rep(NA_real_, length(x))
    ok <- is.finite(x) & x > 0
    out[ok] <- log(x[ok])
    out
  } else function(x) x

  # Choose A4 orientation up front from label lengths before opening the PDF device.
  preview_built <- metaUI_forest_pdf_build(rows, order, primary_model = primary_model, primary_note = primary_note)
  all_eff_lbls <- unlist(lapply(preview_built$groups, function(g) g$rows$label), use.names = FALSE)
  p90_chars <- if (length(all_eff_lbls)) as.numeric(stats::quantile(nchar(all_eff_lbls), 0.90, names = FALSE)) else 30
  landscape <- isTRUE(p90_chars > 48)

  a4_short <- 210 / 25.4
  a4_long <- 297 / 25.4
  if (landscape) {
    page_w <- a4_long; page_h <- a4_short
    label_col_in <- 5.65
    right_col_in <- 1.50
    line_h_in <- 0.165
    cex_txt <- 0.68
  } else {
    page_w <- a4_short; page_h <- a4_long
    label_col_in <- 3.45
    right_col_in <- 1.45
    line_h_in <- 0.170
    cex_txt <- 0.70
  }
  margin_l <- 0.35; margin_r <- 0.30; margin_t <- 0.44
  margin_b <- if (isTRUE(truncated_caption)) 0.86 else 0.72

  # Cairo embeds Unicode glyphs (study names, minus sign, em-dash, ellipsis); fall back to plain PDF cleanly.
  before <- grDevices::dev.cur()
  cairo <- isTRUE(use_cairo) && isTRUE(capabilities("cairo")) && isTRUE(tryCatch({
    grDevices::cairo_pdf(file, width = page_w, height = page_h, onefile = TRUE)
    grDevices::dev.cur() != before
  }, warning = function(w) FALSE, error = function(e) FALSE))
  if (!cairo) {
    if (grDevices::dev.cur() != before) grDevices::dev.off()
    message("Forest plot PDF: cairo could not be loaded, so the plain PDF device is used; some letters in study names may be missing.")
    grDevices::pdf(file, width = page_w, height = page_h, paper = "special", onefile = TRUE)
  }
  pdf_dev <- grDevices::dev.cur()
  on.exit(if (pdf_dev %in% grDevices::dev.list()) grDevices::dev.off(pdf_dev), add = TRUE)

  ellipsis <- if (cairo) "\u2026" else "..."
  emdash <- if (cairo) " \u2014 " else " - "
  built <- if (cairo) preview_built else metaUI_forest_pdf_build(rows, order, primary_model = primary_model, primary_note = primary_note, emdash = emdash)

  vals_all <- c(rows$LCL, rows$UCL, rows$es)
  vals_ok <- vals_all[is.finite(vals_all) & (!ratio | vals_all > 0)]
  limits <- if (length(vals_ok)) range(vals_ok) else if (ratio) c(0.5, 2) else c(-1, 1)
  xlim <- tx(limits)
  if (!all(is.finite(xlim))) {
    xlim <- if (ratio) c(log(0.5), log(2)) else c(-1, 1)
  } else if (diff(xlim) == 0) {
    xlim <- xlim + c(-0.5, 0.5)
    limits <- if (ratio) exp(xlim) else xlim
  }
  xpad <- diff(xlim) * 0.04
  xlim_pad <- c(xlim[1L] - xpad, xlim[2L] + xpad)

  digits <- metaUI_digits(rows$LCL, rows$UCL)
  fmt <- function(x) {
    s <- sub("^-(0(\\.0+)?)$", "\\1", formatC(x, format = "f", digits = digits))
    if (cairo) gsub("-", "\u2212", s, fixed = TRUE) else s
  }

  graphics::par(family = if (nzchar(family)) family else "", cex = 1, ps = 10)
  n_sum <- nrow(built$summaries)
  sum_vals <- if (n_sum > 0L) ifelse(is.finite(built$summaries$es),
    paste0(fmt(built$summaries$es), " [", fmt(built$summaries$LCL), ", ", fmt(built$summaries$UCL), "]"), "") else character()
  eff_vals_sample <- unlist(lapply(built$groups, function(g) {
    ifelse(is.finite(g$rows$es), paste0(fmt(g$rows$es), " [", fmt(g$rows$LCL), ", ", fmt(g$rows$UCL), "]"), "")
  }), use.names = FALSE)
  all_val_strs <- c(sum_vals, eff_vals_sample)
  if (length(all_val_strs)) {
    max_val_w <- max(graphics::strwidth(all_val_strs, units = "inches", cex = cex_txt, font = 2L), na.rm = TRUE)
    if (is.finite(max_val_w)) {
      max_right <- page_w - margin_l - label_col_in - 0.15 - margin_r - 2.0
      right_col_in <- max(right_col_in, min(max_right, max_val_w + 0.16))
    }
  }

  avail_h_in <- page_h - margin_t - margin_b
  max_units <- max(10L, as.integer(floor(avail_h_in / line_h_in)))
  sum_units <- if (n_sum > 0L) n_sum + 0.6 else 0
  body_budget <- max(4, max_units - sum_units)
  row_cap <- if (is.numeric(max_rows) && length(max_rows) == 1L && is.finite(max_rows) && max_rows >= 1) floor(max_rows) else Inf
  indent_in <- 0.16

  wrap_vec <- function(labels, is_indented) {
    labels <- gsub("[[:space:]]+", " ", trimws(ifelse(is.na(labels), "", as.character(labels))))
    avail <- if (is_indented) label_col_in - indent_in - 0.08 else label_col_in - 0.08
    ws <- graphics::strwidth(labels, units = "inches", cex = cex_txt, font = 1L)
    out <- as.list(labels)
    need <- which(is.finite(ws) & ws > avail)
    for (k in need) {
      out[[k]] <- metaUI_wrap_label_in(labels[k], avail, cex = cex_txt, font = 1L, max_lines = 2L, ellipsis = ellipsis)
    }
    out
  }
  fit_single <- function(txt, font = 2L) metaUI_wrap_label_in(txt, label_col_in - 0.08, cex = cex_txt, font = font, max_lines = 1L, ellipsis = ellipsis)
  sum_lbls <- if (n_sum > 0L) vapply(as.character(built$summaries$label), fit_single, character(1), USE.NAMES = FALSE) else character()

  pages <- list()
  cur_items <- list()
  cur_used <- 0
  cur_effects <- 0L
  shade_idx <- 0L

  flush_page <- function() {
    if (length(cur_items)) {
      pages[[length(pages) + 1L]] <<- cur_items
      cur_items <<- list()
      cur_used <<- 0
      cur_effects <<- 0L
    }
  }

  split_thresh <- body_budget * 0.55

  for (g in built$groups) {
    shade_idx <- shade_idx + 1L
    is_shaded <- (shade_idx %% 2L == 0L)
    wrapped <- wrap_vec(g$rows$label, g$multi)
    row_h <- ifelse(lengths(wrapped) > 1L, 1.75, 1.0)
    hdr_h <- if (g$multi) 1.05 else 0
    total_h <- hdr_h + sum(row_h)
    n_g <- nrow(g$rows)

    if (total_h <= split_thresh && n_g <= row_cap) {
      if (cur_used > 0 && (cur_used + total_h > body_budget || cur_effects + n_g > row_cap)) flush_page()
      if (g$multi) {
        cur_items[[length(cur_items) + 1L]] <- list(
          type = "header", lines = fit_single(g$study), h = hdr_h, shaded = is_shaded, indent = FALSE
        )
        cur_used <- cur_used + hdr_h
      }
      for (j in seq_len(n_g)) {
        cur_items[[length(cur_items) + 1L]] <- list(
          type = "effect", lines = wrapped[[j]], h = row_h[j], shaded = is_shaded, indent = g$multi,
          es = g$rows$es[j], LCL = g$rows$LCL[j], UCL = g$rows$UCL[j]
        )
        cur_used <- cur_used + row_h[j]
        cur_effects <- cur_effects + 1L
      }
    } else {
      min_rows <- min(4L, n_g, if (is.finite(row_cap)) row_cap else 4L)
      min_start <- hdr_h + sum(row_h[seq_len(min_rows)])
      if (cur_used > 0 && (cur_used + min_start > body_budget || cur_effects + min_rows > row_cap)) flush_page()
      continued <- FALSE
      j <- 1L
      while (j <= n_g) {
        hdr_txt <- fit_single(if (continued) paste0(g$study, " (continued)") else g$study)
        if (cur_used > 0 && (cur_used + hdr_h + row_h[j] > body_budget || cur_effects + 1L > row_cap)) flush_page()
        if (g$multi) {
          cur_items[[length(cur_items) + 1L]] <- list(
            type = "header", lines = hdr_txt, h = hdr_h, shaded = is_shaded, indent = FALSE
          )
          cur_used <- cur_used + hdr_h
        }
        added_here <- 0L
        while (j <= n_g && ((cur_used + row_h[j] <= body_budget && cur_effects + 1L <= row_cap) || added_here == 0L)) {
          cur_items[[length(cur_items) + 1L]] <- list(
            type = "effect", lines = wrapped[[j]], h = row_h[j], shaded = is_shaded, indent = g$multi,
            es = g$rows$es[j], LCL = g$rows$LCL[j], UCL = g$rows$UCL[j]
          )
          cur_used <- cur_used + row_h[j]
          cur_effects <- cur_effects + 1L
          added_here <- added_here + 1L
          j <- j + 1L
        }
        if (j <= n_g) {
          flush_page()
          continued <- TRUE
        }
      }
    }
  }
  flush_page()
  if (!length(pages)) pages <- list(list())

  ticks <- if (ratio) metaUI_ratio_ticks(xlim, 6) else pretty(limits, 5)
  ticks_x <- tx(ticks)
  in_range <- is.finite(ticks_x) & ticks_x >= xlim_pad[1L] & ticks_x <= xlim_pad[2L]
  ticks <- ticks[in_range]; ticks_x <- ticks_x[in_range]
  if (!length(ticks)) {
    ticks <- if (ratio) exp(pretty(xlim, 4)) else pretty(xlim, 4)
    ticks_x <- tx(ticks)
  }
  if (length(ticks) > 7L) {
    keep_t <- unique(as.integer(round(seq(1, length(ticks), length.out = 6L))))
    ticks <- ticks[keep_t]; ticks_x <- ticks_x[keep_t]
  }
  tick_labs <- {
    x <- sub("^-(0(\\.0+)?)$", "\\1", format(ticks, trim = TRUE, drop0trailing = TRUE))
    if (cairo) gsub("-", "\u2212", x, fixed = TRUE) else x
  }
  null_x <- tx(if (ratio) 1 else 0)
  xlab <- if (is.null(axis_title)) paste0("Effect size (", scale, ")") else metaUI_label_expr(axis_title)

  n_pages <- length(pages)
  mai_left <- margin_l + label_col_in + 0.15
  mai_right <- right_col_in + margin_r
  footer_y <- -(margin_b / line_h_in) + 0.9

  for (pg in seq_len(n_pages)) {
    items <- pages[[pg]]
    graphics::par(
      mai = c(margin_b, mai_left, margin_t, mai_right),
      bg = colours$background, fg = colours$ink, col.axis = colours$slate, col.lab = colours$ink,
      family = if (nzchar(family)) family else "", ps = 10, las = 1, xpd = NA
    )
    graphics::plot.new()
    graphics::plot.window(xlim = xlim_pad, ylim = c(0, max_units), xaxs = "i", yaxs = "i")

    y_cursor <- max_units
    sum_y <- numeric(n_sum)
    for (s_i in seq_len(n_sum)) {
      sum_y[s_i] <- y_cursor - 0.5
      y_cursor <- y_cursor - 1.0
    }
    sep_y <- if (n_sum > 0L) y_cursor - 0.25 else NA_real_
    if (n_sum > 0L) y_cursor <- y_cursor - 0.6

    n_it <- length(items)
    it_y_top <- numeric(n_it)
    it_y_bot <- numeric(n_it)
    it_y_mid <- numeric(n_it)
    for (k in seq_len(n_it)) {
      h <- items[[k]]$h
      it_y_top[k] <- y_cursor
      it_y_bot[k] <- y_cursor - h
      it_y_mid[k] <- if (length(items[[k]]$lines) > 1L) y_cursor - 0.52 else y_cursor - 0.5 * h
      y_cursor <- y_cursor - h
    }
    panel_top <- max_units
    panel_bot <- max(0, y_cursor - 0.25)

    pin_w <- graphics::par("pin")[1L]
    x_per_in <- diff(xlim_pad) / pin_w
    left_edge <- xlim_pad[1L] - (label_col_in + 0.15) * x_per_in
    right_edge <- xlim_pad[2L] + right_col_in * x_per_in

    if (n_it > 0L) {
      shaded_vec <- vapply(items, function(it) isTRUE(it$shaded), logical(1))
      if (any(shaded_vec)) {
        r <- rle(shaded_vec)
        ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1L
        for (b in which(r$values)) {
          graphics::rect(left_edge, it_y_bot[ends[b]], right_edge, it_y_top[starts[b]],
                         col = colours$shade, border = NA)
        }
      }
    }

    if (length(ticks_x)) {
      graphics::segments(ticks_x, panel_bot, ticks_x, panel_top, col = colours$grid, lwd = 0.55)
    }
    if (is.finite(null_x) && null_x >= xlim_pad[1L] && null_x <= xlim_pad[2L]) {
      graphics::segments(null_x, panel_bot, null_x, panel_top, col = colours$slate, lwd = 0.9)
    }

    clip_bound <- function(v) {
      x <- tx(v)
      x[!is.na(v) & ((ratio & v == 0) | (!ratio & is.infinite(v) & v < 0))] <- xlim_pad[1L]
      x[!is.na(v) & is.infinite(v) & v > 0] <- xlim_pad[2L]
      pmin(xlim_pad[2L], pmax(xlim_pad[1L], x))
    }

    if (n_sum > 0L) {
      graphics::segments(left_edge, sep_y, right_edge, sep_y, col = colours$slate, lwd = 0.8)
      for (s_i in seq_len(n_sum)) {
        s_es <- tx(built$summaries$es[s_i])
        s_lo <- clip_bound(built$summaries$LCL[s_i])
        s_hi <- clip_bound(built$summaries$UCL[s_i])
        sx <- c(s_lo, s_es, s_hi, s_es)
        sy <- sum_y[s_i] + c(0, 0.32, 0, -0.32)
        if (all(is.finite(sx))) graphics::polygon(sx, sy, col = colours$accent, border = NA)
      }
      graphics::text(left_edge + 0.04 * x_per_in, sum_y, labels = sum_lbls, adj = c(0, 0.5),
                     cex = cex_txt, col = colours$ink, font = 2L)
      graphics::text(xlim_pad[2L] + 0.10 * x_per_in, sum_y, labels = sum_vals, adj = c(0, 0.5),
                     cex = cex_txt, col = colours$ink, font = 2L)
    }

    if (n_it > 0L) {
      is_eff <- vapply(items, function(it) it$type == "effect", logical(1))
      eff_idx <- which(is_eff)
      if (length(eff_idx)) {
        es_v <- vapply(items[eff_idx], `[[`, numeric(1), "es")
        lcl_v <- vapply(items[eff_idx], `[[`, numeric(1), "LCL")
        ucl_v <- vapply(items[eff_idx], `[[`, numeric(1), "UCL")
        yy <- it_y_mid[eff_idx]
        lcl_x <- clip_bound(lcl_v); ucl_x <- clip_bound(ucl_v)
        ok_ci <- is.finite(lcl_x) & is.finite(ucl_x)
        if (any(ok_ci)) graphics::segments(lcl_x[ok_ci], yy[ok_ci], ucl_x[ok_ci], yy[ok_ci], col = colours$ink, lwd = 0.75)
        ok_es <- is.finite(tx(es_v))
        if (any(ok_es)) graphics::points(tx(es_v[ok_es]), yy[ok_es], pch = 16, cex = 0.52, col = colours$ink)
        val_txt <- ifelse(is.finite(es_v), paste0(fmt(es_v), " [", fmt(lcl_v), ", ", fmt(ucl_v), "]"), "")
        graphics::text(xlim_pad[2L] + 0.10 * x_per_in, yy, labels = val_txt, adj = c(0, 0.5),
                       cex = cex_txt * 0.96, col = colours$ink, font = 1L)
      }

      hdr_idx <- which(!is_eff)
      if (length(hdr_idx)) {
        hdr_labs <- vapply(items[hdr_idx], function(it) it$lines[1L], character(1))
        graphics::text(left_edge + 0.04 * x_per_in, it_y_mid[hdr_idx], labels = hdr_labs,
                       adj = c(0, 0.5), cex = cex_txt, col = colours$ink, font = 2L)
      }
      if (length(eff_idx)) {
        n_ln <- vapply(items[eff_idx], function(it) length(it$lines), integer(1))
        one_ln <- eff_idx[n_ln == 1L]
        if (length(one_ln)) {
          ind <- vapply(items[one_ln], function(it) isTRUE(it$indent), logical(1))
          lx <- left_edge + (0.04 + ifelse(ind, indent_in, 0)) * x_per_in
          labs1 <- vapply(items[one_ln], function(it) it$lines[1L], character(1))
          graphics::text(lx, it_y_mid[one_ln], labels = labs1, adj = c(0, 0.5),
                         cex = cex_txt * 0.97, col = colours$ink, font = 1L)
        }
        two_ln <- eff_idx[n_ln > 1L]
        for (k in two_ln) {
          lx <- left_edge + (0.04 + if (isTRUE(items[[k]]$indent)) indent_in else 0) * x_per_in
          lns <- items[[k]]$lines
          graphics::text(lx, it_y_top[k] - 0.50, labels = lns[1L], adj = c(0, 0.5),
                         cex = cex_txt * 0.95, col = colours$ink, font = 1L)
          graphics::text(lx, it_y_top[k] - 1.28, labels = lns[2L], adj = c(0, 0.5),
                         cex = cex_txt * 0.95, col = colours$slate, font = 1L)
        }
      }
    }

    graphics::segments(xlim_pad[1L], panel_top, xlim_pad[2L], panel_top, col = colours$grid, lwd = 0.6)
    graphics::text(ticks_x, panel_top + 0.55, labels = tick_labs, adj = c(0.5, 0),
                   cex = cex_txt * 0.95, col = colours$slate)

    graphics::segments(xlim_pad[1L], panel_bot, xlim_pad[2L], panel_bot, col = colours$slate, lwd = 0.8)
    graphics::segments(ticks_x, panel_bot, ticks_x, panel_bot - 0.35, col = colours$slate, lwd = 0.7)
    graphics::text(ticks_x, panel_bot - 0.55, labels = tick_labs, adj = c(0.5, 1),
                   cex = cex_txt * 0.95, col = colours$slate)
    graphics::text(mean(xlim_pad), panel_bot - 1.65, labels = xlab, adj = c(0.5, 1),
                   cex = cex_txt * 1.05, col = colours$ink, font = 1L)

    if (isTRUE(truncated_caption)) {
      graphics::text(left_edge + 0.04 * x_per_in, footer_y,
                     labels = "Interval limits beyond -1 or 1 are shown truncated at -1 or 1.",
                     adj = c(0, 1), cex = cex_txt * 0.9, col = colours$slate)
    }
    graphics::text(right_edge, footer_y, labels = paste0("Page ", pg, " of ", n_pages),
                   adj = c(1, 1), cex = cex_txt * 0.9, col = colours$slate)
  }
  invisible(list(pages = n_pages, landscape = landscape, width_in = page_w, height_in = page_h, cairo = cairo))
}

# Descriptive containment of each model's 90% interval, without refitting or assuming
# custom-model coverage. A 90% CI inside the bounds is the conventional pair of one-sided
# tests at .05 (TOST). Equality at a bound is deliberately inconclusive.
# For odds and risk ratios (scale "OR" or "RR") the bounds are 1/bound and bound, symmetric
# around 1 on the log scale; a bound below 1 names the same pair, so it is turned into its inverse.
metaUI_interval_assessment <- function(estimates, bound = NULL, scale = "SMD", known_models = character()) {
  ratio <- scale %in% c("OR", "RR")
  if (!is.null(bound) && (length(bound) != 1L || !is.numeric(bound) || !is.finite(bound) ||
      bound <= 0 || (scale == "r" && bound >= 1) || (ratio && bound == 1)))
    stop(if (scale == "r") "Enter a bound strictly between 0 and 1 for r." else if (ratio) "Enter a ratio above 1 (or below 1); 1 means no effect." else "Enter a positive finite bound.")
  if (ratio && !is.null(bound)) bound <- max(bound, 1 / bound)
  lower <- if ("LCL90" %in% names(estimates)) estimates$LCL90 else rep(NA_real_, nrow(estimates))
  upper <- if ("UCL90" %in% names(estimates)) estimates$UCL90 else rep(NA_real_, nrow(estimates))
  valid <- estimates$status == "ok" & is.finite(lower) & is.finite(upper) & lower <= upper & (!ratio | lower > 0)
  threshold <- rep(NA_real_, nrow(estimates))
  # The narrowest bound that holds the interval: on the log scale for ratios.
  threshold[valid] <- if (ratio) exp(pmax(abs(log(lower[valid])), abs(log(upper[valid])))) else pmax(abs(lower[valid]), abs(upper[valid]))
  assessment <- rep("Not assessed", nrow(estimates))
  assessment[valid] <- "No bound chosen"
  if (!is.null(bound)) {
    region <- metaUI_bounds(bound, ratio)
    assessment[valid] <- "Inconclusive"
    assessment[valid & lower > region[1] & upper < region[2]] <- "Interval within bounds"
    assessment[valid & lower > region[2]] <- if (ratio) "Exceeds upper bound" else "Exceeds positive bound"
    assessment[valid & upper < region[1]] <- if (ratio) "Exceeds lower bound" else "Exceeds negative bound"
  }
  bayesian <- if ("interval_type" %in% names(estimates)) grepl("credible", estimates$interval_type) else rep(FALSE, nrow(estimates))
  data.frame(Model = estimates$Model, bound = rep(if (is.null(bound)) NA_real_ else bound, nrow(estimates)),
    scale = rep(scale, nrow(estimates)), assessment = assessment, threshold = threshold,
    interval = ifelse(estimates$status != "ok", "Not estimated", ifelse(!valid, "No 90% interval", ifelse(bayesian, "90% central credible interval (prior-dependent)",
      ifelse(estimates$Model %in% known_models, "90% CI", "Author-defined 90% interval; error rate unknown")))))
}

# LEAVE ONE STUDY OUT -----------------------------------------------------------------------------
# What leaving out each study needs from an intercept-only metafor fit whose variance components are
# held at their full-data estimates. With M the model's marginal covariance (sampling error plus random
# effects) and no covariance between studies, each study s contributes a = 1'M_s^-1 1, c = 1'M_s^-1 y_s
# and d = y_s'M_s^-1 y_s; without s, the estimate is the exact GLS solution (C - c) / (A - a). Blocks
# are kept only when they reproduce the fitted estimate and the reported interval; otherwise the reason.
metaUI_loo_blocks <- function(fit, x, reported) {
  unsupported <- function(reason) list(reason = reason)
  native <- inherits(fit, c("metaUI_che", "metaUI_rma_uni"))
  if (!native && (!inherits(fit, c("rma.uni", "rma.mv")) || inherits(fit, c("robust.rma", "rma.uni.trimfill", "rma.uni.selmodel"))) || !is.null(fit$k0) || !is.null(fit$weights))
    return(unsupported("not a random-effects or multilevel model with model-based weights and intervals"))
  if (NCOL(fit$X) != 1L || any(fit$X != 1)) return(unsupported("the model has moderators"))
  full <- as.numeric(fit$yi.f)
  es_x <- as.numeric(x$metaUI__effect_size)
  vi_x <- as.numeric(x$metaUI__variance)
  not_na <- fit$not.na
  x_complete <- !is.na(es_x) & !is.na(vi_x)
  if (inherits(fit, c("metaUI_che", "rma.mv"))) {
    x_complete <- x_complete & !is.na(x$metaUI__study_id)
    if ("metaUI__effect_id" %in% names(x)) x_complete <- x_complete & !is.na(x$metaUI__effect_id)
  }
  if (length(full) != nrow(x) || !is.logical(not_na) || length(not_na) != nrow(x) || anyNA(not_na) ||
      !identical(not_na, x_complete) || !identical(is.na(full), is.na(es_x)) ||
      any(abs(full - es_x) > 1e-12 * pmax(1, abs(full), abs(es_x)), na.rm = TRUE))
    return(unsupported("the model's rows could not be matched to the selected studies"))
  vi_f <- as.numeric(fit$vi)
  vi_sel <- vi_x[not_na]
  if (length(vi_f) != length(vi_sel) || !identical(is.na(vi_f), is.na(vi_sel)) ||
      any(abs(vi_f - vi_sel) > 1e-12 * pmax(abs(vi_f), abs(vi_sel)), na.rm = TRUE))
    return(unsupported("the model's rows could not be matched to the selected studies"))
  y <- as.numeric(fit$yi)
  centre <- 0
  if (inherits(fit, "metaUI_che")) {
    if (!identical(fit$study, x$metaUI__study_id[not_na]))
      return(unsupported("the model's rows could not be matched to the selected studies"))
    # Per-study sums of the fit itself, about its centre, in the order of its studies.
    blocks <- metaUI_che_blocks(fit)
    centre <- fit$centre
    groups <- split(seq_along(y), fit$grp)
  } else {
    raw_id <- x$metaUI__study_id[not_na]
    id_levels <- unique(raw_id)
    grp <- match(raw_id, id_levels)
    groups <- split(seq_along(y), grp)
    if (inherits(fit, c("rma.uni", "metaUI_rma_uni"))) {
      if (!is.finite(fit$tau2)) return(unsupported("the model has no between-study variance"))
      if (native) { centre <- fit$centre; y <- y - centre }
      m <- fit$vi + fit$tau2
      solved <- cbind(1 / m, y / m)
    } else {
      # Nonzero entries of M, from metafor's sparse (Matrix) or dense matrix; none may link two studies.
      M <- fit$M
      if (is.matrix(M)) { entries <- which(M != 0, arr.ind = TRUE); rows <- entries[, 1]; cols <- entries[, 2] } else {
        triplets <- methods::as(M, "TsparseMatrix"); rows <- triplets@i + 1L; cols <- triplets@j + 1L
      }
      if (any(grp[rows] != grp[cols])) return(unsupported("effects from different studies are correlated in this model"))
      # M^-1 [1, y] in one solve; block by block when M is dense, so the cost stays per study.
      solved <- if (is.matrix(M)) {
        out <- matrix(0, length(y), 2L)
        for (idx in groups) out[idx, ] <- solve(M[idx, idx, drop = FALSE], cbind(1, y[idx]))
        out
      } else as.matrix(solve(M, cbind(1, y)))
    }
    sums <- rowsum(cbind(solved, y * solved[, 2]), grp, reorder = FALSE)
    blocks <- data.frame(study = as.character(id_levels), key = sprintf("g:%d", seq_along(id_levels)),
      n = lengths(groups), a = sums[, 1], c = sums[, 2], d = sums[, 3], row.names = NULL, stringsAsFactors = FALSE)
  }
  kind <- if (fit$test == "z") "none" else if (inherits(fit, c("rma.uni", "metaUI_rma_uni")) || identical(fit$dfs, "residual")) "effects" else
    if (fit$ddf[[1]] == length(groups) - 1) "studies" else if (fit$ddf[[1]] == length(y) - 1) "effects" else ""
  if (!nzchar(kind) || !fit$test %in% c("z", "t", "knha", "adhoc")) return(unsupported("its degrees of freedom could not be updated"))
  loo <- list(blocks = blocks, test = fit$test, df = kind, level = fit$level, centre = centre, reason = NULL)
  check <- metaUI_loo_estimates(loo, leave = FALSE)
  # Agreement to 1e-6 of the interval's width (of the estimate's size if the width is 0), whatever the location.
  width <- abs(unname(reported[3]) - unname(reported[2]))
  tol <- 1e-6 * if (is.finite(width) && width > 0) width else max(1, abs(as.numeric(fit$b)))
  close <- function(a, b) length(b) == 1L && is.finite(b) && abs(a - b) <= tol
  if (!close(check$es, as.numeric(fit$b)) || !close(check$es, unname(reported[1])) || !close(check$LCL, unname(reported[2])) || !close(check$UCL, unname(reported[3])))
    return(unsupported("its estimate or interval could not be reproduced from the fitted model"))
  loo
}

# Injective string key for study IDs so distinct numeric/timestamp IDs that print alike stay separate.
metaUI_id_key <- function(v) {
  if (inherits(v, "POSIXt")) {
    out <- sprintf("t:%a", as.double(as.POSIXct(v)))
    out[is.na(v)] <- "t:NA"
    out
  } else if (inherits(v, "integer64")) {
    s <- metaUI_int64_to_char(v)
    out <- paste0("i64:", s)
    out[is.na(s)] <- "i64:NA"
    out
  } else if (is.numeric(v)) {
    out <- sprintf("n:%a", as.double(v))
    out[is.na(v)] <- "n:NA"
    out
  } else {
    s <- as.character(v)
    out <- paste0("c:", nchar(s, type = "bytes"), ":", s)
    out[is.na(s)] <- "c:NA"
    out
  }
}

# Exact unit keys and display labels for LOO: preserves distinct numeric study IDs when leaving out studies.
metaUI_loo_keys <- function(studies, groups = NULL) {
  if (is.null(groups)) list(key = metaUI_id_key(studies), label = if (inherits(studies, "integer64")) metaUI_int64_to_char(studies) else as.character(studies))
  else {
    u <- metaUI_loo_unit_of(studies, groups)
    list(key = u, label = u)
  }
}

# The units left out: studies, or sources when `groups` maps study ids to source labels (a study
# without a label is a source of its own, marked when its id is also the label of a source).
metaUI_loo_unit_of <- function(studies, groups = NULL) {
  studies <- as.character(studies)
  if (is.null(groups)) return(studies)
  unit <- unname(as.character(groups[studies]))
  missing <- is.na(unit) | !nzchar(unit)
  named <- unique(stats::na.omit(unname(as.character(groups))))
  unit[missing] <- ifelse(studies[missing] %in% named, paste0(studies[missing], " (study without a source)"), studies[missing])
  unit
}

# The interval label of a model, as in the Summary: "95% CI" for confidence intervals, otherwise
# (credible or author-defined intervals) "95% interval".
metaUI_loo_interval_label <- function(type) if (length(type) && !is.na(type[1]) && !grepl("^Confidence", type[1])) "95% interval" else "95% CI"

# Estimates without each study, or each source with `groups` (leave = TRUE), or for all studies,
# on the fitting scale. Leaving out a source drops all its studies at once.
metaUI_loo_estimates <- function(loo, leave = TRUE, groups = NULL) {
  b <- loo$blocks
  if (is.null(groups) && "key" %in% names(b)) {
    unit <- factor(b$key, levels = unique(b$key))
    u <- rowsum(as.matrix(b[c("n", "a", "c", "d")]), unit, reorder = FALSE)
    labels <- as.character(b$study[match(rownames(u), b$key)])
  } else {
    unit <- metaUI_loo_unit_of(b$study, groups)
    unit <- factor(unit, levels = unique(unit))
    u <- rowsum(as.matrix(b[c("n", "a", "c", "d")]), unit, reorder = FALSE)
    labels <- rownames(u)
  }
  m <- as.vector(table(unit))
  drop <- function(column) {
    tot <- sum(column)
    if (!leave) return(tot)
    out <- tot - column
    tot_abs <- sum(abs(column))
    big <- which(abs(column) > 0.25 * tot_abs)
    if (length(big)) for (idx in big) out[idx] <- sum(column[-idx])
    out
  }
  A <- drop(u[, "a"]); C <- drop(u[, "c"]); D <- drop(u[, "d"])
  effects <- drop(u[, "n"]); studies <- nrow(b) - if (leave) m else 0
  # Blocks of metaUI's own fits are sums about the fit's centre, which is added back.
  es <- C / A + (if (is.null(loo$centre)) 0 else loo$centre)
  variance <- 1 / A
  ddf <- switch(loo$df, none = rep(Inf, length(es)), effects = effects - 1, studies = studies - 1)
  if (loo$test %in% c("knha", "adhoc")) {
    s2 <- pmax(D - C^2 / A, 0) / ddf
    variance <- variance * if (loo$test == "adhoc") pmax(1, s2) else s2
  }
  crit <- if (loo$test == "z") stats::qnorm(1 - loo$level / 2) else suppressWarnings(stats::qt(1 - loo$level / 2, ddf))
  crit[!is.finite(crit) | ddf < 1] <- NA_real_
  data.frame(study = if (leave) labels else "All", studies = if (leave) m else nrow(b), effects = if (leave) u[, "n"] else sum(b$n),
    es = es, se = sqrt(variance), LCL = es - crit * sqrt(variance), UCL = es + crit * sqrt(variance), row.names = NULL)
}

# The full-refit route: the model's own code run again without each study, so that variance
# components are re-estimated, and with them the prediction interval and tau (fitting scale). Works
# for any model. Units are studies, or sources with `groups` (see metaUI_loo_unit_of). `studies`
# limits the refits to these units (all by default); they stop once `budget` seconds have passed, so
# the result may cover only the first units. `progress` is called after each refit with the number
# done and the number asked for.
metaUI_loo_refit <- function(df, spec, correlation = .6, aggregation = "unweighted", studies = NULL, budget = Inf, progress = NULL, groups = NULL, prediction_level = 95) {
  id_keys <- metaUI_id_key(df$metaUI__study_id)
  u_info <- metaUI_loo_keys(df$metaUI__study_id, groups)
  units <- u_info$key
  labels <- u_info$label
  if (is.null(studies)) {
    targets <- unique(units)
    by_key <- TRUE
  } else {
    by_key <- all(studies %in% units)
    targets <- studies
  }
  started <- proc.time()[["elapsed"]]
  rows <- list()
  for (i in seq_along(targets)) {
    out <- if (by_key) units == targets[i] else labels == targets[i]
    lbl <- if (any(out)) labels[which(out)[1L]] else as.character(targets[i])
    # Leaving out a whole source can leave too few studies to fit; that omission is reported as not estimated.
    row <- if (length(unique(id_keys[!out])) < 2L) data.frame(status = "failed", reason = "fewer than two studies remain", interval_type = NA_character_) else
      tryCatch(metaUI_fit_models(df[!out, , drop = FALSE], spec, correlation, aggregation, prediction_level)$table,
        error = function(e) data.frame(status = "failed", reason = conditionMessage(e), interval_type = NA_character_))
    value <- function(column) if (row$status == "ok") row[[column]] else NA_real_
    rows[[i]] <- data.frame(study = lbl, key = as.character(targets[i]), studies = length(unique(id_keys[out])), effects = sum(out), es = value("fit_es"),
      LCL = value("fit_LCL"), UCL = value("fit_UCL"), se = value("fit_se"), PI_LCL = value("fit_PI_LCL"), PI_UCL = value("fit_PI_UCL"), tau = value("tau"),
      status = row$status, reason = row$reason, interval_type = row$interval_type, row.names = NULL, stringsAsFactors = FALSE)
    if (!is.null(progress)) progress(i, length(targets))
    if (proc.time()[["elapsed"]] - started > budget) break
  }
  out <- if (length(rows)) do.call(rbind, rows) else data.frame(study = character(), key = character(), studies = integer(), effects = integer(), es = numeric(), LCL = numeric(), UCL = numeric(),
    se = numeric(), PI_LCL = numeric(), PI_UCL = numeric(), tau = numeric(), status = character(), reason = character(), interval_type = character(), stringsAsFactors = FALSE)
  attr(out, "seconds") <- proc.time()[["elapsed"]] - started
  out
}

# The visitor's table: the estimate with each study (or source) left out, on the display scale, sorted
# by how far it moves. `change_se` is that move in standard errors of the full estimate (fitting
# scale). Flags mark whether the interval stops (or starts) excluding zero, and whether the estimate
# moves across the visitor's bound (display scale), compared with all studies. `full` holds es, LCL
# and UCL, and where known se, PI_LCL, PI_UCL and tau, on the fitting scale. Refits also give each
# prediction interval (display scale) and tau (fitting scale).
# The visitor's bound on the display scale (metaUI_bounds: -b to b, or 1/b to b for ratios), whether an
# estimate lies beyond it (on the bound counts as beyond), and how the text names it.
metaUI_loo_bound <- function(bound, ratio = FALSE) {
  band <- metaUI_bounds(bound, ratio)
  list(band = band, outside = function(x) x <= band[1] | x >= band[2],
    label = if (ratio) paste0(format(signif(band[1], 3)), "\u2013", format(signif(band[2], 3))) else paste0("\u00b1", format(bound)),
    beyond = if (ratio) "outside" else "beyond")
}

metaUI_leave_one_out <- function(estimates, full, df, bound = NULL) {
  show <- function(x) metaUI_show(x, df)
  ratio <- isTRUE(metaUI_scale(df$metaUI__es_type[1])$ratio)
  # Intervals are compared with the null on the fitting scale, where it is 0 for every effect size.
  excludes_zero <- function(lcl, ucl) is.finite(lcl) & is.finite(ucl) & (lcl > 0 | ucl < 0)
  full_se <- if ("se" %in% names(full)) unname(full[["se"]]) else NA_real_
  out <- data.frame(study = estimates$study, studies = if (is.null(estimates$studies)) 1L else estimates$studies, effects = estimates$effects,
    es = show(estimates$es), LCL = show(estimates$LCL), UCL = show(estimates$UCL), row.names = NULL)
  out$change <- out$es - show(full[["es"]])
  out$change_se <- if (isTRUE(is.finite(full_se) && full_se > 0)) (estimates$es - full[["es"]]) / full_se else NA_real_
  if (!is.null(estimates$PI_LCL)) { out$PI_LCL <- show(estimates$PI_LCL); out$PI_UCL <- show(estimates$PI_UCL); out$tau <- estimates$tau }
  # A study whose omission could not be estimated has no flags (NA), rather than "no change".
  estimated <- is.finite(out$es)
  out$significance_changes <- ifelse(estimated & is.finite(estimates$LCL) & is.finite(full[["LCL"]]),
    excludes_zero(estimates$LCL, estimates$UCL) != excludes_zero(full[["LCL"]], full[["UCL"]]), NA)
  out$crosses_bound <- if (is.null(bound)) NA else { b <- metaUI_loo_bound(bound, ratio); ifelse(estimated, b$outside(out$es) != b$outside(show(full[["es"]])), NA) }
  out$status <- if (is.null(estimates$status)) ifelse(estimated, "ok", "not estimated") else estimates$status
  out$reason <- if (is.null(estimates$reason)) NA_character_ else estimates$reason
  out <- out[order(-abs(out$change), out$study), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The visitor's view of metaUI_leave_one_out(): the estimate with all studies, then the first `show`
# rows (largest change first), drawn on the axis of the model table. `full` is on the display scale;
# ratios (odds and risk ratios) are drawn on a log axis around 1.
metaUI_loo_html <- function(table, full, axis_title = "Effect size", bound = NULL, show = 10L, unit = "study", interval = "95% CI", ratio = FALSE) {
  rows <- utils::head(table, show)
  null <- if (ratio) 1 else 0
  digits <- metaUI_digits(c(full[["LCL"]], table$LCL), c(full[["UCL"]], table$UCL))
  # Where a row is flagged for including or excluding the null, its bounds get the decimals that keep
  # them from rounding onto it, so that the flag can be checked against the numbers.
  near <- c(full[["LCL"]], full[["UCL"]], rows$LCL[rows$significance_changes %in% TRUE], rows$UCL[rows$significance_changes %in% TRUE])
  near <- near[is.finite(near) & near != null]
  while (digits < 6L && any(round(near, digits) == null)) digits <- digits + 1L
  fmt <- function(x) if (!is.finite(x)) "" else metaUI_minus(formatC(x, format = "f", digits = digits))
  # Changes are small beside the estimates, so they get one more decimal.
  signed <- function(x, d = digits + 1L) if (!is.finite(x)) "" else paste0(if (round(x, d) > 0) "+" else "", metaUI_minus(formatC(x, format = "f", digits = d)))
  # The change in standard errors of the full estimate, beneath the change itself.
  change <- function(x, se) paste0(signed(x), if (isTRUE(is.finite(se))) paste0('<span class="metaui-row-note metaui-loo-se">(', signed(se, 2L), " SE)</span>") else "")
  label <- if (unit == "source") "Source left out" else "Study left out"
  b <- if (!is.null(bound)) metaUI_loo_bound(bound, ratio)
  scale <- metaUI_track_scale(c(full[["es"]], full[["LCL"]], full[["UCL"]], rows$es, rows$LCL, rows$UCL, b$band), ratio)
  bracket <- function(lcl, ucl) if (is.finite(lcl) && is.finite(ucl)) paste0("[", fmt(lcl), ", ", fmt(ucl), "]") else ""
  excludes <- is.finite(full[["LCL"]]) && (full[["LCL"]] > null || full[["UCL"]] < null)
  line <- function(label, es, lcl, ucl, change, class = "") paste0("<tr", class, "><td>", label,
    '</td><td class="num">', fmt(es), '</td><td class="num">', bracket(lcl, ucl), '</td><td class="num metaui-k">', change,
    '</td><td class="metaui-unit"></td><td class="metaui-track-cell">', metaUI_track_row(scale, es, lcl, ucl, b$band, ref = full[["es"]]), "</td></tr>")
  body <- vapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, ]
    flags <- c(if (!is.finite(row$es)) paste("not estimated without this", unit),
      if (isTRUE(row$significance_changes)) paste(interval, if (excludes) "now includes" else "now excludes", null),
      if (isTRUE(row$crosses_bound)) paste("estimate now", if (b$outside(row$es)) b$beyond else "within", b$label))
    line(paste0(htmltools::htmlEscape(row$study), '<span class="metaui-row-note metaui-loo-count">', if (isTRUE(row$studies > 1L)) paste0(row$studies, " studies, ") else "",
      format(row$effects, big.mark = ","), if (row$effects == 1L) " effect" else " effects", "</span>",
      if (length(flags)) paste0('<span class="metaui-row-note">', paste(flags, collapse = "; "), "</span>")),
      row$es, row$LCL, row$UCL, change(row$change, row$change_se))
  }, character(1))
  paste0('<table class="table metaui-estimates metaui-models metaui-custom metaui-loo"><thead><tr data-head="', label, ', estimate [', interval, '], change"><th>', label, '</th><th class="num">Estimate</th><th class="num">', interval, '</th><th class="num metaui-k">Change</th><th></th><th class="metaui-track-cell">',
    metaUI_track_axis(scale, axis_title), "</th></tr></thead><tbody>",
    line(if (unit == "source") "None (all sources)" else "None (all studies)", full[["es"]], full[["LCL"]], full[["UCL"]], "", ' class="metaui-primary-row"'),
    paste(body, collapse = ""), '</tbody><tfoot class="metaui-phone-axis"><tr><td colspan="5"></td><td class="metaui-track-cell">', metaUI_track_axis(scale, axis_title), "</td></tr></tfoot></table>")
}
