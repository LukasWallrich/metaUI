#' Import data from a file and return a data frame
#'
#' You may want to use the [metafor::escalc()] function in the metafor package to calculate effect sizes and their variances in preparation for this function.
#'
#' HTML escapes in text and factor columns, such as `&amp;` or `&#8211;` left by
#' reference managers and web exports, are decoded (to `&` and an en dash) so that
#' apps show plain text; a message names the columns changed.
#'
#' @param data path to the .csv file to read OR a data frame
#' @param study_label Character. Name of the field to use as the id/study label
#' @param es_field Character. Name of the field to use as the effect size
#' @param sample_size Character. Name of the field to use as the sample size
#' @param variance Character. Name of the field to use as the sampling variances.
#' @param se Character. Name of the field to use as the standard error for the effect size.
#' @param pvalue Character. Name of the field to use as the p-value for the effect size.
#' @param filters Character. List of fields to use as filters - can be named if different labels should be displayed, as in `c("Publication year" = "year")`. Numeric columns become range filters; text, logical and factor columns become categories. Labels must be distinct, contain no backticks, and stay distinct when spaces and symbols are replaced by underscores (as in Shiny input IDs); a numeric filter needs at least one value.
#' @param url Character. Field with URLs or DOIs to link to. DOIs can be in the format "10.1234/5678" or full links. Defaults to NA.
#' @param article_label Character. Field with article labels. Only used to report number of references in addition to number of independent samples.
#' @param es_type Character. Input scale: SMD, COR (raw r), ZCOR (Fisher z), OR (log odds ratio) or RR (log risk ratio). COR needs r-scale variance and uses delta-method variance conversion; ZCOR needs z-scale variance. OR and RR take effects and variances on the log scale, as [metafor::escalc()] returns them, or 2x2 counts (`counts`); models are fitted on the log scale and results shown as ratios.
#' @param es_label Character. Label for individual effect sizes - only needed when there are multiple effect sizes per study/sample. Defaults to NA, in which case multiple effect sizes are simply numbered.
#' @param na.rm Should rows with any missing values be removed? Can be TRUE, FALSE or "es_related" -
#' the last is the default and drops rows with missing values for any of the variables used in the standard meta-analysis models, namely
#' `study_label`, `es_field`, `variance`, and `se`. Optional p/N never remove rows under this default. Setting this to TRUE also drops rows with a missing value in any filter (categorical
#' filters then get no `(Missing)` level) or in the p-value or sample size when these are given; other columns of `data` are ignored. This might often be unnecessary. Conversely, setting this to FALSE might lead to issues in the model - unless you post-process the data
#' or change the models and analyses to be included in the app. Invalid required inputs with FALSE cause an error.
#' @param arrange_filters Character. How should the filters be arranged in the app? Options are "given" by the `filters` argument, "alphabetical" (by label) or "leave" (as they are in the dataset). Defaults to "given".
#' @param keep_missing_level Logical. Should a `(Missing)`-level be kept even for filters that do not have missing values? Might be advisable when you expect visitors to upload new data with missing values. Defaults to FALSE.
#'
#' @param categorical_filters Filter columns to convert to factors with radix-sorted (alphabetical) levels. Text and logical filter columns are converted in this way without being named here; naming a factor here re-sorts its levels.
#' @param es_id Optional column with unique effect IDs within each study. Defaults to input row IDs.
#' @param variance_scale The scale of the supplied variances or SEs. Each `es_type` has one: "SMD" for SMD, "r" for COR,
#'   "z" for ZCOR and "log" for OR and RR, which is used when this is left empty. For correlations, metaUI checks the
#'   variances against the sample sizes, where these are mapped: r-scale variances are close to (1 - r^2)^2 / (N - 1),
#'   Fisher's z variances to 1 / (N - 3). It warns when they look like the other scale, or when too few rows have N for
#'   the check. Stating the scale confirms it and silences these warnings.
#' @param counts For OR and RR: named character vector mapping 2x2 count columns, as in [metafor::escalc()]:
#'   `ai` and `ci` (events in the first and second group) with either `n1i` and `n2i` (group totals) or `bi` and `di`
#'   (non-events). The log ratio and its variance are computed with `metafor::escalc()` and its defaults: 0.5 is added
#'   to every cell of a table that has a zero cell. Separately, metaUI leaves out tables without events (or without
#'   non-events) in both groups by default, which `escalc()` would keep (see `double_zero`).
#'   Leave `es_field`, `variance` and `se` empty. The count columns become editable in downloaded workbooks.
#'   Without `sample_size`, N is the total of the four cells; with it, N is checked against that total and
#'   rows that differ are named in a warning (N may legitimately count, say, everyone randomised).
#' @param double_zero For `counts` only: what to do with tables that have no events in either group, or only
#'   events (a "double-zero" table, `ai = ci = 0` or `bi = di = 0`). `"exclude"` (the default, following the Cochrane
#'   Handbook for odds and risk ratios) leaves both kinds out with a reason, as `escalc(drop00 = TRUE)`
#'   does: such tables carry essentially no information about the ratio. `"keep"` (metafor's default) adds 0.5
#'   to every cell of such a table instead. A table without events then gives a ratio set mainly by the group
#'   sizes, and with unequal groups this can pull the pooled estimate; for risk ratios, a table with events in
#'   everyone gives a ratio near 1 whose variance can be small. The app's Methods state the choice and the count.
#' @param fitting_scale For `es_type = "COR"` only: the scale the models fit correlations on. `"z"` (the default)
#'   converts them to Fisher's z with delta-method variances and shows results as r; correlations of exactly -1 or 1
#'   are then left out, since their z is infinite. `"r"` fits the correlations and their r-scale variances as
#'   supplied, without transformation, as when a meta-analysis pooled raw or attenuation-corrected r; it keeps
#'   correlations of -1 and 1 with a positive variance. The publication-bias analyses (trim-and-fill, p-uniform*,
#'   the selection model, PET-PEESE, the funnel plot, Egger's test, p-curve and z-curve) still use Fisher's z,
#'   because they assume standard errors that do not depend on the effect; they leave out correlations of -1 and 1.
#' @param direction Required. Expected effect direction for one-sided publication-bias methods: `"positive"`, `"negative"`, or `"unspecified"`. Setting `"positive"` or `"negative"` enables directional methods (p-curve, p-uniform*, the Hedges-Vevea selection model, and one-sided PET-PEESE); `"unspecified"` omits them and uses two-sided PET-PEESE.
#' @param primary_label Label for the primary computation when alternatives are provided.
#' @param primary_justification Optional sentence describing the primary computation, shown in the app when
#'   visitors choose it, as each alternative's justification is. Without it, the app says the effects are as
#'   supplied by the authors.
#' @param alternatives Named list of up to five author-defined effect computations. Each entry supplies es_field, variance or se, es_type, optionally variance_scale, and a nonempty justification. Every computation must retain the same effects and converge on the same fitting scale.
#' @return tibble with the data from the file/input reformatted for metaUI
#' @export
#' @examples
#' raw <- data.frame(study = letters[1:4], d = c(.1, .3, -.1, .4), vi = rep(.02, 4))
#' prepare_data(raw, "study", "d", variance = "vi", direction = "positive")
prepare_data <- function(data, study_label, es_field = NULL, se = NULL, pvalue = NULL, sample_size = NULL, variance = NULL, filters = character(),
                         url = NA, es_type = "SMD", article_label = NA, es_label = NA, na.rm = "es_related",
                         arrange_filters = c("given", "alphabetical", "leave"), keep_missing_level = FALSE, es_id = NULL,
                         variance_scale = NULL, direction,
                         categorical_filters = character(), alternatives = list(), primary_label = "As supplied", counts = NULL, double_zero = c("exclude", "keep"),
                         fitting_scale = NULL, primary_justification = NULL) {
  if (missing(direction) || is.null(direction) || !is.character(direction) ||
      length(direction) != 1L || is.na(direction) ||
      !direction %in% c("positive", "negative", "unspecified")) {
    stop(
      'direction is required: set direction = "positive", "negative", or "unspecified" ',
      '(use "positive" or "negative" if your hypothesis predicts a direction, enabling ',
      'directional publication-bias analyses such as p-curve, p-uniform*, and the selection model; ',
      'use "unspecified" if there is no expected direction).',
      call. = FALSE
    )
  }
  if (is.null(url) || !length(url)) url <- NA
  if (is.null(article_label) || !length(article_label)) article_label <- NA
  if (is.null(es_label) || !length(es_label)) es_label <- NA
  # The p-value and N columns the author gave; internal placeholders added later do not count for na.rm.
  supplied_pn <- c(pvalue, sample_size)
  source <- list(kind = if (is.character(data)) "CSV" else "data.frame",
                 file = if (is.character(data)) basename(data) else NULL,
                 md5 = if (is.character(data)) unname(tools::md5sum(data)) else NULL)
  if (is.character(data)) {
    # Read the file, keeping its headers as written ("Study ID", not "Study.ID").
    data <- read.csv(data, stringsAsFactors = FALSE, check.names = FALSE)
    names(data) <- make.unique(names(data)) # repeated headers become "x", "x.1", as before
    # Mappings written for R's syntactic names, as earlier versions read them, still work.
    alt_columns <- lapply(alternatives, function(a) if (is.list(a)) a[intersect(names(a), c("es_field", "variance", "se", "sample_size", "pvalue", "counts"))])
    wanted <- unlist(list(study_label, es_field, se, pvalue, sample_size, variance, filters, es_id, counts, url, article_label, es_label, alt_columns))
    wanted <- unique(wanted[is.character(wanted) & !is.na(wanted)])
    legacy <- make.names(names(data), unique = TRUE)
    use_legacy <- !wanted %in% names(data) & wanted %in% legacy
    if (any(use_legacy)) names(data)[match(wanted[use_legacy], legacy)] <- wanted[use_legacy]
  }
  check_removed_example(data)
  raw_data <- data # undecoded, as alternatives are prepared (and decoded) from it again
  data <- decode_text_entities(data)
  alternative_base <- list(study_label = study_label, es_field = es_field, se = se,
    pvalue = pvalue, sample_size = sample_size, variance = variance, filters = filters,
    url = url, es_type = es_type, article_label = article_label, es_label = es_label,
    na.rm = na.rm, arrange_filters = arrange_filters, keep_missing_level = keep_missing_level,
    es_id = es_id, variance_scale = variance_scale, direction = direction,
    categorical_filters = categorical_filters)
  if (!is.list(alternatives) || length(alternatives) > 5L ||
      (length(alternatives) && (is.null(names(alternatives)) || anyNA(names(alternatives)) || any(!nzchar(trimws(names(alternatives)))) ||
        anyDuplicated(names(alternatives)) || "As supplied" %in% names(alternatives))))
    stop("alternatives must be a uniquely named list of at most five computations.")

  if (!is.character(primary_label) || length(primary_label) != 1L || is.na(primary_label) || !nzchar(trimws(primary_label)) || primary_label %in% names(alternatives)) stop("primary_label must be a unique nonempty string.")
  if (!is.null(primary_justification) && (!is.character(primary_justification) || length(primary_justification) != 1L ||
      is.na(primary_justification) || !nzchar(trimws(primary_justification)))) stop("primary_justification must be a nonempty string.")
  if (!es_type %in% c("SMD", "COR", "ZCOR", "OR", "RR"))
    stop("Supported metrics are SMD, COR, ZCOR, OR and RR; other metrics require custom analysis.")
  if (!is.null(fitting_scale) && es_type != "COR")
    stop("fitting_scale applies only to es_type = \"COR\": other effect sizes have one fitting scale.", call. = FALSE)
  if (is.null(fitting_scale)) fitting_scale <- "z"
  if (!is.character(fitting_scale) || length(fitting_scale) != 1L || !fitting_scale %in% c("z", "r"))
    stop("fitting_scale must be \"z\" (Fisher's z, the default) or \"r\".", call. = FALSE)
  derived <- character()
  count_cells <- NULL
  count_N_mismatches <- NA_integer_
  if (!is.null(counts)) {
    if (!es_type %in% c("OR", "RR")) stop("counts are used only for es_type OR or RR.")
    if (!is.null(es_field) || !is.null(variance) || !is.null(se) || !is.null(variance_scale))
      stop("With counts, leave es_field, variance, se and variance_scale empty: the effects are computed from the counts.")
    double_zero <- match.arg(double_zero)
    counts <- metaUI_check_counts(counts, data)
    count_cells <- metaUI_count_effects(data, counts, es_type)
    data$metaUI_input_yi <- count_cells$yi
    data$metaUI_input_vi <- count_cells$vi
    es_field <- "metaUI_input_yi"; variance <- "metaUI_input_vi"; variance_scale <- "log"
    derived <- c(derived, paste0("log ", if (es_type == "OR") "odds" else "risk", " ratio and variance from 2x2 counts with metafor::escalc(measure = \"", es_type,
      "\"): 0.5 added to every cell of tables with a zero cell; tables with no events (or only events) in both groups ", if (double_zero == "keep") "kept" else "excluded"))
    if (is.null(sample_size)) {
      data$metaUI_input_N <- count_cells$total
      sample_size <- "metaUI_input_N"
      derived <- c(derived, "N = total of the 2x2 counts")
    } else if (is.numeric(data[[sample_size]])) {
      differs <- which(is.finite(data[[sample_size]]) & is.finite(count_cells$total) & abs(data[[sample_size]] - count_cells$total) > 1e-8)
      if (length(differs)) warning("Sample size (", sample_size, ") differs from the total of the 2x2 counts in ", length(differs),
        if (length(differs) == 1L) " row" else " rows", " (rows ", paste(utils::head(differs, 10), collapse = ", "), if (length(differs) > 10L) ", ..." else "",
        "). Check whether N counts the same people; leave sample_size empty to use the count total.", call. = FALSE)
      count_N_mismatches <- length(differs)
    }
  } else if (!missing(double_zero)) stop("double_zero applies only with counts.")
  if (is.null(es_field)) stop("Supply es_field, or counts for OR and RR.")
  # Each input scale has one valid variance scale. A stated one is checked against es_type and
  # confirms the scale, which silences the plausibility check for correlations below.
  scale_stated <- !is.null(variance_scale) && is.null(counts)
  if (is.null(variance_scale)) variance_scale <- c(SMD = "SMD", COR = "r", ZCOR = "z", OR = "log", RR = "log")[[es_type]]
  if (es_type %in% c("OR", "RR") && !identical(variance_scale, "log"))
    stop(es_type, " takes log ratios with log-scale variances (as metafor::escalc returns them): leave variance_scale empty or set it to 'log', or supply 2x2 counts.")
  if (es_type == "COR" && !identical(variance_scale, "r"))
    stop("COR takes r-scale variances: leave variance_scale empty or set it to 'r'. For Fisher's z effects and variances, use es_type = 'ZCOR'.")
  if (es_type == "ZCOR" && !identical(variance_scale, "z"))
    stop("ZCOR takes Fisher's z variances: leave variance_scale empty or set it to 'z'. For correlations with r-scale variances, use es_type = 'COR'.")
  if (es_type == "SMD" && !is.null(variance_scale) && variance_scale != "SMD")
    stop("SMD requires SMD-scale variance.")
  if (is.null(variance) && is.null(se)) stop("Supply variance or se on the declared input scale.")
  mappings <- c(study_label, es_field, se, pvalue, sample_size, variance, filters, es_id, unname(counts))
  if (any(!mappings %in% names(data))) stop("Mapped column not found: ", paste(setdiff(mappings, names(data)), collapse = ", "))
  if (anyDuplicated(mappings)) stop("Column mappings must be distinct.")
  original_rows <- seq_len(nrow(data))
  effect_ids_input <- if (is.null(es_id)) original_rows else data[[es_id]]
  labels_input <- NULL
  if (!is.na(es_label)) {
    if (!es_label %in% names(data)) stop("Mapped label column not found: ", es_label)
    labels_input <- data[[es_label]]
  }
  article_input <- NULL
  if (!is.na(article_label)) {
    if (!article_label %in% names(data)) stop("Mapped article label column not found: ", article_label)
    article_input <- data[[article_label]]
  }
  if (!is.na(url) && !url %in% names(data)) stop("Mapped URL column not found: ", url)
  if (!is.na(url) && url %in% mappings) stop("Column mappings must be distinct; the URL column is also mapped elsewhere.")
  if (is.null(se)) {
    data$metaUI_input_se <- sqrt(data[[variance]])
    se <- "metaUI_input_se"
    derived <- c(derived, "SE = sqrt(supplied variance)")
  }
  if (is.null(variance)) {
    data$metaUI_input_variance <- data[[se]]^2
    variance <- "metaUI_input_variance"
    derived <- c(derived, "variance = supplied SE^2")
  }
  for (field in c(es_field, se, variance, pvalue, sample_size))
    if (!is.numeric(data[[field]])) stop("Numeric input required: ", field)
  scale_check <- if (es_type %in% c("COR", "ZCOR"))
    metaUI_check_correlation_variances(data[[es_field]], data[[variance]], if (!is.null(sample_size)) data[[sample_size]], es_type, warn = !scale_stated)
  if (is.null(pvalue)) { data$metaUI_input_p <- NA_real_; pvalue <- "metaUI_input_p" }
  if (is.null(sample_size)) { data$metaUI_input_N <- NA_real_; sample_size <- "metaUI_input_N" }
  consistent <- is.finite(data[[se]]) & is.finite(data[[variance]])
  if (any(abs(data[[se]][consistent]^2 - data[[variance]][consistent]) >
          1e-6 * pmax(abs(data[[variance]][consistent]), data[[se]][consistent]^2)))
    stop("SE and variance disagree on the declared input scale.")
  if (any(!categorical_filters %in% filters)) stop("categorical_filters must name mapped filter columns.")
  for (field in categorical_filters)
    if (!is.character(data[[field]]) && !is.logical(data[[field]]) && !is.factor(data[[field]])) stop("Categorical conversion requires text, logical, or factor input: ", field)
  # Text and logical filters become categories without being named in categorical_filters.
  text_filters <- unname(filters[vapply(filters, function(f) is.character(data[[f]]) || is.logical(data[[f]]), logical(1))])
  automatic <- setdiff(text_filters, categorical_filters)
  if (length(automatic)) message("Text filter columns used as categories, in alphabetical order: ", paste(automatic, collapse = ", "),
    ". To set another order, make them factors before prepare_data().")
  for (field in union(categorical_filters, text_filters)) {
    data[[field]] <- factor(data[[field]], levels = sort(unique(as.character(data[[field]][!is.na(data[[field]])])), method = "radix"))
    derived <- c(derived, paste0(if (field %in% categorical_filters) "Explicit" else "Text", " categorical filter: ", field, " (radix-sorted levels)"))
  }
  for (i in seq_along(filters)) {
    if(!is.factor(data[[filters[i]]]) && !is.numeric(data[[filters[i]]]))
      stop("All filters/moderators must be text, factors or numeric. This check failed first for ", filters[i], ".")
  }

  if (!is.null(names(filters))) {
    filter_names <- names(filters) %>%
      dplyr::na_if("") %>%
      dplyr::coalesce(filters) %>%
      setNames(filters)
    names(filters) <- NULL
  } else {
    filter_names <- filters %>% setNames(filters)
  }
  if (length(filters)) metaUI_check_filter_columns(paste0("metaUI__filter_", filter_names), data[filters])

  # Under na.rm = TRUE, a row missing any filter, p-value or N it was given counts as incomplete;
  # this is recorded before categorical NAs become "(Missing)". Unmapped columns do not count.
  missing_mapped <- if (length(c(filters, supplied_pn))) !stats::complete.cases(data[c(filters, supplied_pn)]) else rep(FALSE, nrow(data))

  # Set NA level for categorical filters ...
  for (i in seq_along(filters)) {
    if(is.factor(data[[filters[i]]])) {
      data[[filters[i]]] <- na_to_level(data[[filters[i]]], "(Missing)")
      # ... if there are any NA
      if (!keep_missing_level) {
        data[[filters[i]]] <- droplevels(data[[filters[i]]])
      }
    }
  }

  # Arrange the filters
  arrange_filters <- match.arg(arrange_filters)
  if (!arrange_filters == "leave") {
    if (arrange_filters == "alphabetical") {
      filters <- filters[order(filter_names[filters], method = "radix")]
    }
    data <- data %>% dplyr::select(dplyr::all_of(filters), dplyr::everything())
  }

  # Rename the fields
  data <- data %>%
    dplyr::rename(
      "metaUI__study_id" = !!rlang::sym(study_label), "metaUI__effect_size" = !!rlang::sym(es_field),
      "metaUI__se" = !!rlang::sym(se),
      "metaUI__pvalue" = !!rlang::sym(pvalue),
      "metaUI__N" = !!rlang::sym(sample_size), "metaUI__variance" = !!rlang::sym(variance)
    ) %>%
    dplyr::rename_with(~ if (length(.x)) paste0("metaUI__filter_", filter_names[.x]) else character(), .cols = dplyr::all_of(filters)) %>%
    dplyr::mutate(metaUI__es_type = !!es_type)
  # Counts keep stable names, so that an uploaded workbook can recompute the effects from them.
  if (!is.null(counts)) data <- dplyr::rename(data, !!!rlang::syms(stats::setNames(unname(counts), paste0("metaUI__", names(counts)))))

  if (!is.na(url)) {
    data <- data %>%
      dplyr::rename("metaUI__url" = !!rlang::sym(url)) %>%
      dplyr::mutate(metaUI__url = {
        raw <- as.character(.data$metaUI__url)
        u <- sub("^doi:\\s*", "", trimws(raw), ignore.case = TRUE)
        u <- sub("^(https?)://", "\\L\\1://", u, ignore.case = TRUE, perl = TRUE)
        ifelse(!is.na(u) & grepl("^10\\.", u), paste0("https://doi.org/", u),
          ifelse(!is.na(u) & grepl("^https?://", u), u, raw))
      })
  }
  if (!is.na(article_label)) {
    # The article label may share a column already renamed above, such as the study label.
    if (article_label %in% names(data) && !startsWith(article_label, "metaUI__")) data[[article_label]] <- NULL
    data$metaUI__article_label <- article_input
  }

  if (!is.na(es_label)) {
    # A display label may share the study/ID column already renamed above.
    if (es_label %in% names(data) && !startsWith(es_label, "metaUI__")) data[[es_label]] <- NULL
    data$metaUI__es_label <- labels_input
    data <- tibble::as_tibble(data) # as the other branch returns, so the result is always a tibble
  } else {
    data <- data %>%
      dplyr::group_by(.data$metaUI__study_id) %>%
      dplyr::mutate(metaUI__es_label = dplyr::row_number()) %>%
      dplyr::ungroup()
  }
  # Labels are presentation only: equal labels/values must not collapse effects.
  if (is.null(es_id)) {
    data$metaUI__effect_id <- original_rows
    derived <- c(derived, "effect ID = original input row (labels are not IDs)")
  } else {
    ids <- effect_ids_input
    if (anyNA(ids) || any(trimws(as.character(ids)) == "") ||
        anyDuplicated(data.frame(study = data$metaUI__study_id, id = ids)))
      stop("Effect IDs must be nonmissing and unique within study.")
    data$metaUI__effect_id <- ids
  }
  reason <- rep("", nrow(data))
  add_reason <- function(bad, text) {
    reason[bad] <<- ifelse(reason[bad] == "", text, paste(reason[bad], text, sep = "; "))
  }
  # The most basic reason comes first (About names only the first): counts before the effect, variance
  # and SE derived from them. Reasons contain no "; ".
  add_reason(is.na(data$metaUI__study_id) | trimws(as.character(data$metaUI__study_id)) == "", "missing study ID")
  if (!is.null(count_cells)) add_reason(count_cells$invalid, "missing, negative, fractional or impossible counts, or a group with no participants")
  if (!is.null(count_cells) && double_zero == "exclude") add_reason(count_cells$double_zero, "no events (or only events) in both groups (double_zero = \"exclude\")")
  add_reason(!is.finite(data$metaUI__effect_size), "nonfinite effect")
  add_reason(!is.finite(data$metaUI__variance) | data$metaUI__variance <= 0, "invalid variance")
  add_reason(!is.finite(data$metaUI__se) | data$metaUI__se <= 0, "invalid SE")
  if (es_type == "COR") {
    r <- data$metaUI__effect_size
    add_reason(is.finite(r) & abs(r) > 1, "COR outside [-1, 1]")
    if (fitting_scale == "z") add_reason(is.finite(r) & abs(r) == 1, "COR of -1 or 1 (infinite Fisher z)")
  }
  if (!(na.rm[1] %in% c("es_related", FALSE, TRUE))) stop('`na.rm` must be TRUE, FALSE or "es_related"')
  if (identical(na.rm, FALSE) && any(reason != "")) stop("Invalid required model inputs; use na.rm = 'es_related' to exclude with a report.")
  if (identical(na.rm, TRUE)) add_reason(missing_mapped, "missing filter, p-value or N")
  exclusions <- data.frame(row = original_rows[reason != ""], reason = reason[reason != ""])
  data <- data[reason == "", , drop = FALSE]
  if (!nrow(data)) stop("No eligible rows remain.")
  # Levels, including "(Missing)", that only excluded rows had.
  if (!keep_missing_level) for (field in grep("^metaUI__filter_", names(data), value = TRUE))
    if (is.factor(data[[field]])) data[[field]] <- droplevels(data[[field]])
  data$metaUI__input_effect <- data$metaUI__effect_size
  data$metaUI__input_variance <- data$metaUI__variance
  data$metaUI__display_scale <- c(SMD = "SMD", COR = "r", ZCOR = "r", OR = "OR", RR = "RR")[[es_type]]
  if (es_type == "COR" && fitting_scale == "r") derived <- c(derived, "correlations fitted on the r scale as supplied (fitting_scale = \"r\"); bias analyses use z = atanh(r), var(z) = var(r)/(1-r^2)^2")
  if (es_type == "COR" && fitting_scale == "z") {
    # Delta-method propagation of supplied r variance; not the N-based 1/(N-3) rule.
    data$metaUI__variance <- data$metaUI__variance / (1 - data$metaUI__effect_size^2)^2
    data$metaUI__effect_size <- atanh(data$metaUI__effect_size)
    data$metaUI__se <- sqrt(data$metaUI__variance)
    data$metaUI__es_type <- "ZCOR"
    derived <- c(derived, "z = atanh(r); var(z) = var(r)/(1-r^2)^2 (delta method)")
  }
  data$metaUI__direction <- direction
  z <- as.numeric(scale(data$metaUI__effect_size))
  if (all(is.na(z))) z <- rep(0, nrow(data))
  data$metaUI__es_z <- z
  invalid_p <- !is.na(data$metaUI__pvalue) & (!is.finite(data$metaUI__pvalue) | data$metaUI__pvalue < 0 | data$metaUI__pvalue > 1)
  invalid_n <- !is.na(data$metaUI__N) & (!is.finite(data$metaUI__N) | data$metaUI__N <= 0)
  data$metaUI__pvalue[invalid_p] <- NA_real_
  data$metaUI__N[invalid_n] <- NA_real_
  attr(data, "metaUI_validation") <- list(
    # Effects computed from counts have no source column of their own; derivations record how.
    source = source, mapping = list(study = study_label, effect = if (is.null(counts)) es_field,
      variance = if (variance %in% c("metaUI_input_variance", "metaUI_input_vi")) NULL else variance,
      SE = if (se == "metaUI_input_se") NULL else se,
      effect_id = es_id, label = es_label, p = if (pvalue == "metaUI_input_p") NULL else pvalue,
      N = if (sample_size == "metaUI_input_N") NULL else sample_size, filters = filters, counts = counts,
      double_zero = if (!is.null(counts)) double_zero),
    input_rows = length(original_rows), retained_rows = nrow(data), exclusions = exclusions,
    input_scale = es_type, variance_scale = list(scale = variance_scale, source = if (scale_stated) "stated by the authors" else if (!is.null(counts)) "computed from counts" else "implied by es_type",
      check = scale_check), fitting_scale = data$metaUI__es_type[1],
    display_scale = data$metaUI__display_scale[1], direction = direction, derivations = derived,
    optional_inputs = list(missing_p = sum(is.na(data$metaUI__pvalue)), missing_N = sum(is.na(data$metaUI__N)),
                           invalid_p = sum(invalid_p), invalid_N = sum(invalid_n), N_differs_from_counts = count_N_mismatches))
  specs <- lapply(seq_along(alternatives), function(i) {
    spec <- alternatives[[i]]
    required <- c("es_field", "es_type", "justification")
    allowed <- c(required, "variance", "se", "variance_scale")
    if (!is.list(spec) || !all(required %in% names(spec)) ||
        length(setdiff(names(spec), allowed)) ||
        !any(c("variance", "se") %in% names(spec)) ||
        !is.character(spec$justification) || length(spec$justification) != 1L || is.na(spec$justification) || !nzchar(trimws(spec$justification)))
      stop("Alternative must declare effect, variance/SE, scale and justification: ", names(alternatives)[i])
    args <- alternative_base
    args$se <- NULL; args$variance <- NULL; args$variance_scale <- NULL; args$counts <- NULL; args$double_zero <- NULL
    if (identical(spec$es_type, "COR")) args$fitting_scale <- fitting_scale
    for (key in setdiff(names(spec), "justification")) args[[key]] <- spec[[key]]
    kept <- raw_data[original_rows[reason == ""], , drop = FALSE]
    args$na.rm <- FALSE
    if (is.null(es_id)) {
      kept$metaUI_original_effect_id <- original_rows[reason == ""]
      args$es_id <- "metaUI_original_effect_id"
    }
    alt <- tryCatch(withCallingHandlers(suppressMessages(do.call(prepare_data, c(list(data = kept), args))),
      warning = function(w) { warning("Alternative ", names(alternatives)[i], ": ", conditionMessage(w), call. = FALSE); invokeRestart("muffleWarning") }), error = function(e)
      stop("Alternative ", names(alternatives)[i], " is invalid for retained effects (original rows ",
        paste(original_rows[reason == ""], collapse = ", "), "): ", conditionMessage(e)))
    if (!identical(as.character(alt$metaUI__study_id), as.character(data$metaUI__study_id)) ||
        !identical(as.character(alt$metaUI__effect_id), as.character(data$metaUI__effect_id)))
      stop("Alternative computations must retain exactly the same effects: ", names(alternatives)[i])
    if (!identical(alt$metaUI__es_type[1], data$metaUI__es_type[1]))
      stop("Alternative computations must use the same fitting scale: ", names(alternatives)[i])
    prefix <- paste0("metaUI__alt_", i, "_")
    columns <- setNames(paste0(prefix, c("input_effect", "input_variance", "fit_effect", "fit_variance")),
      c("input_effect", "input_variance", "fit_effect", "fit_variance"))
    data[[columns[["input_effect"]]]] <<- alt$metaUI__input_effect
    data[[columns[["input_variance"]]]] <<- alt$metaUI__input_variance
    data[[columns[["fit_effect"]]]] <<- alt$metaUI__effect_size
    data[[columns[["fit_variance"]]]] <<- alt$metaUI__variance
    c(list(id = paste0("alt", i), name = names(alternatives)[i],
      justification = spec$justification, input_scale = spec$es_type,
      mapping = spec[setdiff(names(spec), "justification")]), as.list(columns))
  })
  if (length(specs)) {
    attr(data, "metaUI_validation")$primary_label <- primary_label
    attr(data, "metaUI_validation")$primary_justification <- primary_justification
    attr(data, "metaUI_primary_label") <- primary_label
    attr(data, "metaUI_validation")$alternatives <- specs
    attr(data, "metaUI_alternatives") <- specs
    attr(data, "metaUI_input_scale") <- es_type
    metaUI_validate_alternatives(data, specs)
  }
  # Fingerprint after alternative columns are added, so they are covered too.
  attr(data, "metaUI_validation")$fingerprint <- metaUI_data_fingerprint(data)
  if (nrow(exclusions)) {
    unit <- sum(grepl("infinite Fisher z", exclusions$reason, fixed = TRUE))
    warning(nrow(exclusions), " rows excluded; see attr(data, 'metaUI_validation')$exclusions.",
      if (unit) paste0(" ", unit, if (unit == 1L) " is a correlation" else " are correlations", " of exactly -1 or 1, whose Fisher z is infinite;",
        " fitting_scale = \"r\" keeps ", if (unit == 1L) "it" else "them", " and fits the correlations without transformation."), call. = FALSE)
  }
  data
}

# Content hash of the prepared columns, independent of row names and attributes.
metaUI_data_fingerprint <- function(data, method = "radix") {
  nms <- names(data)
  ord <- if (identical(method, "radix")) order(enc2utf8(nms), method = "radix") else order(nms, method = method)
  columns <- lapply(as.list(data)[ord], function(x) as.vector(x))
  path <- tempfile(); on.exit(unlink(path))
  writeBin(serialize(columns, NULL, version = 2), path)
  unname(tools::md5sum(path))
}

# Older tutorials read inst/extdata/barroso2021.csv. That file is now a stub
# whose single row explains the removal, so stop with that message.
check_removed_example <- function(data) {
  if (is.data.frame(data) && identical(names(data), c("metaUI_removed_dataset", "message")) &&
      nrow(data) == 1L && identical(as.character(data$metaUI_removed_dataset), "barroso2021"))
    stop(as.character(data$message[1]), call. = FALSE)
  invisible(data)
}


# Recode missing values (and an explicit NA level) to a named last level
na_to_level <- function(f, level) {
  if (anyNA(levels(f))) levels(f)[is.na(levels(f))] <- level
  if (!level %in% levels(f)) levels(f) <- c(levels(f), level)
  f[is.na(f)] <- level
  f
}

# Text exported from reference managers or web pages often keeps HTML escapes, which
# apps would show verbatim ("Smith &amp; Lee"). Decodes them in text and factor
# columns and reports the columns changed.
decode_text_entities <- function(data) {
  changed <- character()
  for (name in names(data)) {
    x <- data[[name]]
    if (!is.character(x) && !is.factor(x)) next
    values <- if (is.factor(x)) levels(x) else x
    decoded <- metaUI_decode_entities(values)
    if (identical(decoded, values)) next
    if (is.factor(x)) levels(x) <- decoded else x <- decoded
    data[[name]] <- x
    changed <- c(changed, name)
  }
  if (length(changed)) message("Decoded HTML escapes such as '&amp;' in: ", paste(changed, collapse = ", "), ".")
  data
}


# Filter labels become column names, Shiny IDs and model-formula terms, so they must be distinct
# after IDs are made safe, and free of backticks. A numeric filter needs a value to give its slider a range.
metaUI_check_filter_columns <- function(cols, values = NULL) {
  if (!length(cols)) return(invisible(TRUE))
  labels <- sub("^metaUI__filter_", "", cols)
  if (anyDuplicated(labels)) stop("Filter labels must be distinct; repeated: ", paste(unique(labels[duplicated(labels)]), collapse = ", "), ".")
  if (any(grepl("`", labels, fixed = TRUE))) stop("Filter labels cannot contain backticks: ", paste(labels[grepl("`", labels, fixed = TRUE)], collapse = ", "), ".")
  ids <- metaUI_filter_id(cols)
  clash <- ids %in% ids[duplicated(ids)]
  if (any(clash)) stop("These filter labels differ only in spaces or symbols, which the app cannot tell apart: ",
    paste0("\"", labels[clash], "\"", collapse = ", "), ". Rename one of them.")
  if (!is.null(values)) for (i in seq_along(cols)) {
    x <- values[[i]]
    if (!is.numeric(x)) next
    # Numeric filters also own a checkbox, even if only an upload introduces NAs.
    other <- match(paste0(ids[i], "_include_NA"), ids)
    if (!is.na(other)) stop('Filter "', labels[other], '" conflicts with the missing-value checkbox for "',
      labels[i], '". Rename one of the filters.', call. = FALSE)
    if (!any(is.finite(x))) stop("Numeric filter \"", labels[i], "\" has no values. Leave it out until it is coded.")
  }
  invisible(TRUE)
}

# Count columns for OR and RR: ai and ci with n1i and n2i (group totals) or bi and di (non-events).
metaUI_check_counts <- function(counts, data) {
  if (!is.character(counts) || is.null(names(counts)) || anyDuplicated(names(counts)) ||
      !(setequal(names(counts), c("ai", "ci", "n1i", "n2i")) || setequal(names(counts), c("ai", "bi", "ci", "di"))))
    stop("counts must name columns as c(ai = , n1i = , ci = , n2i = ) (events and totals per group) or c(ai = , bi = , ci = , di = ) (events and non-events).")
  if (any(!counts %in% names(data))) stop("Count column not found: ", paste(setdiff(counts, names(data)), collapse = ", "))
  for (col in counts) if (!is.numeric(data[[col]])) stop("Numeric input required: ", col)
  counts[intersect(c("ai", "bi", "n1i", "ci", "di", "n2i"), names(counts))]
}

# Do correlation variances look like the declared scale? r-scale variances are close to
# (1 - r^2)^2 / (N - 1) and Fisher's z variances to 1 / (N - 3). The two differ only for larger
# correlations, which is also where a mix-up matters, so only rows where they differ by at
# least 10% are compared. Returns the check for the validation record.
metaUI_check_correlation_variances <- function(effect, variance, N, es_type, warn = TRUE, min_rows = 3L) {
  r <- if (es_type == "ZCOR") tanh(effect) else effect
  mapped <- !is.null(N)
  if (!mapped) N <- rep(NA_real_, length(effect))
  has_N <- is.finite(N) & N > 3
  usable <- has_N & is.finite(r) & abs(r) < 1 & is.finite(variance) & variance > 0
  v_r <- (1 - r^2)^2 / (N - 1)
  v_z <- 1 / (N - 3)
  informative <- usable & abs(log(v_r / v_z)) >= log(1.1)
  declared <- if (es_type == "COR") "r" else "z"
  other_closer <- if (es_type == "COR") abs(log(variance / v_z)) < abs(log(variance / v_r)) else abs(log(variance / v_r)) < abs(log(variance / v_z))
  n_other <- sum(other_closer[informative])
  n_checked <- sum(informative)
  no_N <- sum(!has_N)
  scales <- c(r = "the r scale, (1 - r\u00b2)\u00b2/(N - 1)", z = "Fisher's z scale, 1/(N - 3)")
  confirm <- paste0("confirm the scale with variance_scale = \"", declared, "\"")
  status <- if (all(!has_N)) "not checked: no sample sizes"
    else if (n_checked < min_rows && no_N > 0) "not checked: too few rows with sample sizes"
    else if (n_checked == 0L) "not needed: correlations too small for the scales to differ by 10%"
    else if (n_checked < min_rows) paste0("insufficient: only ", n_checked, " row", if (n_checked == 1L) "" else "s", " where the scales differ by 10% or more")
    else if (n_other > n_checked / 2) paste0("variances look like the ", if (declared == "r") "z" else "r", " scale")
    else paste0("variances consistent with the ", declared, " scale")
  if (warn && startsWith(status, "not checked")) {
    warning(if (!mapped) "Sample sizes are not mapped" else if (all(!has_N)) "No row has a sample size above 3" else paste0(no_N, " of ", length(effect), " rows have no sample size above 3, too many"),
      ", so metaUI cannot check that the variances are on ", scales[[declared]], ", rather than ", scales[[setdiff(c("r", "z"), declared)]],
      ". Map sample_size, or ", confirm, ".", call. = FALSE)
  } else if (warn && startsWith(status, "variances look like")) {
    fix <- if (declared == "r")
      "metaUI converts r-scale variances to Fisher's z, so z-scale variances would be converted twice, overstating the uncertainty of larger correlations. If the variances are on the z scale, supply Fisher's z effects (atanh(r)) with es_type = \"ZCOR\". "
      else "If the variances are on the r scale, supply the correlations with es_type = \"COR\", which converts them to Fisher's z. "
    warning("The variances of ", n_other, " of ", n_checked, " checkable correlations are closer to ", scales[[setdiff(c("r", "z"), declared)]],
      " than to ", scales[[declared]], ". ", fix, "If the variances are right as they are (for example, corrected for attenuation), ", confirm, ".", call. = FALSE)
  }
  list(status = status, rows_compared = n_checked, closer_to_other_scale = n_other, rows_without_N = no_N)
}
