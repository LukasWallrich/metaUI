#' Build an app from a JSON file
#'
#' Start with the bundled `examples/tiny.json`. Set `data` to your CSV file,
#' `mapping` to your column names and analysis settings, `dataset_name` to the
#' app title, and `output` to the app folder. Relative paths start in the
#' JSON file's folder or, for a named list, the working directory.
#' See `examples/config.schema.json` for all accepted fields. Building the
#' app does not launch or publish it.
#'
#' `study_info` is either the path to a CSV of study details or a lookup object,
#' `{"cache": "study-metadata.csv", "abstracts": "open_licence", "openalex": true}`,
#' which runs [fetch_study_metadata()] on the mapped `url` column and writes its result
#' to the cache CSV. Only the cache path is required. Cached matches are reused.
#' The generated app reads study details locally. A static export also needs
#' network access to fetch the browser runtime and packages.
#' @param config Path to JSON, or a named list with the same schema.
#' @param overwrite Replace generated files in a nonempty output folder, including edited ones, as in
#'   [generate_shiny()]. Unrelated files are retained. Checked before any lookup.
#' @details
#' Set the optional `static_folder` string to generate a static shinylive site
#' in one step, using the same semantics as [generate_shiny()]. The `output`
#' folder retains the editable app. With `overwrite = TRUE`, the existing static
#' site folder is deleted entirely and rewritten, including unrelated files.
#' Keep hand edits in the editable app folder and use [export_static()] after
#' editing; regenerating the app replaces edits to its generated files.
#' @return Invisibly, the static site directory when static_folder is supplied;
#'   otherwise the generated app directory.
#' @examplesIf metaUI:::metaUI_app_ready()
#' root <- tempfile("metaui-build-")
#' dir.create(root)
#' file.copy(
#'   system.file("examples", c("tiny.csv", "tiny.json"), package = "metaUI"),
#'   root
#' )
#' \donttest{
#' build_app(file.path(root, "tiny.json"))
#' }
#' unlink(root, recursive = TRUE)
#' @export
build_app <- function(config, overwrite = FALSE) {
  base <- getwd()
  if (is.character(config) && length(config) == 1L) {
    base <- dirname(normalizePath(config, mustWork = TRUE))
    config <- jsonlite::fromJSON(config, simplifyVector = FALSE)
  }
  if (!is.list(config) || is.null(names(config))) stop("Configuration must be a named list or JSON file.")
  allowed <- c("schema_version", "data", "mapping", "dataset_name", "eff_size_type_label", "filter_popups", "output", "primary_model", "options", "about", "bayesian", "design", "study_info", "static_folder", "forestmap")
  unknown <- setdiff(names(config), allowed)
  if (length(unknown)) stop("Unknown configuration fields: ", paste(unknown, collapse = ", "))
  if (length(config$schema_version) != 1L || !is.numeric(config$schema_version) || !config$schema_version %in% c(1, 2)) stop("schema_version must be 1 or 2")
  if (config$schema_version == 1) {
    fields <- c(intersect(names(config), c("bayesian", "study_info", "forestmap")),
      intersect(names(config$mapping), c("alternatives", "primary_label", "primary_justification", "counts", "double_zero")))
    if (length(fields)) stop("Set schema_version to 2 to use ", paste(fields, collapse = ", "), ".")
  }
  for (key in c("data", "dataset_name", "output"))
    if (!is.character(config[[key]]) || length(config[[key]]) != 1L || !nzchar(config[[key]])) stop("Required scalar string: ", key)
  if (!is.null(config$eff_size_type_label) &&
      (!is.character(config$eff_size_type_label) || length(config$eff_size_type_label) != 1L ||
       is.na(config$eff_size_type_label) || !nzchar(trimws(config$eff_size_type_label))))
    stop("eff_size_type_label must be a nonempty scalar string.")
  if (!is.null(config$filter_popups) &&
      (!is.list(config$filter_popups) ||
       (length(config$filter_popups) && (is.null(names(config$filter_popups)) || anyNA(names(config$filter_popups)) ||
         any(!nzchar(names(config$filter_popups))) || anyDuplicated(names(config$filter_popups)) ||
         !all(vapply(config$filter_popups, function(x) is.character(x) && length(x) == 1L && !is.na(x), logical(1)))))))
    stop("filter_popups must be an object mapping filter labels to help strings.")
  if ("static_folder" %in% names(config) &&
      (!is.character(config$static_folder) || length(config$static_folder) != 1L ||
       is.na(config$static_folder) || !nzchar(config$static_folder)))
    stop("static_folder must be a nonempty scalar string.")
  info <- config$study_info
  scalar <- function(x, check) length(x) == 1L && check(x) && !is.na(x)
  if (!is.null(info) && !(scalar(info, is.character) && nzchar(info))) {
    if (!is.list(info) || is.null(names(info)) || length(setdiff(names(info), c("cache", "abstracts", "openalex"))) ||
        !scalar(info$cache, is.character) || !nzchar(info$cache) ||
        (!is.null(info$abstracts) && !(scalar(info$abstracts, is.character) && info$abstracts %in% c("open_licence", "exclude_nc", "none", "all"))) ||
        (!is.null(info$openalex) && !scalar(info$openalex, is.logical)))
      stop("study_info must be a CSV path or a lookup object {\"cache\": path, \"abstracts\": \"open_licence\"|\"exclude_nc\"|\"none\"|\"all\", \"openalex\": true|false}")
  }
  resolve <- function(path) if (grepl("^(/|[A-Za-z]:|\\\\)", path)) path else file.path(base, path)
  if (!isTRUE(overwrite) && !isFALSE(overwrite)) stop("overwrite must be TRUE or FALSE")
  output <- resolve(config$output)
  metaUI_check_destination(output, overwrite, flag = "build_app(..., overwrite = TRUE)")
  if (!is.null(config$static_folder)) {
    site <- resolve(config$static_folder)
    validate_static_folder(site, output, overwrite)
  }
  mapping <- config$mapping
  if (!is.list(mapping) || is.null(names(mapping))) stop("mapping must be an object")
  allowed_mapping <- setdiff(names(formals(prepare_data)), "data")
  if (length(setdiff(names(mapping), allowed_mapping))) stop("Unknown mapping fields")
  if (!all(c("study_label", "es_type", "direction") %in% names(mapping)) || (is.null(mapping$es_field) && is.null(mapping$counts)))
    stop("Mapping requires study_label, es_type, direction, and es_field or counts")
  # A counts object, such as {"ai": "a", "n1i": "n1", ...}, becomes the named vector prepare_data() expects.
  if (!is.null(mapping$counts)) {
    if (!(is.list(mapping$counts) || is.character(mapping$counts)) || is.null(names(mapping$counts)) || !all(vapply(mapping$counts, function(x) is.character(x) && length(x) == 1L, logical(1))))
      stop("counts must be an object mapping ai, ci and n1i, n2i (or bi, di) to column names")
    if (!length(mapping$counts)) stop("counts must not be empty: map ai, ci and n1i, n2i (or bi, di) to column names")
    mapping$counts <- unlist(mapping$counts)
  }
  if (!is.null(mapping$filters)) mapping$filters <- unlist(mapping$filters)
  if (!is.null(mapping$categorical_filters)) mapping$categorical_filters <- unlist(mapping$categorical_filters)
  dataset <- do.call(prepare_data, c(list(data = resolve(config$data)), mapping))
  opts <- config$options
  if (!is.null(opts) && (!is.list(opts) || (length(opts) && (is.null(names(opts)) || any(!nzchar(names(opts))))) || length(setdiff(names(opts), c("correlation_dependent", "aggregation_method", "max_forest_plot_rows", "selection_list_threshold", "shiny_theme", "fit_cache_entries", "opening_results", "prediction_level", "intro", "primary_note"))))) stop("Invalid options fields")
  if (!is.null(opts$intro) && (!is.character(opts$intro) || length(opts$intro) != 1L)) stop("options.intro must be one string of HTML.")
  if (!is.null(config$primary_model) && (!is.character(config$primary_model) || length(config$primary_model) != 1L))
    stop("primary_model must be one model name")
  about <- config$about
  if (!is.null(about) && (!is.list(about) || (length(about) && (is.null(names(about)) || any(!nzchar(names(about))))) || length(setdiff(names(about), c("date", "citation", "osf_link", "contact"))))) stop("Invalid about fields")
  do.call(generate_shiny, c(list(dataset = dataset, dataset_name = config$dataset_name,
                                eff_size_type_label = if (is.null(config$eff_size_type_label)) NA else config$eff_size_type_label,
                                filter_popups = if (is.null(config$filter_popups)) list() else config$filter_popups,
                                save_to_folder = output, launch_app = FALSE, overwrite = overwrite,
                                static_folder = if (is.null(config$static_folder)) NULL else resolve(config$static_folder),
                                primary_model = config$primary_model,
                                bayesian = config$bayesian, forestmap = config$forestmap, design = config$design,
                                study_info = if (is.null(info)) NULL else if (is.character(info)) resolve(info) else
                                  fetch_study_metadata(dataset, cache = resolve(info$cache),
                                    abstracts = if (is.null(info$abstracts)) "open_licence" else info$abstracts,
                                    openalex = !isFALSE(info$openalex)), options = if (is.null(config$options)) list() else config$options), about))
}
