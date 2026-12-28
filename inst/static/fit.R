# Run inside the exported webR engine. Use the server's selection and
# ordinary fit key. No saved HTML, moderators or native fits cross over.
static_fit_summary <- function() {
  source("global.R")
  stopifnot(metaUI_slim_runtime, metaUI_models_builtin_only(models_to_run))
  defaults <- static_default_inputs(globalenv())
  attr(defaults, "z_slider") <- NULL
  capture <- new.env()
  shiny::testServer(server, {
    do.call(session$setInputs, defaults)
    capture$df <- df_reactive()
  })
  df <- capture$df
  key <- list(data_hash = metaUI_df_hash(df), models = models_to_run,
    correlation = correlation_dependent, aggregation = aggregation_method[1])
  value <- metaUI_fit_models(df, key$models, key$correlation, key$aggregation, prediction_level)
  if (any(value$table$status == "failed")) return(FALSE)
  value$precomputed <- TRUE
  value$calculation_seconds <- sum(value$table$fit_seconds)
  saved <- list(files = metaUI_opening_files("."), ui = unname(tools::md5sum("ui.R")),
    fit = list(key = key, value = value, core_hash = key$data_hash),
    web_packages = metaUI_web_versions(loadedNamespaces()))
  saveRDS(saved, "metaui-web-fit.rds")
  TRUE
}
