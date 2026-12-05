fixture <- function() {
  data.frame(study = rep(LETTERS[1:8], each = 2), id = rep(1:2, 8),
             label = rep("duplicate label", 16),
             yi = c(.1, .1, .5, .2, -.2, .3, .4, .4, .6, .2, -.1, .1, .2, .3, .1, .8),
             vi = seq(.01, .04, length.out = 16))
}
prepared <- function(x = fixture(), ...) prepare_data(x, "study", "yi", variance = "vi", es_label = "label", es_id = "id", ...)
fit <- function(x, models = metaui_default_models()[1:2, ]) metaUI:::metaUI_fit_models(x, models)
# Generated apps fit on one BLAS thread (see generate_global.R); so do the tests. Multithreaded BLAS
# makes these small dense metafor fits many times slower on a busy machine.
if (requireNamespace("RhpcBLASctl", quietly = TRUE)) RhpcBLASctl::blas_set_num_threads(1)
# Generated apps and model fits use packages listed in Suggests.
skip_without_app_packages <- function() testthat::skip_if_not(metaUI:::metaUI_app_ready(), "generated-app packages are not installed")

# Sources a generated app's global.R from inside its folder, and stays there until the calling test ends.
local_app <- function(path, frame = parent.frame()) {
  wd <- setwd(path)
  do.call(on.exit, list(substitute(setwd(wd), list(wd = wd)), add = TRUE, after = FALSE), envir = frame)
  env <- new.env(parent = globalenv())
  suppressMessages(sys.source("global.R", env))
  env
}

# Builds an app into a fresh temporary folder, removed when the calling test ends.
build_fixture_app <- function(d, name = "Fixture", ..., frame = parent.frame()) {
  path <- tempfile("metaui-app-")
  do.call(on.exit, list(substitute(unlink(path, recursive = TRUE), list(path = path)), add = TRUE), envir = frame)
  suppressMessages(generate_shiny(d, name, save_to_folder = path, launch_app = FALSE, ...))
  path
}

# The inputs a visitor's browser sends when the app opens.
default_inputs <- function(env) {
  inputs <- metaUI:::static_default_inputs(env)
  attr(inputs, "z_slider") <- NULL
  inputs
}
