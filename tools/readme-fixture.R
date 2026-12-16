# README screenshot app (Coles et al., 2019 sample data). Arg: fresh output directory.
# Used by tools/readme-screenshots.cjs (see that file for the full recipe) and for the
# live demo on the docs site (.github/workflows/pkgdown.yaml).
args <- commandArgs(trailingOnly = TRUE)
suppressPackageStartupMessages(library(metaUI))
x <- read.csv(system.file("extdata", "coles2019.csv", package = "metaUI"))
short <- sub("[[:space:][:punct:]]+$", "", substr(x$title, 1, 55))
lab <- paste0(short, " (", x$year, ")")
ids <- unique(x[c("study_id")]); ids$lab <- lab[match(ids$study_id, x$study_id)]
ids$n <- ave(seq_along(ids$lab), ids$lab, FUN = seq_along)
ids$tot <- ave(seq_along(ids$lab), ids$lab, FUN = length)
ids$lab <- ifelse(ids$tot > 1, paste0(ids$lab, ", study ", ids$n), ids$lab)
x$study <- ids$lab[match(x$study_id, ids$study_id)]
d <- prepare_data(x, "study", "yi", variance = "vi", es_id = "es_id",
  filters = c(Year = "year", "Women (proportion)" = "prop_women",
    Stimulus = "stim", Procedure = "proc", Design = "w_v_b", "File drawer" = "file_drawer"),
  na.rm = "es_related", direction = "positive",
  categorical_filters = c("stim", "proc", "w_v_b", "file_drawer"))
generate_shiny(d, "Coles et al. (2019): Facial feedback and emotional experience",
  eff_size_type_label = "Cohen's d", launch_app = FALSE,
  primary_model = "Random-Effects Multilevel Model",
  save_to_folder = args[1], date = "2026-12-04",
  citation = "Coles NA, Larsen JT, Lench HC (2019). A meta-analysis of the facial feedback literature. Psychological Bulletin 145(6), 610-651. MIT licence.",
  filter_popups = list(Stimulus = shiny::HTML("<b>Stimulus</b>: the type of material participants rated.")))
