# Synthetic COR fixture with a dense stacked outlier cluster for tools/browser-outlier.cjs.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, !dir.exists(args[1]))
dir.create(args[1], recursive = TRUE)
suppressPackageStartupMessages(library(metaUI))

set.seed(404)
n_bulk <- 90L
bulk_studies <- paste0("CoreStudy ", rep(sprintf("%02d", 1:18), each = 5), " (2020)")
bulk <- data.frame(
  study = bulk_studies,
  source = paste0("Journal of Bulk ", rep(1:18, each = 5)),
  r = round(stats::rnorm(n_bulk, mean = 0.08, sd = 0.07), 3),
  n = rep(seq(80, 240, length.out = 18), each = 5),
  domain = factor(rep(c("Cognitive", "Social", "Clinical"), length.out = n_bulk)),
  year = rep(2016:2024, length.out = n_bulk),
  stringsAsFactors = FALSE
)
# Dense low-tail cluster of 8 outliers at almost identical r values (~6-10 px apart vertically when stacked),
# belonging to a multi-effect study without author es_label so effects are auto-numbered (effect 1 .. effect 8).
low_cluster <- data.frame(
  study = rep("ClusterStudy (2022), sample 1", 8),
  source = rep("Journal of Cluster Effects", 8),
  r = c(-0.720, -0.719, -0.718, -0.717, -0.716, -0.715, -0.714, -0.713),
  n = seq(120, 190, by = 10),
  domain = factor(rep(c("Cognitive", "Social"), length.out = 8)),
  year = rep(2022L, 8),
  stringsAsFactors = FALSE
)
# High-tail pair from a second study so both tails and cross-study switching are exercised.
high_cluster <- data.frame(
  study = rep("PeakStudy (2023)", 2),
  source = rep("Peak Quarterly", 2),
  r = c(0.840, 0.842),
  n = c(250, 310),
  domain = factor(c("Clinical", "Cognitive")),
  year = c(2023L, 2023L),
  stringsAsFactors = FALSE
)
raw <- rbind(bulk, low_cluster, high_cluster)
raw$vr <- round((1 - raw$r^2)^2 / pmax(raw$n - 1, 10), 5)

d <- prepare_data(
  raw, "study", "r",
  variance = "vr", es_type = "COR", variance_scale = "r", fitting_scale = "r",
  direction = "unspecified", sample_size = "n", article_label = "source",
  filters = c(Domain = "domain", Year = "year")
)
study_info <- data.frame(
  study = c("ClusterStudy (2022), sample 1", "PeakStudy (2023)"),
  authors = c("Cluster, C. & Sample, S.", "Peak, P."),
  year = c("2022", "2023"),
  title = c("Dense Cluster Synthetic Benchmark Study", "High Tail Synthetic Benchmark Study"),
  journal = c("Journal of Cluster Effects", "Peak Quarterly"),
  doi = c("10.1000/cluster-2022", "10.1000/peak-2023"),
  stringsAsFactors = FALSE
)
fast_models <- metaui_default_models()[1:2, ]
generate_shiny(
  d, "Synthetic outlier cluster fixture",
  models = fast_models,
  primary_model = fast_models$name[1],
  study_info = study_info,
  launch_app = FALSE,
  save_to_folder = file.path(args[1], "app"),
  date = "2026-12-07"
)
