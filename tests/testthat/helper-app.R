app_dir <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)

suppressPackageStartupMessages(library(ggplot2))
for (file in c("distributions.R", "multivariate.R", "univariate_plot.R")) {
  source(file.path(app_dir, "R", file), local = TRUE)
}

defaults <- function(spec) {
  setNames(lapply(spec$params, `[[`, "value"), vapply(spec$params, `[[`, "", "id"))
}

test_curve <- function(id, par = defaults(distributions[[id]]), live = TRUE) {
  list(dist = id, par = par, label = curve_label(id, par), colour = "#0072B2", live = live)
}
