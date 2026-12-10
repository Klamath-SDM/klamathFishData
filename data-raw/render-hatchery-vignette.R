# Renders the KFNFH hatchery vignette to one self-contained HTML file that can be emailed.
# Run from the package folder (the project root):  source("data-raw/render-hatchery-vignette.R")
#
# The HTML holds its own images, diagram and styling, so it can be attached to an email as is.
# The design system fonts load from Google Fonts when the file is opened online; offline, Georgia and Helvetica are used.

devtools::load_all(".")                       # uses the data objects in data/ (no need to install the package)

out_dir <- here::here("data-raw", "vignette-output")
dir.create(out_dir, showWarnings = FALSE)

out <- rmarkdown::render(
  here::here("vignettes", "kfnfh-hatchery-overview.Rmd"),
  output_file = "KFNFH_hatchery_data_overview.html",
  output_dir = out_dir,
  intermediates_dir = tempdir(),              # keeps the working files out of the project
  quiet = TRUE)

message("Wrote ", out, " (", round(file.size(out) / 1e6, 1), " MB)")
