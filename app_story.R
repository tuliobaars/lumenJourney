# Launch the Lumen study story (Shiny) from the project folder:
#   shiny::runApp("app_story.R")
# With the package installed you can simply call lumen::run_story().
#
# Settings (see ?lumen_options and ?run_story), e.g.:
#   options(lumen.story_title = "Drug X in advanced disease")
#   options(lumen.data_source = "synthetic", lumen.synthetic = list(N = 600, seed = 11))

pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE, quiet = TRUE)
lumen::run_story()
