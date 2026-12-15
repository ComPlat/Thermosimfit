ast2ast::make_package(
  files = file.path("inst", "tools", c("types.R", "dba.R", "ida.R", "gda.R")),
  entry_points = c(
    "loss_fct_dba_a2a", "grid_search_dba_a2a", "loss_fct_pso_dba_a2a",
    "loss_fct_ida_a2a", "grid_search_ida_a2a", "loss_fct_pso_ida_a2a",
    "loss_fct_gda_a2a", "grid_search_gda_a2a", "loss_fct_pso_gda_a2a"
  ),
  package_dir = "tsf", debug = FALSE
)
roxygen2::roxygenise("tsf")
install.packages("tsf", repos = NULL, type = "source")
tsf::runApp(4005)
tinytest::test_package("tsf")

tinytest::run_test_file("./tsf/inst/tinytest/test_opti_vapro.R")

cl <- parallel::makeCluster(2)
tinytest::run_test_dir("~/Documents/Thermosimfit/tsf/inst/tinytest", cluster = cl)
parallel::stopCluster(cl)

dir <- "~/Documents/Thermosimfit/tsf/inst/tinytest"
tinytest::run_test_dir(dir, pattern = "apro")
tinytest::run_test_dir(dir, pattern = "Server")

load_packages <- function() {
  packages <- c(
    "shiny", "DT", "bslib",
    "shinyjs", "shinytest2", "ggplot2", "patchwork",
    "R6", "sensitivity", "openxlsx", "callr",
    "ks", "nnls", "jsonlite", "readxl"
  )
  for (pkg in packages) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("Required package not installed: ", pkg)
    }
    library(pkg, character.only = TRUE)
  }
}
load_packages()
files <- list.files("./tsf/R", full.names = TRUE)
trash <- lapply(files, source)
runApp(4005)
