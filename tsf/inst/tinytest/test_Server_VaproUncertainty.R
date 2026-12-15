library(tsf)
library(tinytest)

if (!requireNamespace("shiny", quietly = TRUE)) exit_file("needs shiny")

make_state <- function(path) {
  raw <- tsf:::importData(path)
  names(raw)[1] <- "var"
  names(raw)[2:ncol(raw)] <- paste0("signal", seq_len(ncol(raw) - 1L))
  state <- tsf:::create_state()
  state$data <- tsf:::input_data(list(raw))
  state
}

task <- tsf:::Task$new()

progress_file <- tempfile()
file.create(progress_file)

path <- system.file("examples", "IDA.txt", package = "tsf")
state <- make_state(path)

out <- NULL
shiny::testServer(
  tsf:::server_opti_sensi_batch,
  args = list(
    id = "IDA", state = state,
    task = task, progress_file = progress_file
  ),
  {
    # Drive a VAPRO Optimization to completion first (needed by VAPRO
    # Uncertainty, which reuses its lb/ub/additionalParameters/nGrid).
    session$setInputs(H0 = "5", D0 = "6", kHD = "700000")
    session$setInputs(nGrid = 200, kHG_lb = "1", kHG_ub = "1e9")
    session$setInputs(Start_Vapro_Opti = 1)
    for (i in 1:60) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (vapro_collected()) break
    }

    # Uncertainty has to use the settings of the fit, not the current inputs
    session$setInputs(H0 = "", kHG_lb = "", nGrid = NA)
    session$setInputs(vapro_unc_nBoot = 10)
    session$setInputs(Start_Vapro_Uncertainty = 1)
    for (i in 1:60) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (has_res("vapro_uncertainty")) break
    }
    out <<- get_res("vapro_uncertainty")@table
  }
)

test_vapro_uncertainty <- function() {
  expect_true(is.data.frame(out), info = "vapro uncertainty returns a data.frame")
  expect_equal(names(out), c("param", "estimate", "lower", "upper"))
  expect_equal(nrow(out), 4L, info = "one row per core parameter (Ka + I0/IHD/ID)")
}
test_vapro_uncertainty()

task$close()
