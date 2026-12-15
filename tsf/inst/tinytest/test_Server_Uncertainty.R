library(tsf)
library(tinytest)

if (!requireNamespace("shiny", quietly = TRUE)) exit_file("needs shiny")

task <- tsf:::Task$new()

progress_file <- tempfile()
file.create(progress_file)

# The single-run optimization (source of the "direct" method) uses the
# active batch dataset
batch_path <- system.file("examples", "IDABatch.csv", package = "tsf")
df_list <- suppressWarnings(tsf:::importDataBatch(batch_path))
state <- tsf:::create_state()
state$data <- tsf:::input_data(df_list, batch = TRUE)

extra_inputs <- list(H0 = "5", D0 = "6", kHD = "700000")

result <- NULL
shiny::testServer(
  tsf:::server_opti_sensi_batch,
  args = list(
    id = "IDA", state = state,
    task = task, progress_file = progress_file
  ),
  {
    # Drive a single-run Optimization to completion (needed by the "direct"
    # bootstrap method, which reuses its lb/ub/additionalParameters).
    do.call(session$setInputs, extra_inputs)
    session$setInputs(I0_lb = "0", I0_ub = "1e6")
    session$setInputs(IHD_lb = "0", IHD_ub = "1e6")
    session$setInputs(ID_lb = "0", ID_ub = "1e6")
    session$setInputs(Confirm = 1)
    session$setInputs(npop = 10, ngen = 15, threshold = 0.00001, topology = "random",
      error_calc_fct = "rel. Error", Seed = 1234, kHG_lb = "1", kHG_ub = "1e9")
    session$setInputs(Start_Opti = 1)
    for (i in 1:60) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (opti_collected()) break
    }

    # Drive a Batch-PSO run to completion (needed by the "batch" method).
    session$setInputs(I0_lb_batch = "0", I0_ub_batch = "1e6")
    session$setInputs(IHD_lb_batch = "0", IHD_ub_batch = "1e6")
    session$setInputs(ID_lb_batch = "0", ID_ub_batch = "1e6")
    session$setInputs(Confirm_batch = 1)
    # NumRepDataset needs to be large enough that ks::Hpi() (automatic
    # bandwidth selection) doesn't hit a singular covariance matrix - too few
    # or too-similar repeated fits (npop/ngen this small converge to
    # near-identical points often) makes that fail.
    session$setInputs(NumRepDataset = 10, npop_batch = 10, ngen_batch = 15,
      threshold_batch = 0.00001, topology_batch = "random",
      error_calc_fct_batch = "rel. Error", Seed_batch = 1234)
    session$setInputs(Start_Batch = 1)
    for (i in 1:200) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (batch_collected()) break
    }

    # "direct" method (Uncertainty task). It has to use the settings of the
    # fit, so emptying the inputs afterwards must not matter.
    session$setInputs(H0 = "", kHG_lb = "", npop = NA)
    session$setInputs(unc_direct_nBoot = 5, unc_direct_seed = 1)
    session$setInputs(Start_Uncertainty = 1)
    for (i in 1:60) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (has_res("pso_uncertainty")) break
    }
    direct_result <<- get_res("pso_uncertainty")@table

    # "batch" method (Batch Uncertainty task)
    session$setInputs(unc_best_pct = 50, unc_n_boot = 20)
    session$setInputs(Start_Uncertainty_batch = 1)
    for (i in 1:120) {
      Sys.sleep(0.25)
      session$elapse(300)
      if (has_res("pso_batch_uncertainty")) break
    }
    uncertainty_batch <<- get_res("pso_batch_uncertainty")@table
  }
)

test_direct_uncertainty <- function() {
  expect_true(is.data.frame(direct_result), info = "direct method returns a data.frame")
  expect_equal(names(direct_result), c("param", "estimate", "lower", "upper"))
  expect_equal(nrow(direct_result), 4L, info = "one row per core parameter (Ka + I0/IHD/ID)")
}
test_direct_uncertainty()

test_batch_uncertainty <- function() {
  expect_true(is.data.frame(uncertainty_batch), info = "batch method returns a data.frame")
  expect_equal(names(uncertainty_batch), c("param", "estimate", "lower", "upper"))
  expect_equal(nrow(uncertainty_batch), 4L, info = "one row per core parameter (Ka + I0/IHD/ID)")
}
test_batch_uncertainty()

task$close()
