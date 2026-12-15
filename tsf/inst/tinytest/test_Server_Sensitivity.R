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

cases <- list(
  HG = list(
    path = system.file("examples", "dba_dye_const.txt", package = "tsf"),
    extra_inputs = list(H0 = "5"),
    bound_prefix = "kHD",
    lb = c(1, 0, 0, 0), ub = c(10^9, 1, 1e5, 1e5)
  ),
  DBA = list(
    path = system.file("examples", "dba_dye_const.txt", package = "tsf"),
    extra_inputs = list(D0 = "5"),
    bound_prefix = "kHD",
    lb = c(1, 0, 1e2, 1e2), ub = c(1e8, 1e4, 1e8, 1e8)
  ),
  IDA = list(
    path = system.file("examples", "IDA.txt", package = "tsf"),
    extra_inputs = list(H0 = "5", D0 = "6", kHD = "700000"),
    bound_prefix = "kHG",
    lb = c(1, 0, 0, 0), ub = c(10^9, 1, 1e5, 1e5)
  ),
  GDA = list(
    path = system.file("examples", "GDA.txt", package = "tsf"),
    extra_inputs = list(H0 = "1.65", G0 = "1.8", kHD = "1.7e7"),
    bound_prefix = "kHG",
    lb = c(1, 0, 0, 0), ub = c(10^9, 1, 1e6, 1e6)
  )
)

# Drives a PSO single-run to completion (source data for Sensitivity), then
# runs the PSO Sensitivity off it. Also checks that the VAPRO Sensitivity -
# with no VAPRO run completed - is refused rather than silently using PSO.
run_sensitivity_case <- function(case_name) {
  cfg <- cases[[case_name]]
  state <- make_state(cfg$path)
  lb_input <- paste0(cfg$bound_prefix, "_lb")
  ub_input <- paste0(cfg$bound_prefix, "_ub")

  out <- NULL
  shiny::testServer(
    tsf:::server_opti_sensi_batch,
    args = list(
      id = case_name, state = state,
      task = task, progress_file = progress_file
    ),
    {
      do.call(session$setInputs, cfg$extra_inputs)
      session$setInputs(I0_lb = "0", I0_ub = "1e6")
      session$setInputs(IHD_lb = "0", IHD_ub = "1e6")
      session$setInputs(ID_lb = "0", ID_ub = "1e6")
      session$setInputs(Confirm = 1)

      inputs <- list(npop = 10, ngen = 15, threshold = 0.00001, topology = "random",
        error_calc_fct = "rel. Error", Seed = 1234)
      inputs[[lb_input]] <- as.character(cfg$lb[1])
      inputs[[ub_input]] <- as.character(cfg$ub[1])
      do.call(session$setInputs, inputs)

      session$setInputs(Start_Opti = 1)
      for (i in 1:120) {
        Sys.sleep(0.25)
        session$elapse(300)
        if (opti_collected()) break
      }

      # VAPRO sensitivity is refused when no VAPRO run has completed
      vapro_consts <- cfg$extra_inputs
      names(vapro_consts) <- paste0(names(vapro_consts), "_vapro")
      do.call(session$setInputs, vapro_consts)
      session$setInputs(sens_bounds_vapro = 15)
      session$setInputs(Start_Sensi_vapro = 1)
      session$elapse(300)
      refused_vapro <<- !has_res("vapro_sensitivity") && !vapro_opti_result_created()

      session$setInputs(sens_bounds = 15)
      session$setInputs(Start_Sensi = 1)
      # sensitivity() runs a fixed 1000-sample Sobol design (root-finding
      # loss for ida/gda), routinely ~1 minute real time - give it room.
      for (i in 1:200) {
        Sys.sleep(0.5)
        session$elapse(600)
        if (has_res("pso_sensitivity")) break
      }
      out <<- list(created = has_res("pso_sensitivity"), result = get_res("pso_sensitivity")@table)
    }
  )
  list(out = out, refused_vapro = refused_vapro)
}

test_sensitivity_server <- function(case_name) {
  res <- run_sensitivity_case(case_name)
  expect_true(res$refused_vapro, info = paste(case_name, "vapro source refused without a VAPRO run"))
  out <- res$out
  expect_true(out$created, info = paste(case_name, "sensi_result_created"))
  expect_true(is.data.frame(out$result), info = paste(case_name, "sensi_result is data.frame"))
  expect_equal(names(out$result), c("original", "bias", "std. error", "min. c.i.", "max. c.i."),
    info = paste(case_name, "sensi_result columns"))
  expect_true(nrow(out$result) > 0, info = paste(case_name, "sensi_result has rows"))
}

test_sensitivity_server("HG")
test_sensitivity_server("DBA")
test_sensitivity_server("IDA")
test_sensitivity_server("GDA")

task$close()
