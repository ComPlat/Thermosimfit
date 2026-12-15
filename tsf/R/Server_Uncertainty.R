# PSO Uncertainty
#
# Two independent routes to a PSO uncertainty estimate: "batch" pools the
# best-by-error repetitions of an already-run Batch-PSO analysis across
# datasets (real inter-file measurement noise, but needs that run first,
# same as Sensitivity needing a prior Optimization run); "direct" is a
# residual bootstrap around the Optimization tab's fit (self-contained,
# synthetic noise only). Both background results are normalized to the
# same param/estimate/lower/upper shape before storage so the render
# code below doesn't need to know which method produced them.
server_pso_uncertainty <- function(input, output, session, ctx) {
  UNCERTAINTY_SLOTS <- c(direct = "pso_uncertainty", batch = "pso_batch_uncertainty")
  uncertainty_collected <- reactiveVal(FALSE)
  # Both methods share one background pipeline (only one task runs at a time)
  uncertainty_method_used <- reactiveVal()
  uncertainty_process <- reactiveVal()
  uncertainty_setup_done <- reactiveVal(FALSE)
  cancel_uncertainty_clicked <- reactiveVal(FALSE)

  uncertainty_message <- function(message) {
    batch <- identical(uncertainty_method_used(), "pso_batch")
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldUncertainty", if (batch) "Batch" else ""),
      list(message = message)
    )
    return(NULL)
  }

  check_inputs_uncertainty <- function(method) {
    if (identical(method, "direct")) {
      rwn(ctx$has_res("pso_optimize"),
        "Please run an optimization first")
      rwn(!is.na(input$unc_direct_nBoot),
        "Please enter a value for the number of bootstrap replicates")
      rwn(is_integer(input$unc_direct_nBoot),
        "Please enter an integer value for the number of bootstrap replicates")
    } else {
      rwn(ctx$has_res("pso_batch"),
        "Please run a batch analysis first")
      rwn(ctx$nsigs() == 1L,
        "The pooled batch uncertainty is currently only available for datasets with one signal")
      rwn(!is.na(input$unc_best_pct),
        "Please enter a value for the best-by-error percentage")
      rwn(!is.na(input$unc_n_boot),
        "Please enter a value for the number of bootstrap replicates")
      rwn(is_integer(input$unc_n_boot),
        "Please enter an integer value for the number of bootstrap replicates")
    }
  }

  start_uncertainty <- function(method) {
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    check_inputs_uncertainty(method)

    e <- if (identical(method, "direct")) {
      fit <- ctx$get_res("pso_optimize")
      settings <- fit_settings(fit)
      nBoot <- convert_num_to_int(input$unc_direct_nBoot)
      seed <- input$unc_direct_seed
      if (is.na(seed)) seed <- as.numeric(Sys.time())
      try(ctx$task$start(
        function(case, lb, ub, df, ap, nBoot, npop, ngen, seed, ecf) {
          res <- tsf::opti_bootstrap(case, lb, ub, df, ap,
            nBoot = nBoot, npop = npop, ngen = ngen, seed = seed,
            error_calc_fct = ecf, showProgress = FALSE
          )
          if (inherits(res, "ErrorClass")) {
            return(res)
          }
          data.frame(
            param = res$summary$param, estimate = res$summary$q500,
            lower = res$summary$q025, upper = res$summary$q975,
            row.names = NULL
          )
        },
        args = list(
          case = ctx$get_Model(), lb = settings$lb, ub = settings$ub, df = ctx$df(),
          ap = settings$ap, nBoot = nBoot, npop = fit@npop, ngen = fit@ngen,
          seed = seed, ecf = settings$ecf
        )
      ), silent = TRUE)
    } else {
      values <- ctx$get_res("pso_batch")@values
      best_pct <- input$unc_best_pct
      n_boot <- convert_num_to_int(input$unc_n_boot)
      try(ctx$task$start(
        function(values, best_pct, n_boot) {
          res <- tsf::pso_uncertainty_batch(values, best_pct = best_pct, n_boot = n_boot)
          if (inherits(res, "ErrorClass")) {
            return(res)
          }
          data.frame(
            param = names(res$mode), estimate = res$mode,
            lower = res$lower_ci, upper = res$upper_ci,
            row.names = NULL
          )
        },
        args = list(values = values, best_pct = best_pct, n_boot = n_boot)
      ), silent = TRUE)
    }
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots(UNCERTAINTY_SLOTS[[method]]))
    uncertainty_setup_done(FALSE)
    uncertainty_collected(FALSE)
    uncertainty_method_used(paste0("pso_", method))
    uncertainty_process(ctx$task)
    ctx$invalid_time(1100)
    ctx$nclicks(ctx$nclicks() + 1)
    uncertainty_message("Running uncertainty estimation... this can take a while.")
    uncertainty_setup_done(TRUE)
    NULL
  }

  observeEvent(input$Start_Uncertainty,
    ctx$confirm_run(UNCERTAINTY_SLOTS[["direct"]], function() start_uncertainty("direct"))
  )
  observeEvent(input$Start_Uncertainty_batch,
    ctx$confirm_run(UNCERTAINTY_SLOTS[["batch"]], function() start_uncertainty("batch"))
  )

  cancel_uncertainty <- function() {
    req(ctx$nclicks() != 0)
    cancel_uncertainty_clicked(TRUE)
  }
  observeEvent(input$cancel_Uncertainty, cancel_uncertainty())
  observeEvent(input$cancel_Uncertainty_batch, cancel_uncertainty())

  observe({
    invalidateLater(ctx$invalid_time())
    req(ctx$nclicks() != 0)
    req(!is.null(uncertainty_process()))
    if (cancel_uncertainty_clicked()) {
      uncertainty_process()$cancel()
      uncertainty_setup_done(TRUE)
      cancel_uncertainty_clicked(FALSE)
      ctx$nclicks(0)
      uncertainty_process(NULL)
      uncertainty_message("")
    }
  })

  uncertainty_process_done <- function() {
    req(uncertainty_setup_done())
    req(!is.null(uncertainty_process()))
    req(uncertainty_process()$is_done())
    ctx$invalid_time(ctx$invalid_time() + 1000)
    ctx$nclicks(0)
    return(TRUE)
  }

  get_uncertainty_data <- function() {
    req(uncertainty_process()$is_done())
    uncertainty_process()$collect()
    res <- try(uncertainty_process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (is.data.frame(res)) {
      method <- uncertainty_method_used()
      ctx$set_res(UNCERTAINTY_SLOTS[[sub("^pso_", "", method)]], as_uncertainty_result(res, method))
    }
    uncertainty_message("")
    uncertainty_process(NULL)
  }

  observe({
    invalidateLater(ctx$invalid_time())
    if (uncertainty_process_done() && !uncertainty_collected()) {
      get_uncertainty_data()
      uncertainty_collected(TRUE)
    }
  })

  setup_uncertainty_outputs <- function(slot, suffix, filename) {
    get_result <- function() {
      req(ctx$has_res(slot))
      ctx$get_res(slot)@table
    }
    output[[paste0("uncertainty_plot", suffix)]] <- renderPlot({
      plot_uncertainty_result(get_result())
    })
    output[[paste0("uncertainty_table", suffix)]] <- renderDT({
      datatable(get_result(), rownames = FALSE) |>
        formatSignif(columns = c("estimate", "lower", "upper"), digits = 3)
    })
    output[[paste0("uncertainty", suffix, "_download")]] <- downloadHandler(
      filename = function() filename,
      content = function(file) {
        write.table(get_result(), file, sep = ",", row.names = FALSE, col.names = TRUE)
      }
    )
  }
  setup_uncertainty_outputs("pso_uncertainty", "", "result_uncertainty.csv")
  setup_uncertainty_outputs("pso_batch_uncertainty", "_batch", "result_uncertainty_batch.csv")
}

# VAPRO Uncertainty
#
# Residual bootstrap around the VAPRO Optimization tab's fit
# (opti_vapro_bootstrap, self-contained like the PSO "direct" method) -
# reuses that tab's lb/ub/additionalParameters/nGrid, same as Sensitivity
# reuses a prior Optimization run. Always runs the ast2ast engine (fast,
# matches the rest of the app's default) - that engine only supports
# Rel. Error, so error_calc_fct isn't exposed here.
server_vapro_uncertainty <- function(input, output, session, ctx) {
  vapro_uncertainty_collected <- reactiveVal(FALSE)
  vapro_uncertainty_process <- reactiveVal()
  vapro_uncertainty_setup_done <- reactiveVal(FALSE)
  cancel_vapro_uncertainty_clicked <- reactiveVal(FALSE)

  vapro_uncertainty_message <- function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldVaproUncertainty"),
      list(message = message)
    )
    return(NULL)
  }

  observeEvent(input$Start_Vapro_Uncertainty, ctx$confirm_run("vapro_uncertainty", function() {
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    rwn(ctx$has_res("vapro_optimize"),
      "Please run a VAPRO optimization first")
    rwn(!is.na(input$vapro_unc_nBoot),
      "Please enter a value for the number of bootstrap replicates")
    rwn(is_integer(input$vapro_unc_nBoot),
      "Please enter an integer value for the number of bootstrap replicates")

    fit <- ctx$get_res("vapro_optimize")
    settings <- fit_settings(fit)
    nBoot <- convert_num_to_int(input$vapro_unc_nBoot)

    e <- try(ctx$task$start(
      function(case, lb, ub, df, ap, nBoot, nGrid) {
        res <- tsf::opti_vapro_bootstrap(case, lb, ub, df, ap,
          nBoot = nBoot, nGrid = nGrid, engine = "ast2ast", showProgress = FALSE
        )
        if (inherits(res, "ErrorClass")) {
          return(res)
        }
        data.frame(
          param = res$summary$param, estimate = res$summary$q500,
          lower = res$summary$q025, upper = res$summary$q975,
          row.names = NULL
        )
      },
      args = list(
        case = ctx$get_Model(), lb = settings$lb, ub = settings$ub, df = ctx$df(),
        ap = settings$ap, nBoot = nBoot, nGrid = fit@n_grid
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots("vapro_uncertainty"))
    vapro_uncertainty_setup_done(FALSE)
    vapro_uncertainty_collected(FALSE)
    vapro_uncertainty_process(ctx$task)
    ctx$invalid_time(1100)
    ctx$nclicks(ctx$nclicks() + 1)
    vapro_uncertainty_message("Running uncertainty estimation... this can take a while.")
    vapro_uncertainty_setup_done(TRUE)
    NULL
  }))

  observeEvent(input$cancel_Vapro_Uncertainty, {
    req(ctx$nclicks() != 0)
    cancel_vapro_uncertainty_clicked(TRUE)
  })

  observe({
    invalidateLater(ctx$invalid_time())
    req(ctx$nclicks() != 0)
    req(!is.null(vapro_uncertainty_process()))
    if (cancel_vapro_uncertainty_clicked()) {
      vapro_uncertainty_process()$cancel()
      vapro_uncertainty_setup_done(TRUE)
      cancel_vapro_uncertainty_clicked(FALSE)
      ctx$nclicks(0)
      vapro_uncertainty_process(NULL)
      vapro_uncertainty_message("")
    }
  })

  vapro_uncertainty_process_done <- function() {
    req(vapro_uncertainty_setup_done())
    req(!is.null(vapro_uncertainty_process()))
    req(vapro_uncertainty_process()$is_done())
    ctx$invalid_time(ctx$invalid_time() + 1000)
    ctx$nclicks(0)
    return(TRUE)
  }

  get_vapro_uncertainty_data <- function() {
    req(vapro_uncertainty_process()$is_done())
    vapro_uncertainty_process()$collect()
    res <- try(vapro_uncertainty_process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (is.data.frame(res)) {
      ctx$set_res("vapro_uncertainty", as_uncertainty_result(res, "vapro_bootstrap"))
    }
    vapro_uncertainty_message("")
    vapro_uncertainty_process(NULL)
  }

  observe({
    invalidateLater(ctx$invalid_time())
    if (vapro_uncertainty_process_done() && !vapro_uncertainty_collected()) {
      get_vapro_uncertainty_data()
      vapro_uncertainty_collected(TRUE)
    }
  })

  vapro_uncertainty_table <- function() {
    req(ctx$has_res("vapro_uncertainty"))
    ctx$get_res("vapro_uncertainty")@table
  }

  output$vapro_uncertainty_plot <- renderPlot({
    plot_uncertainty_result(vapro_uncertainty_table())
  })

  output$vapro_uncertainty_table <- renderDT({
    datatable(vapro_uncertainty_table(), rownames = FALSE) |>
      formatSignif(columns = c("estimate", "lower", "upper"), digits = 3)
  })

  output$vapro_uncertainty_download <- downloadHandler(
    filename = function() "result_vapro_uncertainty.csv",
    content = function(file) {
      write.table(vapro_uncertainty_table(), file, sep = ",", row.names = FALSE, col.names = TRUE)
    }
  )
}
