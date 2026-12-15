# VAPRO optimization of the active dataset
#
# VAPRO is a deterministic grid search (no stochastic generations to show
# progress across), so unlike PSO there is no live status feed - just
# launch, poll until done, render.
server_vapro <- function(input, output, session, ctx, inputs) {
  vapro_collected <- reactiveVal(FALSE)
  vapro_process <- reactiveVal()
  vapro_setup_done <- reactiveVal(FALSE)
  vapro_opti_result_signal_idx <- reactiveVal(1L)

  vapro_message <- function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldVapro"),
      list(message = message)
    )
    return(NULL)
  }

  observeEvent(input$Start_Vapro_Opti, ctx$confirm_run("vapro_optimize", function() {
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    inputs$check_inputs_vapro()
    lb <- inputs$create_ka_lb()
    ub <- inputs$create_ka_ub()
    additionalParameters <- inputs$create_additional_parameters()
    nGrid <- inputs$create_nGrid()

    e <- try(ctx$task$start(
      function(case, lb, ub, df, ap, nGrid) {
        tsf::opti_vapro(case, lb, ub, df, ap, nGrid)
      },
      args = list(
        case = ctx$spec$case, lb = lb, ub = ub, df = ctx$df(),
        ap = additionalParameters, nGrid = nGrid
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots("vapro_optimize"))
    vapro_setup_done(FALSE)
    vapro_collected(FALSE)
    vapro_process(ctx$task)
    ctx$invalid_time(1100)
    ctx$nclicks(ctx$nclicks() + 1)
    vapro_message("Running VAPRO optimization...")
    vapro_setup_done(TRUE)
    NULL
  }))

  observeEvent(input$cancel_vapro, {
    req(ctx$nclicks() != 0)
    req(!is.null(vapro_process()))
    vapro_process()$cancel()
    vapro_process(NULL)
    ctx$nclicks(0)
    vapro_message("")
  })

  vapro_process_done <- function() {
    req(vapro_setup_done())
    req(length(vapro_process()) > 0)
    req(vapro_process()$is_done())
    ctx$invalid_time(ctx$invalid_time() + 1000)
    ctx$nclicks(0)
    return(TRUE)
  }

  correct_results_vapro <- function() {
    req(ctx$has_res("vapro_optimize"))
  }

  get_vapro_opti_data <- function() {
    req(vapro_process()$is_done())
    vapro_process()$collect()
    res <- try(vapro_process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (!is.null(res)) {
      ctx$set_res("vapro_optimize", as_vapro_result(res))
    }
    vapro_message("")
    vapro_process(NULL)
  }

  # observe results
  observe({
    invalidateLater(ctx$invalid_time())
    if (vapro_process_done() && !vapro_collected()) {
      get_vapro_opti_data()
      vapro_collected(TRUE)
    }
  })

  output$params_vapro <- renderDT({
    correct_results_vapro()
    res <- ctx$get_res("vapro_optimize")@parameter
    names(res)[seq_along(ctx$spec$ka)] <- ka_column_names(ctx$spec)
    datatable(res, escape = FALSE) |>
      formatSignif(columns = 1:ncol(res), digits = 3)
  })

  output$host_dye_plot_vapro <- renderPlot({
    correct_results_vapro()
    ctx$get_res("vapro_optimize")@d_hd_plot
  })

  output$metrices_vapro <- renderDT({
    correct_results_vapro()
    res <- ctx$get_res("vapro_optimize")@metrices
    names(res)[3] <- c("R<sup>2</sup>")
    names(res)[4] <- c("R<sup>2</sup> adjusted")
    datatable(res,
      escape = FALSE,
      caption = "Error Metrics: Comparison of in silico signal and measured signal"
    )
  })

  output$signal_plot_vapro <- renderPlot({
    correct_results_vapro()
    ctx$get_res("vapro_optimize")@signal_plots[[vapro_opti_result_signal_idx()]]
  })
  observeEvent(input$next_signal_plot_vapro, ignoreInit = TRUE, {
    correct_results_vapro()
    orsi <- vapro_opti_result_signal_idx()
    if (orsi < ctx$nsigs()) {
      vapro_opti_result_signal_idx(orsi + 1L)
    } else {
      showNotification("Already at the last signal",
        type = "error", duration = 20
      )
    }
  })

  observeEvent(input$previous_signal_plot_vapro, ignoreInit = TRUE, {
    correct_results_vapro()
    orsi <- vapro_opti_result_signal_idx()
    if (orsi > 1L) {
      vapro_opti_result_signal_idx(orsi - 1L)
    } else {
      showNotification("Already at the first signal",
        type = "error", duration = 20
      )
    }
  })

  output$download_vapro <- downloadHandler(
    filename = function() {
      paste("result_vapro", switch(input$file_type_vapro,
        xlsx = ".xlsx",
        csv = ".csv"
      ), sep = "")
    },
    content = function(file) {
      correct_results_vapro()
      result_val <- ctx$get_res("vapro_optimize")
      if (input$file_type_vapro == "xlsx") {
        download_file_vapro(ctx$spec$export_name, file, result_val)
      } else {
        download_csv_vapro(ctx$spec$export_name, file, result_val)
      }
    }
  )

  list(
    collected = vapro_collected,
    reset_view = function() vapro_opti_result_signal_idx(1L)
  )
}
