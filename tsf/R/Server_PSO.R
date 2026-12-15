# PSO optimization of the active dataset
server_pso <- function(input, output, session, ctx, inputs) {
  # TRUE once the result of the current process was collected
  opti_collected <- reactiveVal(FALSE)
  process <- reactiveVal()
  cancel_clicked <- reactiveVal(FALSE)
  setup_done <- reactiveVal(FALSE)
  opti_result_signal_idx <- reactiveVal(1L)
  last_progress_pos <- reactiveVal(0)

  opti_message <-function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateField"),
      list(message = message)
    )
    return(NULL)
  }

  observeEvent(input$Start_Opti, ctx$confirm_run("pso_optimize", function() {
    # checks
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    inputs$check_inputs()
    lb <- inputs$create_lb()
    ub <- inputs$create_ub()
    additionalParameters <- inputs$create_additional_parameters()
    npop <- inputs$create_npop()
    ngen <- inputs$create_ngen()
    topo <- inputs$create_topology()
    ecf <- input$error_calc_fct
    et <- inputs$create_error_threshold()
    seed <- input$Seed
    if (is.na(seed)) seed <- as.numeric(Sys.time())

    writeLines(character(0), ctx$progress_file)
    last_progress_pos(0)
    e <- try(ctx$task$start(
      function(case, lb, ub, df, ap, seed, npop, ngen, topo, et, ecf, progress_file) {
        con <- file(progress_file, open = "at")
        sink(con, type = "output")
        on.exit({
          sink(type = "output")
          close(con)
        }, add = TRUE)
        tsf::opti(case, lb, ub, df, ap, seed, npop, ngen, topo, et, ecf)
      },
      args = list(
        case = ctx$spec$case, lb = lb, ub = ub, df = ctx$df(),
        ap = additionalParameters, seed = seed, npop = npop,
        ngen = ngen, topo = topo, et = et, ecf = ecf,
        progress_file = ctx$progress_file
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots("pso_optimize"))
    setup_done(FALSE)
    opti_collected(FALSE)
    process(ctx$task)
    ctx$invalid_time(1100)
    ctx$nclicks(ctx$nclicks() + 1)
    opti_message("Running optimization...")
    setup_done(TRUE)
    NULL
  }))

  process_done <- function() {
    req(setup_done())
    req(length(process()) > 0)
    req(process()$is_done())
    ctx$invalid_time(ctx$invalid_time() + 1000)
    ctx$nclicks(0)
    return(TRUE)
  }

  correct_results <- function() {
    req(ctx$has_res("pso_optimize"))
  }

  observeEvent(input$cancel, {
    exportTestValues(
      cancel_clicked = TRUE
    )
    req(ctx$nclicks() != 0)
    req(!is.null(process()))
    cancel_clicked(TRUE)
  })

  observe({
    invalidateLater(ctx$invalid_time())
    req(ctx$nclicks() != 0)
    req(!is.null(process()))
    if (cancel_clicked()) {
      setup_done(TRUE)
      cancel_clicked(FALSE)
      ctx$nclicks(0)
      process()$cancel()
      process(NULL)
      opti_message("")
      return(NULL)
    }
    # live status: sink() inside the background call writes each
    # generation's progress into progress_file, read back here
    # incrementally like the old read_output() polling did.
    info <- file.info(ctx$progress_file)
    req(!is.na(info$size))
    req(info$size > last_progress_pos())
    con <- file(ctx$progress_file, "rb")
    on.exit(close(con))
    seek(con, last_progress_pos())
    raw_new <- readChar(con, info$size - last_progress_pos(), useBytes = TRUE)
    last_progress_pos(info$size)
    m <- print_status(raw_new)
    req(is.character(m))
    req(length(m) > 0)
    m <- Reduce(function(a, b) paste0(a, "\n", b), m)
    if (m != "") opti_message(m)
  })

  get_opti_data <- reactive({
    req(process()$is_done())
    process()$collect()
    res <- try(process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (!is.null(res)) {
      ctx$set_res("pso_optimize", as_pso_result(res))
    }
    opti_message("")
    process(NULL)
  })

  # observe results
  observe({
    invalidateLater(ctx$invalid_time())
    if (process_done() && !opti_collected()) {
      get_opti_data()
      opti_collected(TRUE)
    }
  })

  output$params <- renderDT({
    correct_results()
    res <- ctx$get_res("pso_optimize")@parameter
    names(res)[seq_along(ctx$spec$ka)] <- ka_column_names(ctx$spec)
    exportTestValues(
      df_params = res
    )
    datatable(res, escape = FALSE) |>
      formatSignif(columns = 1:ncol(res), digits = 3)
  })

  output$host_dye_plot <- renderPlot({
    correct_results()
    ctx$get_res("pso_optimize")@d_hd_plot
  })

  output$metrices <- renderDT({
    correct_results()
    res <- ctx$get_res("pso_optimize")@metrices
    names(res)[3] <- c("R<sup>2</sup>")
    names(res)[4] <- c("R<sup>2</sup> adjusted")
    exportTestValues(
      df_metrices = res
    )
    datatable(res,
      escape = FALSE,
      caption = "Error Metrics: Comparison of in silico signal and measured signal"
    )
  })

  output$signal_plot <- renderPlot({
    correct_results()
    ctx$get_res("pso_optimize")@signal_plots[[opti_result_signal_idx()]]
  })
  observeEvent(input$next_signal_plot, ignoreInit = TRUE, {
    correct_results()
    orsi <- opti_result_signal_idx()
    if (orsi < ctx$nsigs()) {
      opti_result_signal_idx(orsi + 1L)
    } else {
      showNotification("Already at the last signal",
        type = "error", duration = 20
      )
    }
  })

  observeEvent(input$previous_signal_plot, ignoreInit = TRUE, {
    correct_results()
    orsi <- opti_result_signal_idx()
    if (orsi > 1L) {
      opti_result_signal_idx(orsi - 1L)
    } else {
      showNotification("Already at the first signal",
        type = "error", duration = 20
      )
    }
  })

  output$download <- downloadHandler(
    filename = function() {
      paste("result", switch(input$file_type,
        xlsx = ".xlsx",
        csv = ".csv"
      ), sep = "")
    },
    content = function(file) {
      correct_results()
      result_val <- ctx$get_res("pso_optimize")
      if (input$file_type == "xlsx") {
        download_file(ctx$spec$export_name, file, result_val)
      } else {
        download_csv(ctx$spec$export_name, file, result_val)
      }
    }
  )

  list(
    collected = opti_collected,
    reset_view = function() opti_result_signal_idx(1L)
  )
}
