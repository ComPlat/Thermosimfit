# PSO optimization of all datasets
server_pso_batch <- function(input, output, session, ctx, inputs) {
  setup_batch_done <- reactiveVal(FALSE)
  batch_collected <- reactiveVal(FALSE)
  cancel_batch_clicked <- reactiveVal(FALSE)
  batch_process <- reactiveVal(NULL)
  last_batch_progress_pos <- reactiveVal(0)
  batch_progress_count <- reactiveVal(0L)
  batch_total <- reactiveVal(1L)
  batch_state <-reactiveValues(current_dataset = 1L, current_signal = 1L)

  batch_progress_text <- function(done, total) {
    pct <- if (total > 0) round(100 * done / total) else 0
    bar_done <- strrep("=", done)
    bar_todo <- strrep(" ", max(total - done, 0))
    sprintf("[%s%s] %d%% (%d/%d jobs)", bar_done, bar_todo, pct, done, total)
  }

  batch_message <-function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldBatch"),
      list(message = message)
    )
    return(NULL)
  }

  check_inputs_batch <- function() {
    rwn(
      !is.na(input$NumRepDataset),
      "Please provide a number of replicates/dataset"
    )
    rwn(
      is_integer(input$NumRepDataset),
      "Please provide an integer entry for the replicates/dataset"
    )
    rwn(
      length(ctx$df_list()) > 0,
      "The dataset list seems to be empty. Please upload a file"
    )

    inputs$check_inputs()
  }

  observeEvent(input$Start_Batch, ctx$confirm_run("pso_batch", function() {
    # Check running analysis
    if (ctx$nclicks() != 0 ) {
      print_noti("Already running analysis")
      return(NULL)
    }
    # check input
    check_inputs_batch()
    lb <- inputs$create_lb()
    ub <- inputs$create_ub()
    additionalParameters <- inputs$create_additional_parameters()
    npop <- inputs$create_npop()
    ngen <- inputs$create_ngen()
    topo <- inputs$create_topology()
    ecf <- input$error_calc_fct
    et <- inputs$create_error_threshold()
    # check seed case
    seed <- input$Seed
    num_rep <- as.integer(input$NumRepDataset)
    seed_case <- determine_seed_case(seed, num_rep)
    seed_origin <- NULL
    if (seed_case == 3) {
      seed_origin <- seed
    }
    size <- length(ctx$df_list()) * num_rep
    seeds <- numeric(size)
    seeds_from <- 1:1e6

    # 1. create seeds in loop
    for (i in seq_len(size)) {
      if (seed_case == 1) {
        seed <- sample(seeds_from, 1)
      } else if (seed_case == 3) {
        if (i %in% seq(1, size, num_rep)) {
          seed <- seed_origin
        } else {
          seed <- sample(seeds_from, 1)
        }
      } else if (seed_case == 2) {
        seed <- seed # TODO: check is this correct
      }
      seeds[i] <- seed
    }

    # 2. Create message lists for each job
    messages <- character(size)
    counter_messages <- 1
    for (i in seq_len(length(ctx$df_list()))) {
      for (j in seq_len(num_rep)) {
        messages[counter_messages] <-
          paste0("Dataset = ", i, "; Replicate = ", j)
        counter_messages <- counter_messages + 1
      }
    }
    dfs <- rep(ctx$df_list(), each = num_rep)

    writeLines(character(0), ctx$progress_file)
    last_batch_progress_pos(0)
    e <- try(ctx$task$start(
      function(case, lb, ub, dfs, ap, seeds, npop, ngen, topo, ecf, et, messages, progress_file) {
        con <- file(progress_file, open = "at")
        sink(con, type = "output")
        on.exit({
          sink(type = "output")
          close(con)
        }, add = TRUE)
        tsf:::run_batch_sequential_pso(case, lb, ub, dfs, ap, seeds, npop, ngen, topo, ecf, et, messages)
      },
      args = list(
        case = ctx$spec$case, lb = lb, ub = ub, dfs = dfs, ap = additionalParameters,
        seeds = seeds, npop = npop, ngen = ngen, topo = topo, ecf = ecf, et = et,
        messages = messages, progress_file = ctx$progress_file
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots("pso_batch"))
    setup_batch_done(FALSE)
    batch_collected(FALSE)
    batch_process(ctx$task)
    batch_progress_count(0L)
    batch_total(size)
    ctx$nclicks(ctx$nclicks() + 1)
    batch_message(batch_progress_text(0L, size))
    setup_batch_done(TRUE)
    NULL
  }))

  batch_process_done <- function() {
    req(setup_batch_done())
    req(!is.null(batch_process()))
    req(batch_process()$is_done())
    ctx$nclicks(0)
    return(TRUE)
  }

  observeEvent(input$cancel_Batch, {
    exportTestValues(
      cancel_clicked_batch = TRUE
    )
    req(ctx$nclicks() != 0)
    cancel_batch_clicked(TRUE)
  })

  update_status <- function() {
    info <- file.info(ctx$progress_file)
    if (!is.na(info$size) && info$size > last_batch_progress_pos()) {
      con <- file(ctx$progress_file, "rb")
      seek(con, last_batch_progress_pos())
      raw_new <- readChar(con, info$size - last_batch_progress_pos(), useBytes = TRUE)
      close(con)
      last_batch_progress_pos(info$size)

      job_matches <- regmatches(raw_new, gregexpr("BATCH_JOB_DONE \\d+/\\d+", raw_new))[[1]]
      if (length(job_matches) > 0) {
        done <- sub("BATCH_JOB_DONE (\\d+)/\\d+", "\\1", job_matches[length(job_matches)])
        batch_progress_count(as.integer(done))
      }
    }
    batch_message(batch_progress_text(batch_progress_count(), batch_total()))
  }

  # observe status
  observe({
    poll_while_running(batch_process)
    req(ctx$nclicks() != 0)
    # is cancel_batch_clicked
    if (cancel_batch_clicked()) {
      batch_process()$cancel()
      setup_batch_done(TRUE)
      cancel_batch_clicked(FALSE)
      ctx$nclicks(0)
      batch_process(NULL)
      batch_message("")
      return(NULL)
    }
    update_status()
  })

  get_data <- function() {
    req(batch_process()$is_done())
    batch_process()$collect()
    raw <- try(batch_process()$get_result())
    batch_process(NULL)
    if (inherits(raw, "try-error") || inherits(raw, "ErrorClass")) {
      print_error(if (inherits(raw, "ErrorClass")) raw$message else "Error in background process")
      return(NULL)
    }
    values <- seperate_batch_results(Filter(Negate(is.null), raw))
    e <- try({
      state_plots <- plotStatesBatch(values, ctx$spec$case)
      i_param_plots <- plotIParamsBatch(values, ctx$spec$case)
      ka_plots <- plotKaBatch(values, ctx$spec$case)
      metrices_plots <- plotMetricesBatch(values)
      hd_d_plots <- plotSpeciesBatch(values, ctx$spec$case)
    })
    if (inherits(e, "try-error")) {
      print_noti("Run failed", type = "warning")
      return(NULL)
    }
    ctx$set_res("pso_batch", as_pso_batch_result(
      values, state_plots, i_param_plots, ka_plots, metrices_plots, hd_d_plots
    ))
  }

  # observe results
  observe({
    poll_while_running(batch_process)
    if (batch_process_done() && !batch_collected()) {
      batch_message("")
      get_data()
      batch_collected(TRUE)
    }
  })

  batch_result <- function() {
    req(ctx$has_res("pso_batch"))
    ctx$get_res("pso_batch")
  }

  output$Ka_main_plot <- renderPlot({
    batch_result()@ka_plots[[1]]
  })
  output$Ka_dataset_plot <- renderPlot({
    batch_result()@ka_plots[[2]][[batch_state$current_dataset]]
  })
  output$hd_d_dataset_plot <- renderPlot({
    batch_result()@hd_d_plots[[batch_state$current_dataset]]
  })
  output$I_dataset_signal_plot <- renderPlot({
    batch_result()@i_param_plots[[batch_state$current_dataset]][[batch_state$current_signal]]
  })
  output$Signal_dataset_signal_plot <- renderPlot({
    batch_result()@state_plots[[batch_state$current_dataset]][[batch_state$current_signal]]
  })

  observeEvent(input$previous_dataset, ignoreInit = TRUE, {
    if (batch_state$current_dataset > 1L) {
      batch_state$current_dataset <- batch_state$current_dataset - 1L
      output$title_batch <- renderText(paste0("Dataset Nr.", batch_state$current_dataset))
    } else {
      showNotification("Already at the first dataset", type = "error", duration = 20)
    }
  })
  observeEvent(input$next_dataset, ignoreInit = TRUE, {
    s <- length(ctx$df_list())
    if (batch_state$current_dataset < s) {
      batch_state$current_dataset<-batch_state$current_dataset + 1L
      output$title_batch <- renderText(paste0("Dataset Nr.", batch_state$current_dataset))
    } else {
      showNotification("Already at the last dataset", type = "error", duration = 20)
    }
  })

  observeEvent(input$previous_signal_batch, ignoreInit = TRUE, {
    if (batch_state$current_signal > 1L) {
      batch_state$current_signal <- batch_state$current_signal - 1L
    } else {
      showNotification("Already at the first signal", type = "error", duration = 20)
    }
  })
  observeEvent(input$next_signal_batch, ignoreInit = TRUE, {
    if (batch_state$current_signal < ctx$nsigs()) {
      batch_state$current_signal <-batch_state$current_signal + 1L
    } else {
      showNotification("Already at the last signal", type = "error", duration = 20)
    }
  })

  output$batch_download <- downloadHandler(
    filename = function() {
      "result.xlsx"
    },
    content = function(file) {
      download_batch_file(ctx$spec$export_name, file, batch_result())
    }
  )

  list(
    collected = batch_collected,
    reset_view = function() {
      batch_state$current_dataset <- 1L
      batch_state$current_signal <- 1L
    }
  )
}

# VAPRO optimization of all datasets
#
# No replicate-seed axis (deterministic) and no I-bounds (profiled via NNLS)
server_vapro_batch <- function(input, output, session, ctx, inputs) {
  vapro_batch_collected <- reactiveVal(FALSE)
  vapro_batch_process <- reactiveVal()
  vapro_batch_setup_done <- reactiveVal(FALSE)
  vapro_batch_total <- reactiveVal(1L)
  vapro_batch_progress_count <- reactiveVal(0L)
  vapro_batch_dataset_idx <- reactiveVal(1L)
  last_vapro_batch_progress_pos <- reactiveVal(0)

  vapro_batch_message <- function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldVaproBatch"),
      list(message = message)
    )
    return(NULL)
  }

  vapro_batch_progress_text <- function(done, total) {
    pct <- if (total > 0) round(100 * done / total) else 0
    bar_done <- strrep("=", done)
    bar_todo <- strrep(" ", max(total - done, 0))
    sprintf("[%s%s] %d%% (%d/%d datasets)", bar_done, bar_todo, pct, done, total)
  }

  check_inputs_vapro_batch <- function() {
    rwn(length(ctx$df_list()) > 0,
      "The dataset list seems to be empty. Please upload a file")
    inputs$check_inputs_vapro()
  }

  observeEvent(input$Start_Vapro_Batch, ctx$confirm_run("vapro_batch", function() {
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    check_inputs_vapro_batch()
    lb <- inputs$create_ka_lb()
    ub <- inputs$create_ka_ub()
    additionalParameters <- inputs$create_additional_parameters()
    nGrid <- inputs$create_nGrid()
    dfs <- ctx$df_list()

    writeLines(character(0), ctx$progress_file)
    last_vapro_batch_progress_pos(0)
    e <- try(ctx$task$start(
      function(case, lb, ub, dfs, ap, nGrid, progress_file) {
        con <- file(progress_file, open = "at")
        sink(con, type = "output")
        on.exit({
          sink(type = "output")
          close(con)
        }, add = TRUE)
        results <- vector("list", length(dfs))
        for (i in seq_along(dfs)) {
          res <- tryCatch(
            tsf::opti_vapro(case, lb, ub, dfs[[i]], ap, nGrid),
            error = function(e) NULL
          )
          # The app does not show these, sending them would only delay the results.
          # A failed fit is an ErrorClass object and not a list.
          if (is.list(res)) res[c("signal_plots", "d_hd_plot")] <- NULL
          # results[[i]] <- NULL would remove the entry of a failed fit
          results[i] <- list(res)
          cat(i, "\n")
          flush(stdout())
        }
        results
      },
      args = list(
        case = ctx$spec$case, lb = lb, ub = ub, dfs = dfs,
        ap = additionalParameters, nGrid = nGrid,
        progress_file = ctx$progress_file
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots("vapro_batch"))
    vapro_batch_setup_done(FALSE)
    vapro_batch_collected(FALSE)
    vapro_batch_process(ctx$task)
    vapro_batch_progress_count(0L)
    vapro_batch_total(length(dfs))
    vapro_batch_dataset_idx(1L)
    ctx$nclicks(ctx$nclicks() + 1)
    vapro_batch_message(vapro_batch_progress_text(0L, length(dfs)))
    vapro_batch_setup_done(TRUE)
    NULL
  }))

  observeEvent(input$cancel_vapro_batch, {
    req(ctx$nclicks() != 0)
    req(!is.null(vapro_batch_process()))
    vapro_batch_process()$cancel()
    vapro_batch_process(NULL)
    ctx$nclicks(0)
    vapro_batch_message("")
  })

  vapro_batch_process_done <- function() {
    req(vapro_batch_setup_done())
    req(length(vapro_batch_process()) > 0)
    req(vapro_batch_process()$is_done())
    ctx$nclicks(0)
    return(TRUE)
  }

  vapro_batch_results <- function() {
    req(ctx$has_res("vapro_batch"))
    ctx$get_res("vapro_batch")@results
  }

  get_vapro_batch_data <- function() {
    req(vapro_batch_process()$is_done())
    vapro_batch_process()$collect()
    res <- try(vapro_batch_process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (is.list(res)) {
      ctx$set_res("vapro_batch", as_vapro_batch_result(res))
    }
    vapro_batch_message("")
    vapro_batch_process(NULL)
  }

  # poll: live progress text while running
  observe({
    poll_while_running(vapro_batch_process)
    req(ctx$nclicks() != 0)
    info <- file.info(ctx$progress_file)
    if (!is.na(info$size) && info$size > last_vapro_batch_progress_pos()) {
      con <- file(ctx$progress_file, "rb")
      seek(con, last_vapro_batch_progress_pos())
      raw_new <- readChar(con, info$size - last_vapro_batch_progress_pos(), useBytes = TRUE)
      close(con)
      last_vapro_batch_progress_pos(info$size)
      lines <- strsplit(raw_new, "\n")[[1]]
      nums <- suppressWarnings(as.integer(lines))
      nums <- nums[!is.na(nums)]
      if (length(nums) > 0) {
        vapro_batch_progress_count(max(nums))
      }
    }
    vapro_batch_message(vapro_batch_progress_text(vapro_batch_progress_count(), vapro_batch_total()))
  })

  # observe results
  observe({
    poll_while_running(vapro_batch_process)
    if (vapro_batch_process_done() && !vapro_batch_collected()) {
      get_vapro_batch_data()
      vapro_batch_collected(TRUE)
    }
  })

  output$title_vapro_batch <- renderText(paste0("Dataset Nr.", vapro_batch_dataset_idx()))
  output$dataset_label_vapro_batch <- renderText(paste0("Dataset Nr.", vapro_batch_dataset_idx()))

  output$Ka_main_plot_vapro_batch <- renderPlot({
    results <- vapro_batch_results()
    rows <- lapply(seq_along(results), function(i) {
      res <- results[[i]]
      if (is.null(res)) {
        return(NULL)
      }
      data.frame(dataset = i, param_name = names(res$parameter)[1], value = res$parameter[[1]])
    })
    rows <- Filter(Negate(is.null), rows)
    req(length(rows) > 0)
    plot_df <- Reduce(rbind, rows)
    ggplot(plot_df, aes(x = factor(dataset), y = value)) +
      geom_point(size = 3) +
      labs(x = "Dataset", y = plot_df$param_name[1]) +
      tsf_plot_theme()
  })

  output$summary_table_vapro_batch <- renderDT({
    res <- vapro_batch_results()[[vapro_batch_dataset_idx()]]
    req(!is.null(res))
    params <- res$parameter
    names(params)[seq_along(ctx$spec$ka)] <- ka_column_names(ctx$spec)
    datatable(params, escape = FALSE, caption = "VAPRO parameter estimates") |>
      formatSignif(columns = 1:ncol(params), digits = 3)
  })

  observeEvent(input$previous_dataset_vapro_batch, ignoreInit = TRUE, {
    if (vapro_batch_dataset_idx() > 1L) {
      vapro_batch_dataset_idx(vapro_batch_dataset_idx() - 1L)
    } else {
      showNotification("Already at the first dataset", type = "error", duration = 20)
    }
  })
  observeEvent(input$next_dataset_vapro_batch, ignoreInit = TRUE, {
    if (vapro_batch_dataset_idx() < vapro_batch_total()) {
      vapro_batch_dataset_idx(vapro_batch_dataset_idx() + 1L)
    } else {
      showNotification("Already at the last dataset", type = "error", duration = 20)
    }
  })

  output$vapro_batch_download <- downloadHandler(
    filename = function() "result_vapro_batch.csv",
    content = function(file) {
      write.table(vapro_batch_table(vapro_batch_results()), file, sep = ",", row.names = FALSE)
    }
  )

  list(
    collected = vapro_batch_collected,
    reset_view = function() vapro_batch_dataset_idx(1L)
  )
}
