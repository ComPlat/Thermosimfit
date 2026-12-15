# Sensitivity analysis, called once per method (source: "pso" or "vapro").
# The parameters, constants and error function are taken from that method's
# optimization.
server_sensitivity <- function(input, output, session, ctx, suffix, slot, source) {
  fit_slot <- paste0(source, "_optimize")
  sensi_message <- function(message) {
    session$sendCustomMessage(
      type = paste0(ctx$id, "updateFieldSense", if (suffix == "_vapro") "Vapro" else ""),
      list(message = message)
    )
    return(NULL)
  }
  sensi_collected <- reactiveVal(FALSE)
  sensi_process <- reactiveVal()
  sensi_cancel_clicked <- reactiveVal(FALSE)
  sensi_setup_done <- reactiveVal(FALSE)
  last_sensi_progress_pos <- reactiveVal(0)
  sensi_progress_count <- reactiveVal(0L)

  check_inputs_sensi <- function(suffix, fit_slot) {
    rwn(is_integer(input[[paste0("sens_bounds", suffix)]]),
      "Please enter an integer value for the sensitivity boundary")
    rwn(ctx$has_res(fit_slot),
      "Please run the optimization of this method first")
  }

  observeEvent(input[[paste0("Start_Sensi", suffix)]], ctx$confirm_run(slot, function() {
    if (ctx$nclicks() != 0) {
      print_noti("Already running analysis", type = "warning")
      return(NULL)
    }
    check_inputs_sensi(suffix, fit_slot)
    settings <- fit_settings(ctx$get_res(fit_slot))
    optim_params <- ctx$get_res(fit_slot)@parameter
    sense_bounds <- input[[paste0("sens_bounds", suffix)]]

    writeLines(character(0), ctx$progress_file)
    last_sensi_progress_pos(0)
    sensi_progress_count(0L)
    e <- try(ctx$task$start(
      function(case, optim_params, df, ap, sense_bounds, error_calc_fct, progress_file) {
        con <- file(progress_file, open = "at")
        sink(con, type = "output")
        on.exit({
          sink(type = "output")
          close(con)
        }, add = TRUE)
        tsf::sensitivity(case, optim_params, df, ap, sense_bounds, error_calc_fct = error_calc_fct)
      },
      args = list(
        case = ctx$get_Model(), optim_params = optim_params, df = ctx$df(),
        ap = settings$ap, sense_bounds = sense_bounds,
        error_calc_fct = settings$ecf, progress_file = ctx$progress_file
      )
    ), silent = TRUE)
    if (inherits(e, "try-error")) {
      print_noti("Background task is still busy, please retry shortly", type = "warning")
      return(NULL)
    }

    ctx$clear_res(dependent_slots(slot))
    sensi_setup_done(FALSE)
    sensi_process(ctx$task)
    sensi_collected(FALSE)
    ctx$invalid_time(1100)
    ctx$nclicks(ctx$nclicks() + 1)
    sensi_message("Initializing...")
    sensi_setup_done(TRUE)
    NULL
  }))

  sensi_process_done <- function() {
    req(sensi_setup_done())
    req(length(sensi_process()) > 0)
    req(sensi_process()$is_done())
    ctx$invalid_time(ctx$invalid_time() + 1000)
    ctx$nclicks(0)
    return(TRUE)
  }
  observeEvent(input[[paste0("cancel_sense", suffix)]], {
    if (suffix == "") {
      exportTestValues(
        cancel_sense_clicked = TRUE
      )
    }
    req(ctx$nclicks() != 0)
    req(!is.null(sensi_process()))
    sensi_cancel_clicked(TRUE)
  })

  observe({
    invalidateLater(ctx$invalid_time())
    req(ctx$nclicks() != 0)
    req(!is.null(sensi_process()))
    if (sensi_cancel_clicked()) {
      sensi_setup_done(TRUE)
      sensi_cancel_clicked(FALSE)
      ctx$nclicks(0)
      sensi_process()$cancel()
      sensi_message("")
      sensi_process(NULL)
      return(NULL)
    }
    # live status, same file-based mechanism as the Optimization tab
    info <- file.info(ctx$progress_file)
    req(!is.na(info$size))
    req(info$size > last_sensi_progress_pos())
    con <- file(ctx$progress_file, "rb")
    on.exit(close(con))
    seek(con, last_sensi_progress_pos())
    raw_new <- readChar(con, info$size - last_sensi_progress_pos(), useBytes = TRUE)
    last_sensi_progress_pos(info$size)
    lines <- strsplit(raw_new, "\n")[[1]]
    lines <- gsub('"', "", lines)
    lines <- gsub("\\[.*?\\] ", "", lines)
    nums <- suppressWarnings(as.integer(lines))
    nums <- nums[!is.na(nums)]
    if (length(nums) > 0) {
      sensi_progress_count(max(nums))
    }
    req(sensi_progress_count() > 0)
    sensi_message(paste0("Completed: ", sensi_progress_count(), "%"))
  })

  get_sensi_result <- function() {
    req(sensi_process()$is_done())
    sensi_process()$collect()
    res <- try(sensi_process()$get_result(), silent = TRUE)
    if (inherits(res, "try-error")) {
      print_error(conditionMessage(attr(res, "condition")))
    } else if (inherits(res, "ErrorClass")) {
      print_error(res$message)
    } else if (is.data.frame(res)) {
      ctx$set_res(slot, as_sensitivity_result(res, source))
    }
    sensi_message("")
    sensi_process(NULL)
  }

  observe({
    invalidateLater(ctx$invalid_time())
    if (sensi_process_done() && !sensi_collected()) {
      get_sensi_result()
      sensi_collected(TRUE)
    }
  })

  sensi_table <- function() {
    req(ctx$has_res(slot))
    ctx$get_res(slot)@table
  }

  output[[paste0("sensi_plot", suffix)]] <- renderPlot({
    # UI tests only cover the PSO instance; a second export would overwrite it
    if (suffix == "") {
      exportTestValues(
        sense_plot = {
          sensi_table()
        }
      )
    }
    plot_sensitivity_result(sensi_table())
  })

  output[[paste0("sensi_download", suffix)]] <- downloadHandler(
    filename = function() "result.zip",
    content = function(file) {
      table <- sensi_table()
      file <- normalizePath(file, mustWork = FALSE)
      tmp_dir <- tempfile()
      dir.create(tmp_dir)
      old_wd <- setwd(tmp_dir)
      on.exit(setwd(old_wd))
      write.table(table, "result.csv", sep = ",", row.names = FALSE, col.names = TRUE)
      ggsave("result.png", plot = plot_sensitivity_result(table), width = 8, height = 5)
      utils::zip(file, c("result.csv", "result.png"))
    }
  )
}
