# One instance per model. The parts live in Server_Inputs.R, Server_PSO.R,
# Server_VAPRO.R, Server_Sensitivity.R, Server_Batch.R and
# Server_Uncertainty.R; ctx holds what all of them share.
server_opti_sensi_batch <- function(id, state, task, progress_file) {
  df <- reactive(active_df(state$data))
  nsigs <- reactive(if (is.null(state$data)) 0L else state$data@n_sigs)
  from_eln <- reactive(!is.null(state$data) && state$data@from_eln)
  df_list <- reactive(batch_datasets(state$data))
  nclicks <- function(value) {
    if (missing(value)) return(state$nclicks)
    state$nclicks <- value
  }
  get_res <- function(name) slot(state$results[[id]], name)
  has_res <- function(name) !is.null(get_res(name))
  # isolate: the writing observers must not depend on state$results,
  # otherwise every new result of any model would re-run them
  set_res <- function(name, value) {
    results <- isolate(state$results)
    results[[id]] <- set_result(results[[id]], name, value)
    state$results <- results
  }
  clear_res <- function(slots) {
    results <- isolate(state$results)
    results[[id]] <- clear_slots(results[[id]], slots)
    state$results <- results
  }

  get_Model <- function() {
    if (id == "HG") {
      return("dba_host_const")
    } else if (id == "DBA") {
      return("dba_dye_const")
    } else if (id == "IDA") {
      return("ida")
    } else if (id == "GDA") {
      return("gda")
    }
  }

  get_Model_capital <- function() {
    if (id == "HG") {
      return("DBA (Host constant")
    } else if (id == "DBA") {
      return("DBA (Dye constant)")
    } else if (id == "IDA") {
      return("IDA")
    } else if (id == "GDA") {
      return("GDA")
    }
  }

  get_K_param <- function() {
    if (id == "HG" || id == "DBA") {
      return("K<sub>a</sub>(HD) [M]")
    } else if (id == "IDA" || id == "GDA") {
      return("K<sub>a</sub>(HG) [M]")
    }
  }

  moduleServer(id, function(input, output, session) {

    # Starting a task invalidates its own result and every result computed
    # from it; the user confirms before they are deleted. The task itself
    # deletes them once it really started, so rejected inputs cost nothing.
    pending_start <- reactiveVal(NULL)
    confirm_run <- function(slot, start) {
      if (nclicks() != 0) {
        print_noti("Already running analysis", type = "warning")
        return(NULL)
      }
      affected <- filled_slots(state$results[[id]], dependent_slots(slot))
      if (length(affected) == 0) {
        return(start())
      }
      pending_start(start)
      showModal(delete_results_modal(session$ns("confirm_run"),
        "Delete results?", unname(RESULT_LABELS[affected])
      ))
    }
    observeEvent(input$confirm_run, {
      start <- pending_start()
      req(start)
      pending_start(NULL)
      removeModal()
      start()
    })

    # Single / batch switch
    # ===============================================================================
    observe({
      toggleState(
        selector = sprintf("#%s input[value='batch']", session$ns("Scope")),
        condition = length(df_list()) > 0
      )
    })

    output$scope_label <- renderText({
      if (is.null(state$data)) return("No data loaded")
      n <- length(state$data@datasets)
      if (identical(input$Scope, "batch")) {
        sprintf("All %d datasets", n)
      } else {
        sprintf("Dataset %d of %d", state$data@active, n)
      }
    })

    # Tasks
    # ===============================================================================
    ctx <- list(
      id = id,
      task = task,
      progress_file = progress_file,
      # polling interval of the observers which wait for the background task
      invalid_time = reactiveVal(1100),
      df = df,
      df_list = df_list,
      nsigs = nsigs,
      nclicks = nclicks,
      get_res = get_res,
      has_res = has_res,
      set_res = set_res,
      clear_res = clear_res,
      confirm_run = confirm_run,
      get_Model = get_Model,
      get_Model_capital = get_Model_capital,
      get_K_param = get_K_param
    )

    inputs <- server_inputs(input, output, session, ctx)
    pso <- server_pso(input, output, session, ctx, inputs)
    vapro <- server_vapro(input, output, session, ctx, inputs)
    server_sensitivity(input, output, session, ctx,
      suffix = "", slot = "pso_sensitivity", source = "pso"
    )
    server_sensitivity(input, output, session, ctx,
      suffix = "_vapro", slot = "vapro_sensitivity", source = "vapro"
    )
    pso_batch <- server_pso_batch(input, output, session, ctx, inputs)
    vapro_batch <- server_vapro_batch(input, output, session, ctx, inputs)
    server_pso_uncertainty(input, output, session, ctx)
    server_vapro_uncertainty(input, output, session, ctx)

    # testServer only sees the variables of this function
    opti_collected <- pso$collected
    vapro_collected <- vapro$collected
    batch_collected <- pso_batch$collected
    vapro_batch_collected <- vapro_batch$collected

    # Send to ELN
    # ===============================================================================
    # In ELN mode every save button (see save_button) sends all results
    output$from_eln <- reactive(isTRUE(from_eln()))
    outputOptions(output, "from_eln", suspendWhenHidden = FALSE)

    collect_eln_results <- function() {
      uncertainty <- list(
        pso_direct = if (has_res("pso_uncertainty")) get_res("pso_uncertainty")@table,
        pso_batch = if (has_res("pso_batch_uncertainty")) get_res("pso_batch_uncertainty")@table,
        vapro_bootstrap = if (has_res("vapro_uncertainty")) get_res("vapro_uncertainty")@table
      )
      list(
        pso = get_res("pso_optimize"),
        vapro = get_res("vapro_optimize"),
        sensitivity_pso = get_res("pso_sensitivity"),
        sensitivity_vapro = get_res("vapro_sensitivity"),
        pso_batch = get_res("pso_batch"),
        vapro_batch = get_res("vapro_batch"),
        uncertainty = Filter(Negate(is.null), uncertainty)
      )
    }

    lapply(SAVE_BUTTON_IDS, function(button) {
      observeEvent(input[[paste0(button, "_eln")]], {
        eln_send_result(session, id, get_Model_capital(), collect_eln_results())
      })
    })

    # Used by the main server after new data was loaded
    # ===============================================================================
    reset_view <- function() {
      pso$reset_view()
      vapro$reset_view()
      pso_batch$reset_view()
      vapro_batch$reset_view()
      inputs$reset_signal_bounds()
      updateRadioButtons(session, "Scope",
        selected = if (length(df_list()) > 1) "batch" else "single"
      )
    }

    list(reset_view = reset_view)
  })
}
