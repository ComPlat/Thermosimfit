# Inputs which exist once per model: constants, Ka boundaries, signal
# boundaries and the settings of the methods. Returns the functions which
# check and read them.
server_inputs <- function(input, output, session, ctx) {
  id <- ctx$id
  spec <- ctx$spec

  # Render parameter boundaries
  # ===============================================================================
  # Shared by single and batch PSO runs
  parameter_state <- reactiveValues(idx = 1L, Is = list(), confirmed = list(), Is_old = list())

  build_i_inputs <- function() {
    sapply(names(default_signal_bounds(spec)), function(name) input[[name]], simplify = FALSE)
  }

  output$Confirmed_I <- renderUI({
    class <- "badge text-bg-secondary"
    status <- "Not confirmed"
    if (length(parameter_state$Is) >= parameter_state$idx) {
      if (parameter_state$confirmed[[parameter_state$idx]]) {
        old <- parameter_state$Is_old[[parameter_state$idx]]
        current <- build_i_inputs()
        if (all(unlist(Map(`==`, old, current)))) {
          class <- "badge text-bg-success"
          status <- "confirmed"
        } else {
          class <- "badge text-bg-info"
          status <- "edited"
        }
      }
    }
    tags$span(
      status,
      class = class,
      style = "font-size:12px; padding:2px 6px; border-radius:999px; margin-left:.5rem;"
    )
  })

  output$BOUNDS_I <- renderUI({
    bounds <- default_signal_bounds(spec)
    if (length(parameter_state$Is) >= parameter_state$idx) {
      bounds <- parameter_state$Is[[parameter_state$idx]]
    }

    div(
      class = "border-top pt-2 mt-2",
      div(
        div(class = "d-flex justify-content-between align-items-center mb-2",
          span(sprintf("I parameters — signal %s", parameter_state$idx), class = "fw-semibold"),
          uiOutput(NS(id, "Confirmed_I"), inline = TRUE)
        ),
        signal_bound_inputs(id, spec, bounds),
        actionButton(
          inputId = NS(id, "Confirm"),
          label = "Confirm boundaries",
          class = "btn-primary btn-sm w-100 mb-2"
        ),
        div(
          class = "d-flex gap-2",
          actionButton(
            inputId = NS(id, "PreviousIParameter"),
            label = "Previous",
            icon = icon("chevron-left"),
            class = "btn-outline-secondary btn-sm flex-fill"
          ),
          actionButton(
            inputId = NS(id, "NextIParameter"),
            label = "Next",
            icon = icon("chevron-right"),
            class = "btn-outline-secondary btn-sm flex-fill"
          )
        )
      )
    )
  })

  observeEvent(input$Confirm, ignoreInit = TRUE, {
    idx <- parameter_state$idx
    parameter_state$Is[[idx]] <- build_i_inputs()
    parameter_state$Is_old[[idx]] <- parameter_state$Is[[idx]]
    parameter_state$confirmed[[idx]] <- TRUE
  })

  observeEvent(input$NextIParameter, ignoreInit = TRUE, {
    if (parameter_state$idx < ctx$nsigs()) {
      parameter_state$idx <- parameter_state$idx + 1L
    } else {
      showNotification("Already at the last signal",
        type = "error", duration = 20
      )
    }
  })

  observeEvent(input$PreviousIParameter, ignoreInit = TRUE, {
    if (parameter_state$idx > 1L) {
      parameter_state$idx <- parameter_state$idx - 1L
    } else {
      showNotification("Already at the first signal",
        type = "error", duration = 20
      )
    }
  })

  observeEvent(input$helpButton, {
    showModal(modalDialog(
      title = "Help",
      HTML("Conduct two optimizations. First with wide boundaries. \n
        Afterwards chose narrow boundaries based on the result of the first optimization."),
      easyClose = TRUE,
      footer = NULL
    ))
  })

  lapply(Filter(has_bound_advice, spec$signal), function(signal) {
    observeEvent(input[[paste0("AdviceUB", signal)]], {
      showModal(modalDialog(
        title = "Help",
        HTML(sprintf("Set upper boundary to %s * conc ≈ Signal", signal)),
        easyClose = TRUE,
        footer = NULL
      ))
    })
  })

  # Check and read the inputs
  # ===============================================================================
  check_constants <- function() {
    labels <- c(H0 = "the Host", D0 = "the Dye", G0 = "the Guest", kHD = "KaHD")
    for (name in names(spec$consts)) {
      rwn(input[[name]] != "", paste("Please enter a value for", labels[[name]]))
    }
  }

  check_ka_bounds <- function() {
    for (ka in spec$ka) {
      ka_name <- sub("^k", "Ka", ka)
      rwn(input[[paste0(ka, "_lb")]] != "",
        paste("Please enter a value for the lower boundary of", ka_name))
      rwn(input[[paste0(ka, "_ub")]] != "",
        paste("Please enter a value for the upper boundary of", ka_name))
    }
  }

  create_additional_parameters <- function() {
    convert_all_to_num(
      "Additional Parameters",
      unlist(lapply(names(spec$consts), function(name) input[[name]]))
    )
  }

  # bound: "lb" or "ub"
  read_ka_bounds <- function(bound) {
    unlist(lapply(spec$ka, function(ka) input[[paste0(ka, "_", bound)]]))
  }

  create_ka_lb <- function() {
    convert_all_to_num("lower boundary", read_ka_bounds("lb"))
  }

  create_ka_ub <- function() {
    convert_all_to_num("upper boundary", read_ka_bounds("ub"))
  }

  check_signal_bounds <- function() {
    Is <- parameter_state$Is
    rwn(length(Is) == ctx$nsigs(), "The I parameter boundaries are not defined for all signals")
    for (i in seq_along(Is)) {
      rwn(!is.null(Is[[i]]), "Not all I parameter boundaries are set")
      for (signal in spec$signal) {
        rwn(Is[[i]][[paste0(signal, "_lb")]] != "",
          sprintf("Please set the lower bound for %s for signal Nr.%s", signal, i))
        rwn(Is[[i]][[paste0(signal, "_ub")]] != "",
          sprintf("Please set the upper bound for %s for signal Nr.%s", signal, i))
      }
    }
  }

  check_inputs <- function() {
    rwn(!is.na(input$npop),
      "Please enter a value for number of particles")
    rwn(!is.na(input$ngen),
      "Please enter a value for the number of generations")
    rwn(is_integer(input$npop),
      "Please enter an integer value for number of particles")
    rwn(is_integer(input$ngen),
      "Please enter an integer value for number of generations")
    rwn(!is.na(input$threshold),
      "Please enter a value for the error threshold")

    check_signal_bounds()
    check_constants()
    check_ka_bounds()
  }

  read_signal_bounds <- function(bound) {
    Is <- parameter_state$Is
    unlist(lapply(seq_along(Is), function(sig) {
      values <- unlist(Is[[sig]][paste0(spec$signal, "_", bound)])
      names(values) <- paste0(
        if (length(Is) > 1) paste0("Sig. Nr.", sig, " "),
        signal_label(spec$signal), signal_unit(spec$signal)
      )
      values
    }))
  }

  create_lb <- function() {
    convert_all_to_num("lower boundaries", read_ka_bounds("lb"), read_signal_bounds("lb"))
  }

  create_ub <- function() {
    convert_all_to_num("upper boundaries", read_ka_bounds("ub"), read_signal_bounds("ub"))
  }

  # VAPRO only searches the nonlinear binding constant (Ka/Kg); I0/IHD/ID
  # are profiled out via NNLS, so no I-parameter boundaries are needed.
  check_inputs_vapro <- function() {
    rwn(!is.na(input$nGrid),
      "Please enter a value for the number of VAPRO grid points")
    rwn(is_integer(input$nGrid),
      "Please enter an integer value for the number of VAPRO grid points")

    check_constants()
    check_ka_bounds()
  }

  create_nGrid <- function() {
    convert_num_to_int(input$nGrid)
  }

  create_npop <- function() {
    npop <- convert_num_to_int(input$npop)
    return(npop)
  }

  create_ngen <- function() {
    ngen <- convert_num_to_int(input$ngen)
    return(ngen)
  }

  create_topology <- function() {
    topo <- input$topology
    return(topo)
  }

  create_error_threshold <- function() {
    et <- input$threshold
    return(et)
  }

  reset_signal_bounds <- function() {
    parameter_state$idx <- 1L
    parameter_state$Is <- list()
    parameter_state$confirmed <- list()
    parameter_state$Is_old <- list()
  }

  list(
    check_inputs = check_inputs,
    check_inputs_vapro = check_inputs_vapro,
    create_additional_parameters = create_additional_parameters,
    create_lb = create_lb,
    create_ub = create_ub,
    create_ka_lb = create_ka_lb,
    create_ka_ub = create_ka_ub,
    create_nGrid = create_nGrid,
    create_npop = create_npop,
    create_ngen = create_ngen,
    create_topology = create_topology,
    create_error_threshold = create_error_threshold,
    reset_signal_bounds = reset_signal_bounds
  )
}
