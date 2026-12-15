# Inputs which exist once per model: constants, Ka boundaries, signal
# boundaries and the settings of the methods. Returns the functions which
# check and read them.
server_inputs <- function(input, output, session, ctx) {
  id <- ctx$id

  # Render parameter boundaries
  # ===============================================================================
  # Shared by single and batch PSO runs
  parameter_state <- reactiveValues(idx = 1L, Is = list(), confirmed = list(), Is_old = list())

  build_i_inputs <- function() {
    list(
      lb_I0  = input$I0_lb,  ub_I0  = input$I0_ub,
      lb_IHD = input$IHD_lb, ub_IHD = input$IHD_ub,
      lb_ID  = input$ID_lb,  ub_ID  = input$ID_ub
    )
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
    lb_I0 <- 0; ub_I0 <- 10^8;
    lb_IHD <- 0; ub_IHD <- 10^8;
    lb_ID <- 0; ub_ID <- 10^8;

    if (length(parameter_state$Is) >= parameter_state$idx) {
      Is <- parameter_state$Is[[parameter_state$idx]]
      lb_I0 <- Is[["lb_I0"]]
      ub_I0 <- Is[["ub_I0"]]
      lb_IHD <- Is[["lb_IHD"]]
      ub_IHD <- Is[["ub_IHD"]]
      lb_ID <- Is[["lb_ID"]]
      ub_ID <- Is[["ub_ID"]]
    }

    div(
      class = "border-top pt-2 mt-2",
      div(
        div(class = "d-flex justify-content-between align-items-center mb-2",
          span(sprintf("I parameters — signal %s", parameter_state$idx), class = "fw-semibold"),
          uiOutput(NS(id, "Confirmed_I"), inline = TRUE)
        ),
        textInput(NS(id, "I0_lb"), "I(0) value lower boundary", value = lb_I0) |> tagAppendAttributes(title = "Lower bound for I(0). Use 0 if unknown."),
        textInput(NS(id, "I0_ub"), "I(0) value upper boundary", value = ub_I0) |> tagAppendAttributes(title = "Upper bound for I(0). Use 10^8 if unknown."),
        textInput(NS(id, "IHD_lb"),
          label = tagList(
            "I(HD) value lower boundary [1/M]",
            actionButton(NS(id, "AdviceUBIHD"), NULL,
              icon = icon("circle-question"),
              class = "btn-link btn-sm p-0 ms-1"
            )
          ), value = lb_IHD
        ) |> tagAppendAttributes(title = "Lower bound for I(HD). Use 0 if unknown."),
        textInput(NS(id, "IHD_ub"), "I(HD) value upper boundary [1/M]", value = ub_IHD) |> tagAppendAttributes(title = "Upper bound for I(HD). Use 10^8 if unknown."),
        textInput(NS(id, "ID_lb"), "I(D) value lower boundary [1/M]", value = lb_ID) |> tagAppendAttributes(title = "Lower bound for I(D). Use 0 if unknown."),
        textInput(NS(id, "ID_ub"), "I(D) value upper boundary [1/M]", value = ub_ID) |> tagAppendAttributes(title = "Upper bound for I(D). Use 10^8 if unknown."),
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

  observeEvent(input$AdviceUBIHD, {
    showModal(modalDialog(
      title = "Help",
      HTML("Set upper boundary to IHD * conc ≈ Signal"),
      easyClose = TRUE,
      footer = NULL
    ))
  })

  # Check and read the inputs
  # ===============================================================================
  model_spec <- MODEL_UI_SPECS[[id]]

  check_constants <- function() {
    labels <- c(H0 = "the Host", D0 = "the Dye", G0 = "the Guest", kHD = "KaHD")
    for (name in names(model_spec$consts)) {
      rwn(input[[name]] != "", paste("Please enter a value for", labels[[name]]))
    }
  }

  check_ka_bounds <- function() {
    ka_name <- sub("^k", "Ka", model_spec$ka)
    rwn(input[[paste0(model_spec$ka, "_lb")]] != "",
      paste("Please enter a value for the lower boundary of", ka_name))
    rwn(input[[paste0(model_spec$ka, "_ub")]] != "",
      paste("Please enter a value for the upper boundary of", ka_name))
  }

  create_additional_parameters <- function() {
    convert_all_to_num(
      "Additional Parameters",
      unlist(lapply(names(model_spec$consts), function(name) input[[name]]))
    )
  }

  create_ka_lb <- function() {
    convert_all_to_num("lower boundary", input[[paste0(model_spec$ka, "_lb")]])
  }

  create_ka_ub <- function() {
    convert_all_to_num("upper boundary", input[[paste0(model_spec$ka, "_ub")]])
  }

  check_signal_bounds <- function() {
    Is <- parameter_state$Is
    rwn(length(Is) == ctx$nsigs(), "The I parameter boundaries are not defined for all signals")
    lapply(Is, function(I) {
      rwn(!is.null(I), "Not all I parameter boundaries are set")
      rwn(I$lb_I0 != "", sprintf("Please set the lower bound for I0 for signal Nr.%s", parent.frame()$i[]))
      rwn(I$ub_I0 != "", sprintf("Please set the upper bound for I0 for signal Nr.%s", parent.frame()$i[]))
      rwn(I$lb_IHD != "", sprintf("Please set the lower bound for IHD for signal Nr.%s", parent.frame()$i[]))
      rwn(I$ub_IHD != "", sprintf("Please set the upper bound for IHD for signal Nr.%s", parent.frame()$i[]))
      rwn(I$lb_ID != "", sprintf("Please set the lower bound for ID for signal Nr.%s", parent.frame()$i[]))
      rwn(I$ub_ID != "", sprintf("Please set the upper bound for ID for signal Nr.%s", parent.frame()$i[]))
    })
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

  create_lb <- function() {
    is <- parameter_state$Is
    par_names <- c("I(0)", "I(HD) [1/M]", "I(D) [1/M]")
    if (length(is) == 1) {
      i_lbs <- is[[1]][c(1, 3, 5)]
      names(i_lbs) <- par_names
    } else {
      i_lbs <- lapply(seq_along(is), function(sig) {
        lbs <- unlist(is[[sig]])[c(1, 3, 5)]
        names(lbs) <- paste0("Sig. Nr.", sig, " ", par_names)
        lbs
      }) |> unlist()
    }
    convert_all_to_num(
      "lower boundaries",
      input[[paste0(model_spec$ka, "_lb")]], i_lbs
    )
  }

  create_ub <- function() {
    is <- parameter_state$Is
    par_names <- c("I(0)", "I(HD) [1/M]", "I(D) [1/M]")
    if (length(is) == 1) {
      i_ubs <- is[[1]][c(2, 4, 6)]
      names(i_ubs) <- par_names
    } else {
      i_ubs <- lapply(seq_along(is), function(sig) {
        ubs <- unlist(is[[sig]])[c(2, 4, 6)]
        names(ubs) <- paste0("Sig. Nr.", sig, " ", par_names)
        ubs
      }) |> unlist()
    }
    convert_all_to_num(
      "upper boundaries",
      input[[paste0(model_spec$ka, "_ub")]], i_ubs
    )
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
