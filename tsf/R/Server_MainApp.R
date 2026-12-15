# Shared state of all modules: running task counter, uploaded data and one
# ModelResults per model
create_state <- function() {
  reactiveValues(
    nclicks = 0,
    data = NULL,
    results = sapply(names(MODEL_SPECS),function(id) new("ModelResults"), simplify = FALSE)
  )
}

server <- function(input, output, session) {
  isolate({
    send_and_read_info(paste0("add:", session$token))
  })

  task <- Task$new()
  progress_file <- file.path(tempdir(), paste0("tsf_progress_", session$token, ".log"))
  file.create(progress_file)

  onSessionEnded(function() {
    isolate({
      send_and_read_info(paste0("remove:", session$token))
    })
    task$destructor()
    unlink(progress_file)
  })

  # Keeps the last model while the data import is shown
  model_menu_title <- reactiveVal("Choose model")
  observeEvent(input$Sidebar, {
    spec <- MODEL_SPECS[[input$Sidebar]]
    if (!is.null(spec)) model_menu_title(paste("Model:", spec$title))
  })
  output$model_menu_title <- renderText(model_menu_title())

  # data import
  # ============================================================================
  state <- create_state()

  output$df <- renderDT({
    req(state$data)
    active_df(state$data)
  })
  output$active_df <- renderDT({
    req(batch_datasets(state$data))
    active_df(state$data)
  })

  load_single <- function(path) {
    df <- importData(path)
    if (!is.data.frame(df)) {
      if (is(df, "ErrorClass")) {
        print_noti(df$message, duration = 0)
      }
      print_noti("File cannot be used. Upload into R failed!", duration = 0)
      return(NULL)
    }
    if (ncol(df) < 2) {
      print_noti("Data has wrong dimensions, at least two columns were expected", duration = 0)
      return(NULL)
    }
    if (anyNA(df)) {
      print_noti("Data contains non-numeric or missing values", duration = 0)
      return(NULL)
    }
    names(df)[1] <- "var"
    names(df)[2:ncol(df)] <- paste0("signal", seq_len(ncol(df) - 1L))
    df
  }

  commit_single <- function(df) {
    state$data <- input_data(list(df))
  }

  load_batch <- function(path) {
    list_dataframes <- try(importDataBatch(path), silent = TRUE)
    error <- NULL
    if (!is.list(list_dataframes) || length(list_dataframes) == 0) {
      error <- "File cannot be used. Upload into R failed!"
    }
    for (i in seq_along(list_dataframes)) {
      df <- list_dataframes[[i]]
      prefix <- paste0("Measurement Nr. ", i, ": ")
      if (!is.data.frame(df)) {
        error <- paste0(prefix, "cannot be used. Upload into R failed!")
      } else if (ncol(df) < 2) {
        error <- paste0(prefix, "data has wrong dimensions, at least two columns were expected")
      } else if (nrow(df) == 0) {
        error <- paste0(prefix, "data has 0 rows")
      } else if (anyNA(df)) {
        error <- paste0(prefix, "data contains non-numeric or missing values")
      } else if (ncol(df) != ncol(list_dataframes[[1]])) {
        error <- paste0(prefix, "number of signals differs from the first measurement")
      }
      if (!is.null(error)) break
    }
    if (!is.null(error)) {
      print_noti(error, duration = 0)
      return(NULL)
    }
    list_dataframes
  }

  commit_batch <- function(list_dataframes) {
    state$data <- input_data(list_dataframes, batch = TRUE)
  }

  # Changing the data invalidates results of every model; the user confirms
  # before they are deleted. Uploads are validated first so that a broken
  # file never costs any results.
  pending_change <- reactiveVal(NULL)

  # Has to run after the new data is in the state
  reset_views <- function() {
    for (m in models) m$reset_view()
  }

  request_data_change <- function(slots, change, reset_view = FALSE) {
    if (state$nclicks != 0) {
      print_noti("Please stop the running analysis before changing the data", type = "warning")
      return()
    }
    affected <- lapply(state$results, filled_slots, slots)
    labels <- unlist(lapply(names(affected), function(id) {
      if (length(affected[[id]]) == 0) return(NULL)
      paste0(MODEL_SPECS[[id]]$title, ": ", RESULT_LABELS[affected[[id]]])
    }))
    if (length(labels) == 0) {
      change()
      if (reset_view) reset_views()
      return()
    }
    pending_change(list(slots = slots, change = change, reset_view = reset_view))
    showModal(delete_results_modal("confirm_data_change", "Delete results?", labels))
  }

  observeEvent(input$confirm_data_change, {
    pending <- pending_change()
    req(pending)
    pending_change(NULL)
    removeModal()
    state$results <- lapply(state$results, clear_slots, pending$slots)
    pending$change()
    if (pending$reset_view) reset_views()
  })

  observeEvent(input$upload, {
    req(input$upload)
    df <- load_single(input$upload$datapath)
    req(!is.null(df))
    request_data_change(names(RESULT_LABELS), function() commit_single(df), reset_view = TRUE)
  })

  observeEvent(input$upload_batch, {
    req(input$upload_batch)
    list_dataframes <- load_batch(input$upload_batch$datapath)
    req(!is.null(list_dataframes))
    request_data_change(names(RESULT_LABELS), function() commit_batch(list_dataframes), reset_view = TRUE)
  })

  output$active_dataset_label <- renderText({
    n <- length(batch_datasets(state$data))
    if (n == 0L) return("No batch data loaded")
    sprintf("Dataset %d of %d", state$data@active, n)
  })

  # Only the single-run results belong to the active dataset
  switch_dataset <- function(i) {
    request_data_change(SINGLE_RUN_SLOTS, function() {
      state$data <- set_active(state$data, i)
    })
  }

  observeEvent(input$previous_dataset_import, {
    req(batch_datasets(state$data))
    if (state$data@active > 1L) {
      switch_dataset(state$data@active - 1L)
    } else {
      showNotification("Already at the first dataset", type = "error")
    }
  })

  observeEvent(input$next_dataset_import, {
    n <- length(batch_datasets(state$data))
    req(n > 0L)
    if (state$data@active < n) {
      switch_dataset(state$data@active + 1L)
    } else {
      showNotification("Already at the last dataset", type = "error")
    }
  })

  # ELN import
  # ============================================================================
  if (Sys.getenv("RUN_MODE") == "SERVER") observeEvent(session$clientData$url_search, once = TRUE, {
    if (!identical(getQueryString(session)$method, "BindingIsotherm")) {
      return()
    }
    if (!requireNamespace("COMELN", quietly = TRUE)) {
      print_noti(paste(
        "ELN import requires the 'COMELN' package.",
        'Install it via remotes::install_github("ComPlat/OpenStats", subdir = "comeln")'
      ), duration = 0)
      return()
    }
    path <- getExportedValue("COMELN", "download")(session, tempdir())
    res <- parse_eln_payload(path)
    unlink(path)
    if (is(res, "ErrorClass")) {
      print_noti(res$message, duration = 0)
      return()
    }
    state$data <- input_data(res$dfs, batch = length(res$dfs) > 1, from_eln = TRUE, n_sigs = 1L)
    reset_views()
    eln_prefill_inputs(session, res$model, res$constants)
    bslib::nav_select("Sidebar", res$model, session = session)
  })

  models <- lapply(names(MODEL_SPECS),function(id) {
    server_opti_sensi_batch(id, state, task, progress_file)
  })
}
