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

  # data import
  # ============================================================================
  data <- reactiveValues(df = NULL, nsigs = 0L, from_eln = FALSE)
  data_batch <- reactiveValues(data_frames = NULL)
  nclicks <- reactiveVal(0)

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
    data$df <- df
    data$nsigs <- ncol(df) - 1L
    data$from_eln <- FALSE
    output$df <- renderDT(data$df)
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
    data_batch$data_frames <- list_dataframes
    data$nsigs <- ncol(list_dataframes[[1]]) - 1L
    data$from_eln <- FALSE
    active_dataset(1L)
    data$df <- list_dataframes[[1]]
    output$active_df <- renderDT(data$df)
    output$df <- renderDT(data$df)
  }

  # New data invalidates every result of every model, so the user has to
  # confirm before they are deleted. The file is validated first so that a
  # broken upload never costs any results.
  pending_upload <- reactiveVal(NULL)

  request_upload <- function(commit) {
    if (nclicks() != 0) {
      print_noti("Please stop the running analysis before uploading new data", type = "warning")
      return()
    }
    has_results <- any(vapply(models, function(m) m$has_results(), logical(1)))
    if (!has_results) {
      commit()
      return()
    }
    pending_upload(commit)
    showModal(modalDialog(
      title = "Delete all results?",
      p("Uploading new data deletes all results of all models",
        "(optimizations, sensitivity, uncertainty and batch analyses)."),
      p("Save the results you want to keep before you continue."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_new_upload", "Delete results and upload",
          icon = icon("trash"), class = "btn-danger"
        )
      ),
      easyClose = FALSE
    ))
  }

  observeEvent(input$confirm_new_upload, {
    req(pending_upload())
    commit <- pending_upload()
    pending_upload(NULL)
    removeModal()
    for (m in models) m$clear_all()
    commit()
  })

  observeEvent(input$upload, {
    req(input$upload)
    df <- load_single(input$upload$datapath)
    req(!is.null(df))
    request_upload(function() commit_single(df))
  })

  observeEvent(input$upload_batch, {
    req(input$upload_batch)
    list_dataframes <- load_batch(input$upload_batch$datapath)
    req(!is.null(list_dataframes))
    request_upload(function() commit_batch(list_dataframes))
  })

  active_dataset <- reactiveVal(1L)

  output$active_dataset_label <- renderText({
    n <- length(data_batch$data_frames)
    if (n == 0L) return("No batch data loaded")
    sprintf("Dataset %d of %d", active_dataset(), n)
  })

  observeEvent(input$previous_dataset_import, {
    if (active_dataset() > 1L) {
      active_dataset(active_dataset() - 1L)
    } else {
      showNotification("Already at the first dataset", type = "error")
    }
  })

  observeEvent(input$next_dataset_import, {
    if (active_dataset() < length(data_batch$data_frames)) {
      active_dataset(active_dataset() + 1L)
    } else {
      showNotification("Already at the last dataset", type = "error")
    }
  })

  observeEvent(active_dataset(), ignoreInit = TRUE, {
    req(is.list(data_batch$data_frames))
    req(active_dataset() <= length(data_batch$data_frames))
    data$df <- data_batch$data_frames[[active_dataset()]]
    output$active_df <- renderDT(data$df)
    output$df <- renderDT(data$df)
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
    data$df <- res$dfs[[1]]
    data$nsigs <- 1L
    data$from_eln <- TRUE
    if (length(res$dfs) > 1) {
      data_batch$data_frames <- res$dfs
      active_dataset(1L)
      output$active_df <- renderDT(data$df)
    }
    output$df <- renderDT(data$df)
    eln_prefill_inputs(session, res$model, res$constants)
    bslib::nav_select("Sidebar", res$model, session = session)
  })

  models <- lapply(names(MODEL_UI_SPECS), function(id) {
    server_opti_sensi_batch(id, data, data_batch, nclicks, task, progress_file)
  })
}
