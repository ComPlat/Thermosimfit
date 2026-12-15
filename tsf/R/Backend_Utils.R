`%||%` <- function(x, y) if (is.null(x)) y else x

getAST <- function(inp) {
  if (!is.call(inp)) {
    return(inp)
  }
  inp <- as.list(inp)
  # check if is function
  fct <- inp[[1]]
  allowed_fcts <- c( "-", "+", "*", "/","^")
  check <- deparse(fct)
  if ((check %in% allowed_fcts) == FALSE) {
    return(ErrorClass$new(paste0("Error: function ", check ," not allowed")))
  }
  lapply(inp, getAST)
}

importData <- function(path) {
  if (!is.character(path)) {
    return(ErrorClass$new("path is not of type character"))
  }
  df <- try(as.data.frame(readxl::read_excel(path, col_names = TRUE)), silent = TRUE)
  if (class(df) != "try-error") {
    return(df)
  }
  line <- readLines(path, n = 1)
  semicolon <- grepl(";", line)
  comma <- grepl(",", line)
  tab <- grepl("\t", line)
  seperator <- NULL
  if (semicolon == TRUE) {
    seperator <- ";"
  } else if (comma == TRUE) {
    seperator <- ","
  } else if (tab == TRUE) {
    seperator <- "\t"
  } else {
    return(ErrorClass$new("Could not identify seperator in file"))
  }
  header <- FALSE
  firstLine <- try(readLines(path, n = 1L))
  if (class(firstLine) == "try-error") {
    return(ErrorClass$new("Could not read first line of file"))
  }
  firstLine <- strsplit(firstLine, split = seperator)[[1]]
  firstLine <- as.numeric(firstLine)
  if (all(is.na(firstLine))) header <- TRUE
  df <- try(read.csv(path, header = header, sep = seperator))
  if (class(df) == "try-error") {
    return(ErrorClass$new("Could not import data"))
  }
  if (ncol(df) < 2) {
    return(ErrorClass$new("Data has wrong dimensions, at least two columns were expected"))
  }
  if (nrow(df) == 0) {
    return(ErrorClass$new("Data has 0 rows"))
  }
  if (nrow(df) > 10000) {
    return(ErrorClass$new("Data has more than 10000 rows"))
  }
  if (any(is.na(df))) {
    return(ErrorClass$new("Data contains missing values"))
  }
  if (!all(sapply(df, is.numeric))) {
    return(ErrorClass$new("Data contains non-numeric values"))
  }
  return(df)
}

ErrorClass <- R6::R6Class(
  "ErrorClass",
  public = list(
    message = NULL,
    object = NULL,
    initialize = function(message, object = NULL) {
      if (is.null(message)) {
        stop("No message object is passed. Undefined case")
      } else {
        self$message <- message
        if (!is.null(object)) {
          self$object <- object
        }
      }
    }
  )
)

Communicator <- R6::R6Class("Communicator",
  public = list(
    file = NULL,
    result = NULL,
    initialize = function() {
      self$file <- tempfile()
      self$result <- tempfile()
      write("Ready", self$file)
      write("", self$result)
    },
    getStatus = function() {
      scan(self$file, what = "character", sep = "\n")
    },
    setStatus = function(msg) {
      write(msg, self$file)
    },
    setData = function(data) {
      write(data, self$result)
    },
    getData = function() {
      scan(self$result, what = "character", sep = "\n")
    },
    interrupt = function() {
      self$setStatus("interrupt")
    },
    ready = function() {
      self$setStatus("ready")
    },
    running = function(percComplete) {
      msg <- "Running..."
      if (!missing(percComplete)) {
        msg <- paste0("Running... ", percComplete, "% Complete")
      }
      self$setStatus(msg)
    },
    isInterrupted = function() {
      self$getStatus() == "interrupt"
    },
    destroy = function() {
      if (file.exists(self$file)) unlink(self$file)
      if (file.exists(self$result)) unlink(self$result)
    }
  )
)

in_shiny_app <- function() {
  requireNamespace("shiny", quietly = TRUE) && shiny::isRunning()
}
in_reactive_context <- function() {
  requireNamespace("shiny", quietly = TRUE) && !is.null(shiny::getDefaultReactiveDomain())
}
in_batch <- function() {
  !in_shiny_app() && !in_reactive_context()
}

rel_err   <- function(yhat, y) {
  eps <- 1e-12
  sum(abs(y - yhat) / pmax(abs(y), eps))
}
rmse <- function(yhat, y) {
  r <- y - yhat
  sqrt(mean(r^2))
}
sse <- function(yhat, y) {
  r <- y - yhat
  sum(r^2)
}
huber <- function(yhat, y) {
  delta <- 0.5
  r <- abs(y - yhat)
  mean(ifelse(r <= delta, 0.5*r^2, delta*(r - 0.5*delta)))
}
get_error_calc_fct <- function(name) {
  list("rel. Error" = rel_err, "Rel. Error" = rel_err, RMSE = rmse, SSE = sse, Huber = huber)[[name]]
}

check_error_calc_function <- function(f) {
  stopifnot("error calc function has to be a function" = is.function(f))
  n_args <- formals(f)
  stopifnot("The error calc function should accept two arguments" = length(n_args) == 2)
}

# additional parameters utilities
correct_names_additional_param <- function(df, case) {
  consts <- names(model_spec(case)$consts)
  names(df) <- vapply(CONSTS[consts], function(const) const$column, character(1), USE.NAMES = FALSE)
  return(df)
}

# Parameter utilities
correct_names_params <- function(df, case, n_sigs) {
  spec <- model_spec(case)
  ka <- seq_along(spec$ka)
  names(df)[ka] <- ka_names(spec)
  names(df)[-ka] <- unlist(lapply(seq_len(n_sigs), function(i) {
    paste0("Sig Nr.", i, " ", signal_names(spec))
  }))
  return(df)
}

create_params_df <- function(res, case, n_sigs) {
  df <- data.frame(t(res[[2]])) |>
    correct_names_params(case, n_sigs)
  return(df)
}

# data utilities
create_data_df <- function(df, res, case, n_sigs) {
  spec <- model_spec(case)
  names(df)[1] <- titrated_column(spec)
  for (i in 2:(n_sigs + 1)) {
    names(df)[i] <- paste0("Sig. Nr. ", i - 1, " measured")
  }
  for (i in seq_len(n_sigs)) {
    df[[paste0("Sig. Nr. ", i, " simulated")]] <- res[[1]][, i]
  }
  for (species in species_order(spec)) {
    df[[SPECIES[[species]]$column]] <- res[[1]][[species]]
  }
  return(df)
}

# plotting utilities
add_axis_labels <- function(p, case, ylabel) {
  p + xlab(titrated_column(model_spec(case))) + ylab(ylabel)
}

plot_signals <- function(df, case, nsigs) {
  x_col <- titrated_column(model_spec(case))

  dfs <- lapply(1:nsigs, function(i) {
    temp <- data.frame(
      df[[x_col]],
      df[[i + 1]],
      df[[i + nsigs + 1]]
    )
    names(temp) <- c(
      x_col,
      "Signal measured",
      "Signal simulated"
    )
    temp
  })
  lapply(dfs, function(df) {
    sig_n <- parent.frame()$i[]
    p <- ggplot(data = df) +
      geom_point(data = df, aes(x = .data[[x_col]], .data[["Signal measured"]], colour = "Signal measured")) +
      geom_point(data = df, aes(x = .data[[x_col]], .data[["Signal simulated"]], colour = "Signal simulated")) +
      tsf_plot_theme() +
      guides(colour = guide_legend(title = NULL)) +
      labs(title = paste0("Sig. Nr.", sig_n))
    add_axis_labels(p, case, "Signal [a.u]")
  })
}


# One plot per species, side by side
plot_species <- function(df, case) {
  spec <- model_spec(case)
  plots <- lapply(SPECIES[species_order(spec)], function(species) {
    species_df <- data.frame(
      x = df[, titrated_column(spec)],
      y = df[, species$column]
    )
    p <- ggplot(
      data = species_df,
      aes(x = x, y = y)
    ) +
      geom_point() +
      tsf_plot_theme()
    add_axis_labels(p, case, species$axis)
  })
  Reduce(`+`, plots)
}

# The bootstrap names the signal parameters I0_sig1, Ihd_sig1, ...
bootstrap_signal_names <- function(spec, n_sigs) {
  signal <- sub("^I(.+)$", "I\\L\\1", spec$signal, perl = TRUE)
  paste0(signal, "_sig", rep(seq_len(n_sigs), each = length(signal)))
}

# ka_draws, signal_draws: one row per successful replicate, one column per
# parameter
bootstrap_tables <- function(case, n_sigs, ka_draws, signal_draws, loss = NULL) {
  spec <- model_spec(case)
  colnames(signal_draws) <- bootstrap_signal_names(spec, n_sigs)

  percentiles <- function(x) stats::quantile(x, c(0.025, 0.5, 0.975), na.rm = TRUE)
  per_param <- function(f) c(apply(ka_draws, 2, f), apply(signal_draws, 2, f))
  summary <- data.frame(
    param = c(ka_names(spec), colnames(signal_draws)),
    mean = c(apply(ka_draws, 2, mean), colMeans(signal_draws)),
    sd = per_param(stats::sd),
    q025 = per_param(function(x) percentiles(x)[1]),
    q500 = per_param(function(x) percentiles(x)[2]),
    q975 = per_param(function(x) percentiles(x)[3]),
    row.names = NULL
  )

  draws <- data.frame(ka_draws, signal_draws)
  names(draws)[seq_along(spec$ka)] <- ka_names(spec)
  draws$loss <- loss

  list(draws = draws, summary = summary)
}
