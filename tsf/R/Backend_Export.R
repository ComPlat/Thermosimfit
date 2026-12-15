# download file
# ========================================================================================
add_table_sheet <- function(wb, sheet, df, rowNames = FALSE) {
  addWorksheet(wb, sheet)
  writeData(wb, sheet, df, rowNames = rowNames)
}

# The sheet writers return the plot tempfiles: insertImage only stores the
# path, so they must exist until saveWorkbook
save_workbook <- function(wb, file, tempfiles) {
  # callers pass add_*_sheet(wb, ...) directly; the sheets only exist once the promise is forced
  force(tempfiles)
  openxlsx::saveWorkbook(wb, file)
  lapply(tempfiles, unlink)
}

download_file <- function(model, file, result_val) {
  wb <- openxlsx::createWorkbook()
  save_workbook(wb, file, add_pso_sheet(wb, "Results", model, result_val))
}

add_pso_sheet <- function(wb, sheet, model, result_val) {
  addWorksheet(wb, sheet)
  writeData(wb, sheet,
    paste0("Model: ", model),
    startCol = 1,
    startRow = 1
  )

  curr_row <- 3
  data_trajectories <- result_val@data
  writeData(wb, sheet, data_trajectories, startRow = curr_row)
  curr_row <- curr_row + dim(data_trajectories)[1] + 5

  parameter <- result_val@parameter
  lb <- result_val@lower_bounds
  ub <- result_val@upper_bounds
  parameter <- rbind(parameter, lb)
  parameter <- rbind(parameter, ub)
  parameter <- cbind(
    info = c("Opti. results", "lower boundaries", "upper boundaries"),
    parameter
  )
  writeData(wb, sheet, parameter, startRow = curr_row)
  curr_row <- curr_row + dim(parameter)[1] + 5

  metrices <- result_val@metrices
  writeData(wb, sheet, metrices, startRow = curr_row)
  curr_row <- curr_row + dim(metrices)[1] + 5

  tempfile_plots <- list()

  d_hd_plot_file <- tempfile(fileext = ".png")
  ggsave(d_hd_plot_file,
    plot = result_val@d_hd_plot, width = 15, height = 15, limitsize = FALSE
  )
  tempfile_plots[[1]] <- d_hd_plot_file
  insertImage(wb, sheet, d_hd_plot_file, startRow = curr_row)
  curr_row <- curr_row + 15

  ps <- result_val@signal_plots
  for (i in seq_len(length(ps))) {
    plot_file <- tempfile(fileext = ".png")
    ggsave(plot_file, plot = ps[[i]], width = 15, height = 15, limitsize = FALSE)
    tempfile_plots[[length(tempfile_plots) + 1]] <- plot_file
    insertImage(wb, sheet, plot_file, startRow = curr_row)
    curr_row <- curr_row + 15
  }

  add_info <- data.frame(
    as.data.frame(t(result_val@additional_parameters)),
    npop = result_val@npop,
    ngen = result_val@ngen,
    topology = result_val@topology,
    seed = result_val@seed
  )
  writeData(
    wb, sheet,
    add_info,
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    as.data.frame(R.Version()),
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    paste0("tsf version: ", packageVersion("tsf")),
    startRow = curr_row
  )

  tempfile_plots
}

download_csv <- function(model, file, result_val) {
  # csv file
  write.table(paste0("Model: ", model), file)
  data_trajectories <- result_val@data
  write.table(data_trajectories, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  parameter <- result_val@parameter
  lb <- result_val@lower_bounds
  ub <- result_val@upper_bounds
  parameter <- rbind(parameter, lb)
  parameter <- rbind(parameter, ub)
  parameter <- cbind(
    info = c("Opti. results", "lower boundaries", "upper boundaries"),
    parameter
  )
  write.table(parameter, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  metrices <- result_val@metrices
  write.table(metrices, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  add_info <- data.frame(
    as.data.frame(t(result_val@additional_parameters)),
    npop = result_val@npop,
    ngen = result_val@ngen,
    topology = result_val@topology,
    seed = result_val@seed
  )
  write.table(add_info, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
  write.table(as.data.frame(R.Version()), file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
  write.table(
    as.data.frame(paste0("tsf version: ", packageVersion("tsf"))),
    file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
}

# VAPRO's lowerBounds/upperBounds are a single-column data.frame (only the
# nonlinear binding constant is searched; I0/IHD/ID are profiled via NNLS),
# unlike PSO's, which has one column per parameter matching `parameter` - so
# they can't be rbind-ed onto `parameter` the way download_file/download_csv
# do, and nGrid replaces npop/ngen/Topology/seed in the run-info block.
download_file_vapro <- function(model, file, result_val) {
  wb <- openxlsx::createWorkbook()
  save_workbook(wb, file, add_vapro_sheet(wb, "Results", model, result_val))
}

add_vapro_sheet <- function(wb, sheet, model, result_val) {
  addWorksheet(wb, sheet)
  writeData(wb, sheet,
    paste0("Model: ", model, " (VAPRO)"),
    startCol = 1,
    startRow = 1
  )

  curr_row <- 3
  data_trajectories <- result_val@data
  writeData(wb, sheet, data_trajectories, startRow = curr_row)
  curr_row <- curr_row + dim(data_trajectories)[1] + 5

  parameter <- result_val@parameter
  writeData(wb, sheet, parameter, startRow = curr_row)
  curr_row <- curr_row + dim(parameter)[1] + 3

  bounds <- data.frame(
    info = c("lower boundary", "upper boundary"),
    value = c(result_val@lower_bounds[[1]], result_val@upper_bounds[[1]])
  )
  names(bounds)[2] <- names(result_val@lower_bounds)[1]
  writeData(wb, sheet, bounds, startRow = curr_row)
  curr_row <- curr_row + dim(bounds)[1] + 5

  metrices <- result_val@metrices
  writeData(wb, sheet, metrices, startRow = curr_row)
  curr_row <- curr_row + dim(metrices)[1] + 5

  tempfile_plots <- list()

  d_hd_plot_file <- tempfile(fileext = ".png")
  ggsave(d_hd_plot_file,
    plot = result_val@d_hd_plot, width = 15, height = 15, limitsize = FALSE
  )
  tempfile_plots[[1]] <- d_hd_plot_file
  insertImage(wb, sheet, d_hd_plot_file, startRow = curr_row)
  curr_row <- curr_row + 15

  ps <- result_val@signal_plots
  for (i in seq_len(length(ps))) {
    plot_file <- tempfile(fileext = ".png")
    ggsave(plot_file, plot = ps[[i]], width = 15, height = 15, limitsize = FALSE)
    tempfile_plots[[length(tempfile_plots) + 1]] <- plot_file
    insertImage(wb, sheet, plot_file, startRow = curr_row)
    curr_row <- curr_row + 15
  }

  add_info <- data.frame(
    as.data.frame(t(result_val@additional_parameters)),
    nGrid = result_val@n_grid
  )
  writeData(
    wb, sheet,
    add_info,
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    as.data.frame(R.Version()),
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    paste0("tsf version: ", packageVersion("tsf")),
    startRow = curr_row
  )

  tempfile_plots
}

download_csv_vapro <- function(model, file, result_val) {
  write.table(paste0("Model: ", model, " (VAPRO)"), file)
  data_trajectories <- result_val@data
  write.table(data_trajectories, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  parameter <- result_val@parameter
  write.table(parameter, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  bounds <- data.frame(
    info = c("lower boundary", "upper boundary"),
    value = c(result_val@lower_bounds[[1]], result_val@upper_bounds[[1]])
  )
  names(bounds)[2] <- names(result_val@lower_bounds)[1]
  write.table(bounds, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  metrices <- result_val@metrices
  write.table(metrices, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )

  add_info <- data.frame(
    as.data.frame(t(result_val@additional_parameters)),
    nGrid = result_val@n_grid
  )
  write.table(add_info, file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
  write.table(as.data.frame(R.Version()), file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
  write.table(
    as.data.frame(paste0("tsf version: ", packageVersion("tsf"))),
    file,
    append = TRUE,
    sep = ",", row.names = FALSE
  )
}


# download batch file
# ========================================================================================
create_df_for_batch <- function(list, what) {
  list <- list[[what]]
  df <- Reduce(rbind, list)
  return(df)
}

insert_plot_batch <- function(wb, sheet, p, start_row, env_files) {
  f <- tempfile(fileext = ".png")
  ggsave(f, plot = p, dpi = 600)
  insertImage(wb, sheet, f, startRow = start_row)
  env_files$l <- c(env_files$l, f)
  start_row + 20
}

download_batch_file <- function(model, file, list) {
  wb <- openxlsx::createWorkbook()
  save_workbook(wb, file, add_batch_sheet(wb, "Results", model, list))
}

add_batch_sheet <- function(wb, sheet, model, list) {
  env_files <- new.env(); env_files$l <- list()
  result_val <- list@values
  addWorksheet(wb, sheet)
  writeData(wb, sheet,
    paste0("Model: ", model),
    startCol = 1,
    startRow = 1
  )

  curr_row <- 3
  data_trajectories <- create_df_for_batch(result_val, "states")
  writeData(wb, sheet, data_trajectories, startRow = curr_row)
  curr_row <- curr_row + dim(data_trajectories)[1] + 5

  parameter <- create_df_for_batch(result_val, "params")
  writeData(wb, sheet, parameter, startRow = curr_row)
  curr_row <- curr_row + dim(parameter)[1] + 5

  lb <- as.data.frame(t(result_val$lowerBounds))
  lb$info <- "Lower bounds"
  ub <- as.data.frame(t(result_val$upperBounds))
  ub$info <- "Upper bounds"
  boundaries <- rbind(lb, ub)
  writeData(wb, sheet, boundaries, startRow = curr_row)
  curr_row <- curr_row + dim(boundaries)[1] + 5

  metrices <- create_df_for_batch(result_val, "metrices")
  writeData(wb, sheet, metrices, startRow = curr_row)
  curr_row <- curr_row + dim(metrices)[1] + 5

  # Ka plots
  ka_plots <- list@ka_plots
  curr_row <- insert_plot_batch(wb, sheet, ka_plots[[1]], curr_row, env_files)
  for (i in seq_len(length(ka_plots[[2]]))) {
    curr_row <- insert_plot_batch(wb, sheet, ka_plots[[2]][[i]], curr_row, env_files)
  }

  hd_d_dataset_plots <- list@hd_d_plots
  for (i in seq_len(length(hd_d_dataset_plots))) {
    curr_row <- insert_plot_batch(wb, sheet, hd_d_dataset_plots[[i]], curr_row, env_files)
  }

  I_plots <- list@i_param_plots
  for (i in seq_len(length(I_plots))) {
    ps_per_signal <- I_plots[[i]]
    for (j in seq_len(length(ps_per_signal))) {
      curr_row <- insert_plot_batch(wb, sheet, ps_per_signal[[j]], curr_row, env_files)
    }
  }

  Sig_plots <- list@state_plots
  for (i in seq_len(length(Sig_plots))) {
    ps_per_signal <- Sig_plots[[i]]
    for (j in seq_len(length(ps_per_signal))) {
      curr_row <- insert_plot_batch(wb, sheet, ps_per_signal[[j]], curr_row, env_files)
    }
  }

  add_info <- result_val$additionalParameters |>
    t() |>
    as.data.frame()
  add_info <- cbind(
    add_info,
    data.frame(
      npop = result_val$npop,
      ngen = result_val$ngen,
      Topology = result_val$Topology
    )
  )
  writeData(
    wb, sheet,
    add_info,
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  seeds <- result_val$seeds |>
    unlist() |>
    as.data.frame()
  names(seeds) <- "Seeds"
  writeData(
    wb, sheet,
    seeds,
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    as.data.frame(R.Version()),
    startRow = curr_row
  )
  curr_row <- curr_row + 5

  writeData(wb, sheet,
    paste0("tsf version: ", packageVersion("tsf")),
    startRow = curr_row
  )

  env_files$l
}

vapro_batch_table <- function(results) {
  rows <- lapply(seq_along(results), function(i) {
    res <- results[[i]]
    if (is.null(res)) {
      return(NULL)
    }
    cbind(dataset = i, res$parameter, res$metrices)
  })
  Reduce(rbind, Filter(Negate(is.null), rows))
}

add_sensitivity_sheet <- function(wb, sheet, sensi_result) {
  table <- sensi_result@table
  # rownames are the Sobol terms
  add_table_sheet(wb, sheet, table, rowNames = TRUE)
  plot_file <- tempfile(fileext = ".png")
  ggsave(plot_file, plot = plot_sensitivity_result(table), width = 8, height = 5)
  insertImage(wb, sheet, plot_file, startRow = nrow(table) + 4, width = 8, height = 5)
  plot_file
}
