ELN_UNCERTAINTY_LABELS <- c(
  pso_batch = "PSO batch uncertainty",
  pso_direct = "PSO direct bootstrap",
  vapro_bootstrap = "VAPRO bootstrap"
)

# Excel limits sheet names to 31 characters
ELN_UNCERTAINTY_SHEETS <- c(
  pso_batch = "Uncertainty PSO batch",
  pso_direct = "Uncertainty PSO direct",
  vapro_bootstrap = "Uncertainty VAPRO"
)

eln_uncertainty_row <- function(uncertainty, method) {
  ka <- uncertainty[grepl("^Ka", uncertainty$param), , drop = FALSE]
  if (nrow(ka) != 1) {
    return(ErrorClass$new(paste0("Could not find Ka in the ", ELN_UNCERTAINTY_LABELS[[method]], " result")))
  }
  list(
    uncertainty_method = ELN_UNCERTAINTY_LABELS[[method]],
    Ka = ka$estimate,
    ka_uncertainty = (ka$upper - ka$lower) / 2,
    ka_lower = ka$lower,
    ka_upper = ka$upper
  )
}

SAVE_BUTTON_IDS <- c(
  "download", "download_vapro", "sensi_download", "batch_download",
  "vapro_batch_download", "uncertainty_download", "vapro_uncertainty_download"
)

# Download button; replaced by "send all results" when the data came from the ELN
save_button <- function(id, button, label) {
  ns <- NS(id)
  tagList(
    conditionalPanel("!output.from_eln", ns = ns, style = "display: inline-block;",
      downloadButton(ns(button), label)
    ),
    conditionalPanel("output.from_eln", ns = ns, style = "display: inline-block;",
      actionButton(ns(paste0(button, "_eln")), "Send all results to ELN", icon = icon("upload"))
    )
  )
}

# uncertainties: named by the names of ELN_UNCERTAINTY_LABELS
eln_result_list <- function(model, uncertainties) {
  methods <- intersect(names(ELN_UNCERTAINTY_LABELS), names(uncertainties))
  rows <- lapply(methods, function(method) eln_uncertainty_row(uncertainties[[method]], method))
  for (row in rows) {
    if (is(row, "ErrorClass")) {
      return(row)
    }
  }
  list(analysis = "Binding Isotherm", model = model, results = rows)
}

# results: list with pso, vapro, sensitivity, pso_batch, vapro_batch
# (NULL if not run) and uncertainty (see eln_result_list)
eln_has_results <- function(results) {
  others <- results[setdiff(names(results), "uncertainty")]
  any(!vapply(others, is.null, logical(1))) || length(results$uncertainty) > 0
}

# model: module id (DBA, HG, IDA, GDA) for the json;
# model_label: long name written into the sheets
eln_write_xlsx <- function(model_label, file, results) {
  wb <- openxlsx::createWorkbook()
  tempfiles <- c(
    if (!is.null(results$pso)) add_pso_sheet(wb, "PSO", model_label, results$pso),
    if (!is.null(results$vapro)) add_vapro_sheet(wb, "VAPRO", model_label, results$vapro),
    if (!is.null(results$sensitivity)) add_sensitivity_sheet(wb, "Sensitivity", results$sensitivity),
    if (!is.null(results$pso_batch)) add_batch_sheet(wb, "PSO batch", model_label, results$pso_batch)
  )
  if (!is.null(results$vapro_batch)) {
    add_table_sheet(wb, "VAPRO batch", vapro_batch_table(results$vapro_batch))
  }
  for (method in intersect(names(ELN_UNCERTAINTY_LABELS), names(results$uncertainty))) {
    add_table_sheet(wb, ELN_UNCERTAINTY_SHEETS[[method]], results$uncertainty[[method]])
  }
  save_workbook(wb, file, tempfiles)
}

eln_result_zip <- function(model, model_label, results) {
  res <- eln_result_list(model, results$uncertainty)
  if (is(res, "ErrorClass")) {
    return(res)
  }
  dir <- tempfile("eln_result")
  dir.create(dir)
  json_file <- file.path(dir, "result.json")
  xlsx_file <- file.path(dir, "result.xlsx")
  jsonlite::write_json(res, json_file, auto_unbox = TRUE, digits = NA, pretty = TRUE)
  e <- try(eln_write_xlsx(model_label, xlsx_file, results), silent = TRUE)
  if (inherits(e, "try-error") || !file.exists(xlsx_file)) {
    unlink(dir, recursive = TRUE)
    return(ErrorClass$new("Could not create the result xlsx"))
  }
  zip_file <- tempfile(fileext = ".zip")
  # -j: store the files without the tempdir path
  utils::zip(zip_file, c(json_file, xlsx_file), flags = "-j")
  unlink(dir, recursive = TRUE)
  if (!file.exists(zip_file)) {
    return(ErrorClass$new("Could not create the result zip"))
  }
  zip_file
}

eln_send_result <- function(session, model, model_label, results) {
  if (!eln_has_results(results)) {
    print_noti("No results available yet", type = "warning")
    return(invisible(FALSE))
  }
  zip_file <- eln_result_zip(model, model_label, results)
  if (is(zip_file, "ErrorClass")) {
    print_noti(zip_file$message, duration = 0)
    return(invisible(FALSE))
  }
  on.exit(unlink(zip_file))
  getExportedValue("COMELN", "upload")(session, zip_file, new_name = "result.zip")
}
