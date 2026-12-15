#' @importFrom methods setClass setClassUnion new slot slot<- validObject
NULL

# Result classes of the Shiny app. The exported backend (opti, opti_vapro,
# ...) keeps returning plain lists for scripting; the server converts them
# with the as_*() constructors below once a background task is collected.

# patchwork/ggplot objects are S3 without a registered S4 class
setClass("PsoResult",
  slots = c(
    data = "data.frame",
    parameter = "data.frame",
    metrices = "data.frame",
    signal_plots = "list",
    d_hd_plot = "ANY",
    seed = "numeric",
    additional_parameters = "numeric",
    lower_bounds = "numeric",
    upper_bounds = "numeric",
    npop = "numeric",
    ngen = "numeric",
    topology = "character",
    n_sigs = "numeric"
  )
)

setClass("VaproResult",
  slots = c(
    data = "data.frame",
    parameter = "data.frame",
    metrices = "data.frame",
    signal_plots = "list",
    d_hd_plot = "ANY",
    loss = "numeric",
    additional_parameters = "numeric",
    lower_bounds = "data.frame",
    upper_bounds = "data.frame",
    n_grid = "numeric",
    n_sigs = "numeric"
  )
)

# source: "pso" or "vapro"
setClass("SensitivityResult",
  slots = c(
    source = "character",
    table = "data.frame"
  )
)

# method: one of names(ELN_UNCERTAINTY_LABELS)
setClass("UncertaintyResult",
  slots = c(
    method = "character",
    table = "data.frame"
  )
)

# values: output of seperate_batch_results(); the plot slots hold one entry
# per dataset (and per signal where applicable)
setClass("PsoBatchResult",
  slots = c(
    values = "list",
    state_plots = "list",
    i_param_plots = "list",
    ka_plots = "list",
    metrices_plots = "list",
    hd_d_plots = "list"
  )
)

# results: one opti_vapro() result per dataset, NULL where the fit failed
setClass("VaproBatchResult",
  slots = c(
    results = "list"
  )
)

as_pso_result <- function(res) {
  new("PsoResult",
    data = res$data,
    parameter = res$parameter,
    metrices = res$metrices,
    signal_plots = res$signal_plots,
    d_hd_plot = res$d_hd_plot,
    seed = res$seed,
    additional_parameters = res$additionalParameters,
    lower_bounds = res$lowerBounds,
    upper_bounds = res$upperBounds,
    npop = res$npop,
    ngen = res$ngen,
    topology = res$Topology,
    n_sigs = res$n_sigs
  )
}

as_vapro_result <- function(res) {
  new("VaproResult",
    data = res$data,
    parameter = res$parameter,
    metrices = res$metrices,
    signal_plots = res$signal_plots,
    d_hd_plot = res$d_hd_plot,
    loss = res$loss,
    additional_parameters = res$additionalParameters,
    lower_bounds = res$lowerBounds,
    upper_bounds = res$upperBounds,
    n_grid = res$nGrid,
    n_sigs = res$n_sigs
  )
}

# Settings a PsoResult or VaproResult was fitted with. Follow-up analyses
# have to use these, the inputs in the UI may have been edited since the fit.
fit_settings <- function(fit) {
  list(
    ap = unname(fit@additional_parameters),
    lb = as.numeric(unlist(fit@lower_bounds)),
    ub = as.numeric(unlist(fit@upper_bounds)),
    ecf = fit@metrices[["Error.fct"]][1]
  )
}

as_sensitivity_result <- function(table, source) {
  new("SensitivityResult", source = source, table = table)
}

as_uncertainty_result <- function(table, method) {
  new("UncertaintyResult", method = method, table = table)
}

as_pso_batch_result <- function(values, state_plots, i_param_plots,
                                ka_plots, metrices_plots, hd_d_plots) {
  new("PsoBatchResult",
    values = values,
    state_plots = state_plots,
    i_param_plots = i_param_plots,
    ka_plots = ka_plots,
    metrices_plots = metrices_plots,
    hd_d_plots = hd_d_plots
  )
}

as_vapro_batch_result <- function(results) {
  new("VaproBatchResult", results = results)
}

# Containers of the shared app state
# ==============================================================================
setClassUnion("PsoResultOrNULL", c("PsoResult", "NULL"))
setClassUnion("VaproResultOrNULL", c("VaproResult", "NULL"))
setClassUnion("SensitivityResultOrNULL", c("SensitivityResult", "NULL"))
setClassUnion("UncertaintyResultOrNULL", c("UncertaintyResult", "NULL"))
setClassUnion("PsoBatchResultOrNULL", c("PsoBatchResult", "NULL"))
setClassUnion("VaproBatchResultOrNULL", c("VaproBatchResult", "NULL"))

RESULT_LABELS <- c(
  pso_optimize = "PSO Optimize",
  pso_sensitivity = "PSO Sensitivity",
  pso_uncertainty = "PSO Uncertainty",
  pso_batch = "PSO Batch",
  pso_batch_uncertainty = "PSO Batch Uncertainty",
  vapro_optimize = "VAPRO Optimize",
  vapro_sensitivity = "VAPRO Sensitivity",
  vapro_uncertainty = "VAPRO Uncertainty",
  vapro_batch = "VAPRO Batch"
)

# Results computed on the active dataset; batch results use all datasets
SINGLE_RUN_SLOTS <- c(
  "pso_optimize", "pso_sensitivity", "pso_uncertainty",
  "vapro_optimize", "vapro_sensitivity", "vapro_uncertainty"
)

# slot -> slots whose result it was computed from
RESULT_DEPENDS_ON <- list(
  pso_sensitivity = "pso_optimize",
  pso_uncertainty = "pso_optimize",
  pso_batch_uncertainty = "pso_batch",
  vapro_sensitivity = "vapro_optimize",
  vapro_uncertainty = "vapro_optimize"
)

setClass("ModelResults",
  slots = c(
    pso_optimize = "PsoResultOrNULL",
    pso_sensitivity = "SensitivityResultOrNULL",
    pso_uncertainty = "UncertaintyResultOrNULL",
    pso_batch = "PsoBatchResultOrNULL",
    pso_batch_uncertainty = "UncertaintyResultOrNULL",
    vapro_optimize = "VaproResultOrNULL",
    vapro_sensitivity = "SensitivityResultOrNULL",
    vapro_uncertainty = "UncertaintyResultOrNULL",
    vapro_batch = "VaproBatchResultOrNULL"
  ),
  prototype = list(
    pso_optimize = NULL, pso_sensitivity = NULL, pso_uncertainty = NULL,
    pso_batch = NULL, pso_batch_uncertainty = NULL,
    vapro_optimize = NULL, vapro_sensitivity = NULL, vapro_uncertainty = NULL,
    vapro_batch = NULL
  )
)

# A single upload is a batch of one dataset; the active dataset is an index
# so that switching datasets never copies data
setClass("InputData",
  slots = c(
    datasets = "list",
    active = "integer",
    n_sigs = "numeric",
    batch = "logical",
    from_eln = "logical"
  ),
  validity = function(object) {
    if (length(object@datasets) == 0L) return("InputData needs at least one dataset")
    if (object@active < 1L || object@active > length(object@datasets)) {
      return("active dataset out of range")
    }
    TRUE
  }
)

input_data <- function(datasets, batch = FALSE, from_eln = FALSE,
                       n_sigs = ncol(datasets[[1]]) - 1L) {
  new("InputData",
    datasets = datasets, active = 1L, n_sigs = n_sigs,
    batch = batch, from_eln = from_eln
  )
}

active_df <- function(data) {
  if (is.null(data)) return(NULL)
  data@datasets[[data@active]]
}

batch_datasets <- function(data) {
  if (is.null(data) || !data@batch) return(NULL)
  data@datasets
}

set_active <- function(data, i) {
  data@active <- as.integer(i)
  validObject(data)
  data
}

# slot plus everything computed (directly or indirectly) from it
dependent_slots <- function(slots) {
  repeat {
    deps <- names(RESULT_DEPENDS_ON)[vapply(RESULT_DEPENDS_ON, function(d) any(d %in% slots), logical(1))]
    new_slots <- union(slots, deps)
    if (length(new_slots) == length(slots)) return(slots)
    slots <- new_slots
  }
}

filled_slots <- function(results, slots = names(RESULT_LABELS)) {
  slots[vapply(slots, function(s) !is.null(slot(results, s)), logical(1))]
}

set_result <- function(results, name, value) {
  slot(results, name) <- value
  results
}

clear_slots <- function(results, slots = names(RESULT_LABELS)) {
  for (s in slots) slot(results, s) <- NULL
  results
}
