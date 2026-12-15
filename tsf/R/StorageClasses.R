#' @importFrom methods setClass new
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
