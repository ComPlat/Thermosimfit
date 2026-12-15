# Concentrations of the species of a model, a list with one vector per species.
# NA where no physical solution exists.
solve_species <- function(case, ka, env) {
  switch(case,
    dba_dye_const = solve_h_dba(ka, env$host, env$d0),
    dba_host_const = solve_h_dba(ka, env$h0, env$dye),
    ida = solve_h_ida_gda(env$kd, ka, env$h0, env$d0, env$ga),
    gda = solve_h_ida_gda(env$kd, ka, env$h0, env$dye, env$ga0)
  )
}

# What the loss functions need besides the parameters
build_loss_env <- function(case, df, additionalParameters, error_fct) {
  spec <- model_spec(case)
  env <- new.env()
  env$error_calc_fct <- error_fct
  env$n_sigs <- ncol(df) - 1
  env[[TITRATED_ENV_NAMES[[spec$titrated]]]] <- df[, 1]
  env$signal <- df[, -1] |> as.data.frame()
  consts <- names(spec$consts)
  for (i in seq_along(consts)) {
    env[[CONSTS[[consts[i]]]$env]] <- additionalParameters[i]
  }
  env
}

mean_signal_error <- function(insilico_signals, env) {
  mean(
    Map(env$error_calc_fct, insilico_signals, as.list(env$signal)) |> unlist(),
    na.rm = TRUE
  )
}

pso_loss <- function(spec, parameter, env, eval) {
  ka <- seq_along(spec$ka)
  sol <- solve_species(spec$case, parameter[ka], env)
  if (anyNA(sol, recursive = TRUE)) {
    return(.Machine$double.xmax)
  }

  params <- matrix(parameter[-ka], nrow = length(spec$signal))
  insilico_signals <- lapply(seq_len(env$n_sigs), function(sig) {
    signal <- params[1, sig]
    for (i in seq_along(spec$species)) {
      signal <- signal + params[i + 1, sig] * sol[[spec$species[i]]]
    }
    signal
  })

  if (eval) {
    insilico_signals <- Reduce(cbind, insilico_signals)
    return(data.frame(insilico_signals, sol[species_order(spec)]))
  }
  mean_signal_error(insilico_signals, env)
}

# DBA is case DBA with const dye and increasing host
lossFctDBA <- function(parameter, env, eval = FALSE) {
  pso_loss(MODEL_SPECS$DBA, parameter, env, eval)
}

# HG is DBA with increasing dye
lossFctHG <- function(parameter, env, eval = FALSE) {
  pso_loss(MODEL_SPECS$HG, parameter, env, eval)
}

lossFctIDA <- function(parameter, env, eval = FALSE) {
  pso_loss(MODEL_SPECS$IDA, parameter, env, eval)
}

lossFctGDA <- function(parameter, env, eval = FALSE) {
  pso_loss(MODEL_SPECS$GDA, parameter, env, eval)
}

pso_loss_fct <- function(case) {
  force(case)
  function(parameter, env, eval = FALSE) pso_loss(model_spec(case), parameter, env, eval)
}
