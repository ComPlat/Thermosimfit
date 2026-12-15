# VAPRO (variable projection) variant of the loss function in Backend_PSO_LossFunctions.R
# The nonlinear binding parameter(s) (Kd / Kga) are optimized by the outer
# optimizer via `parameter`, while the linear intercept/slope parameters for
# each signal are profiled out in closed form using non-negative least
# squares (nnls), instead of being part of `parameter`.
vapro_loss <- function(spec, parameter, env, eval) {
  # Non linear part: the binding constants are optimized
  # =======================================================================
  sol <- solve_species(spec$case, parameter[seq_along(spec$ka)], env)
  if (anyNA(sol, recursive = TRUE)) {
    return(.Machine$double.xmax)
  }

  # Linear part: determine the optimal I parameters
  # =======================================================================
  X <- do.call(cbind, c(list(Intercept = 1), sol[spec$species]))
  betas <- list()
  fit_one <- function(y) {
    eps <- 1e-12
    w <- 1 / pmax(abs(y), eps)
    Xw <- X * w
    yw <- y * w
    fit <- nnls::nnls(Xw, yw) # Non-Negative Least Squares
    beta <- coef(fit) # all >= 0
    betas <<- c(betas, beta)
    as.vector(X %*% beta)
  }
  if (!is.data.frame(env$signal)) env$signal <- as.data.frame(env$signal)
  insilico_signals <- lapply(1:ncol(env$signal), function(x) {
    fit_one(env$signal[[x]])
  })

  if (eval) {
    insilico_mat <- Reduce(cbind, insilico_signals)
    return(list(
      data.frame(insilico_mat, sol[species_order(spec)]),
      do.call(c, betas)
    ))
  }
  mean_signal_error(insilico_signals, env)
}

vapro_loss_fct <- function(case) {
  force(case)
  function(parameter, env, eval = FALSE) vapro_loss(model_spec(case), parameter, env, eval)
}
