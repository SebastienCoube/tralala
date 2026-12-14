#'@export
posteriorDensity <- function(par, model){
  # every (data subset, parameter set) pair
  params <- tralala::shapeParams(param_vec = par, model = model)
  res <- sapply(seq(length(model$data_list)), function(data_list_idx){
    # res <- future_lapply(args, function(i){
    ## Log Likelihood
    dens_eval <- tralala::paramLL(
      data_seq = model$data_list[[data_list_idx]],
      emission_regression_coefficients = params$emission_coeffs,
      transition_parameters = params$transition_parameters,
      emission_model = model$emission_model, transition_model = model$transition_model)
    return(dens_eval)
  })
  res <- sum(res)
  # Emission Prior
  res <-
    res +
    model$emission_model$emission_regression_coefficients_log_prior(
      emission_regression_coefficients = params$emission_coeffs)

  # Normal transition prior
  res <-
    res +
    model$transition_model$prior$evaluation(
      transition_parameters = params$transition_parameters,
      precisions = model$transition_model$prior$precisions
    )
  return(res)
}

#'@export
posteriorDensityGrad <- function(par, model){
  # every (data subset, parameter set) pair
  params <- tralala::shapeParams(param_vec = par, model = model)
  res <- lapply(seq(length(model$data_list)), function(data_list_idx){
    # res <- future_lapply(args, function(i){
    ## Log Likelihood
    dens_eval <- tralala::paramLLGrad(
      data_seq = model$data_list[[data_list_idx]],
      emission_regression_coefficients = params$emission_coeffs,
      transition_parameters = params$transition_parameters,
      emission_model = model$emission_model, transition_model = model$transition_model)
    # dens_eval=  list()
    # dens_eval$base = 0
    # dens_eval$grad_emission = 0*params$emission_coeffs
    # dens_eval$grad_transition = params$transition_parameters
    return(dens_eval)
  })
  res <- sum_lists(res)
  # Emission Prior
  res$base <-
    res$base +
    model$emission_model$emission_regression_coefficients_log_prior(
      emission_regression_coefficients = params$emission_coeffs)
  res$grad_emission <- res$grad_emission +
    finiteDiffGrad(
      fun = model$emission_model$emission_regression_coefficients_log_prior,
      theta = params$emission_coeffs)
  # Normal transition prior
   res$base <-
     res$base +
     model$transition_model$prior$evaluation(
       transition_parameters = params$transition_parameters,
       precisions = model$transition_model$prior$precisions
     )
   prior_grad_transition <-  model$transition_model$prior$gradient(
     transition_parameters = params$transition_parameters,
     precisions = model$transition_model$prior$precisions
   )
   for(i in seq(length(params$transition_parameters))){
     res$grad_transition[[i]][] <-
       res$grad_transition[[i]][] +
       prior_grad_transition[[i]][]
   }
  return(list("fn" = res$base, "gr" = flattenParams(res[c("grad_emission", "grad_transition")])))
}




#'@export
HMC_prior = function (targetDensity, targetDensityGrad, stepsize = NULL, current_params, niter = 1000, step_number = 4){
  if(is.null(stepsize)) stepsize <- 1e-6
  records <- matrix(0, length(current_params), niter)
  for(iter in seq(niter)){
    proposed_params = current_params
    momentum = rnorm(length(proposed_params),0,1) # independent standard normal variates
    current_p = momentum
    # Make a half step for momentum at the beginning
    momentum = momentum + stepsize * targetDensityGrad(proposed_params) / 2
    # Alternate full steps for position and momentum
    for (i in 1:step_number)
    {
      # Make a full step for the position
      proposed_params = proposed_params + stepsize * momentum
      # Make a full step for the momentum, except at end of trajectory
      if (i!=step_number) momentum = momentum + stepsize * targetDensityGrad(proposed_params)
    }
    # Make a half step for momentum at the end.
    momentum = momentum + stepsize * targetDensityGrad(proposed_params) / 2
    # Negate momentum at end of trajectory to make the proposal symmetric
    momentum = -momentum
    # Evaluate potential and kinetic energies at start and end of trajectory
    current_U = -targetDensity(current_params)
    current_K = sum(current_p^2) / 2
    proposed_U = -targetDensity(proposed_params)
    proposed_K = sum(momentum^2) / 2
    # Accept or reject the state at end of trajectory, returning either
    # the position at the end of the trajectory or the initial position
    if (runif(1) < exp(current_U-proposed_U+current_K-proposed_K))
    {
      current_params<- proposed_params # accept
      stepsize <- stepsize * exp(3 / iter)
    }
    else
    {
      stepsize <- stepsize * exp(-2 / iter)
    }
    records[,iter] <- current_params
  }
  return(list(current_params = current_params, records = records, stepsize = stepsize))
}




#' Quasi-Newton (BFGS) ascent with a sequential strong-Wolfe line search.
#'
#' Steps are tried one at a time from the unit step downwards. The search stops
#' at the first point satisfying the strong Wolfe conditions. If the first step
#' is still climbing too steeply, a single doubled step is tried. If no point
#' satisfies strong Wolfe, the best Armijo point is used.
#' @export
quasiNewton <- function(
    x0, max_iter = 200, tol = 1e-6,
    n_steps = 8, c1 = 1e-4, c2 = 0.9, verbose = FALSE, H = NULL,
    x_record = NULL, model) {
  n <- length(x0)
  steps <- 2^seq(0, by = -1, length.out = n_steps)   # descending: 1, 1/2, ...

  current <- .evaluatePoint(as.vector(x0), model)
  is_identity <- is.null(H)
  if (is_identity) H <- diag(n)                      # inverse Hessian approximation
  scale_grid <- 1; fails <- 0; n_evals <- 1

  iter <- 0
  for (iter in seq_len(max_iter)) {
    if (max(abs(current$g)) < tol) break

    d <- as.vector(H %*% current$g)                  # ascent direction
    if (sum(current$g * d) <= 0) {                   # not an ascent direction: reset
      H <- diag(n); is_identity <- TRUE
      d <- current$g
    }

    # with H = I the step has no natural scale, so normalise it
    base <- if (is_identity) 1 / max(1, sqrt(sum(d^2))) else 1
    search <- .wolfeSearch(current, d, steps * base * scale_grid, c1, c2, model)
    n_evals <- n_evals + search$n_evals
    best <- search$best

    if (is.null(best)) {                             # nothing acceptable
      if (!is_identity) {                            # first fall back to steepest ascent
        H <- diag(n); is_identity <- TRUE
      } else {                                       # then look at smaller steps
        scale_grid <- scale_grid * 2^(-n_steps)
        fails <- fails + 1
        if (fails > 5) break
      }
      next
    }
    fails <- 0; scale_grid <- 1

    s <- best$alpha * d
    y <- current$g - best$g      # gradient change of -f, so that s'y > 0 near a max
    if (sum(s * y) > 1e-10 * sqrt(sum(s^2)) * sqrt(sum(y^2))) {   # curvature condition
      if (is_identity) H <- diag(n) * sum(s * y) / sum(y^2)       # initial scaling
      H <- .bfgsUpdate(H, s, y)
      is_identity <- FALSE
    }
    current <- best

    cat(sprintf("iter %3d  f = %.6e  |g|inf = %.2e  alpha = %.3g\n",
                iter, current$f, max(abs(current$g)), best$alpha))
    x_record <- cbind(x_record, current$x)
    .plotTrajectory(x_record)
  }

  list(par = current$x, dens_eval = current$f, dens_grad = current$g, H = H,
       iterations = iter, n_evals = n_evals,
       converged = max(abs(current$g)) < tol, x_record = x_record)
}

# Log-density and gradient at x, all returned as plain vectors.
.evaluatePoint <- function(x, model) {
  r <- posteriorDensityGradSeveral(matrix(x), model)
  list(x = x, f = as.vector(r$dens_eval), g = as.vector(r$dens_grad))
}

# Line search from `start` along the ascent direction d.
# Returns the chosen point (NULL if none passes Armijo) and the evaluation count.
.wolfeSearch <- function(start, d, alphas, c1, c2, model) {
  gd <- sum(start$g * d)                       # slope at alpha = 0, positive
  eps_f <- 10 * .Machine$double.eps * abs(start$f)   # round-off slack on f
  best <- NULL
  n_evals <- 0

  # Evaluate one step; keep it in `best` if it is the best Armijo point so far.
  try_step <- function(alpha) {
    point <- .evaluatePoint(start$x + alpha * d, model)
    n_evals <<- n_evals + 1
    if (!is.finite(point$f) || any(!is.finite(point$g))) {
      return(list(armijo = FALSE))             # overshoot
    }
    armijo <- point$f >= start$f + c1 * alpha * gd - eps_f
    slope <- sum(point$g * d)
    wolfe <- armijo && abs(slope) <= c2 * gd
    if (armijo && (wolfe || is.null(best) || point$f > best$f)) {
      best <<- c(point, alpha = alpha)
    }
    list(armijo = armijo, wolfe = wolfe, slope = slope)
  }

  for (j in seq_along(alphas)) {
    trial <- try_step(alphas[j])
    if (!trial$armijo) next
    if (trial$wolfe) break
    if (j == 1 && trial$slope > c2 * gd) {     # step too short: expand once
      try_step(2 * alphas[j])
      break
    }
  }

  list(best = best, n_evals = n_evals)
}

# BFGS update of the inverse Hessian approximation.
.bfgsUpdate <- function(H, s, y) {
  rho <- 1 / sum(s * y)
  V <- diag(length(s)) - rho * outer(s, y)
  V %*% H %*% t(V) + rho * outer(s, s)
}

# One line per parameter: log(1 + |x|) against the iteration number.
.plotTrajectory <- function(x_record) {
  z <- log(1 + abs(x_record))
  plot(col(z), z)
  if (ncol(z) > 1) apply(z, 1, lines)
  invisible(NULL)
}
