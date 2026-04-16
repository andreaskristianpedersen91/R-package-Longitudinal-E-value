#' SDEconfounderYuima1d
#'
#' SDEconfounderYuima1d uses the fit from the qmle function in the yuima package to simulate the confounder which could explain the discrepancy between the observed causal average treatment.
#'
#' @param fit A fit object from the qmle function from the yuima package.
#' @param time A variable which states which time variables the confounder should be simulated for
#' @param ATE The true average treatment effect on the absolute scale. For no association ATE is equal to zero. Only scalars are accepted.
#' @param EFXU The association between the confounder and exposure on ratio scale. Only scalars are accepted.
#' @param EFUY The association between the confounder and difference between the outcome in the two group on a absolute scale. Only scalars are accepted.
#' @param bayesianXU option whether the association between the confounder and exposure should be viewed as bayesian
#' @param bayesianUY option whether the association between the confounder and counder should be viewed as bayesian
#' @param nSim The number of time points in the simulated confounder series
#' @param nbayes The of resamples to to estimate the posterior.
#' @param initial.value the initial value of the confounder process
#' @param priors a list of  sigmaUY, sigmaXU which states how large the variation should be
#' @param alpha the alpha level the creidibility is built on. Default is 0.05 corresponding to 95% Credibility intervals
#' @return A data frame of the confounder process with corresponding 95% credibility intervals
#' @examples
#' SDEconfounderYuima1d(fit, ATE=0,dataframe$time, EFXU=2, EFUY=1, alpha=0.05)
#'
#' @export
SDEconfounderYuima1d <- function(fit,time, ATE, EFXU, EFUY,
                                 bayesianXU = "No", bayesianUY = "No",
                                 nSim = 100, nbayes = 200, initial.value = 0,
                                 priors = list(sigmaUY = 1, sigmaXU = 1), alpha=0.05) {

  # Ensure priors is a valid list
  if (!is.list(priors) || !all(c("sigmaUY", "sigmaXU") %in% names(priors))) {
    stop("Error: 'priors' must be a list containing 'sigmaUY' and 'sigmaXU'.")
  }
  time<-as.vector(time)
  # Convert priors to numeric
  priors$sigmaUY <- as.numeric(priors$sigmaUY)
  priors$sigmaXU <- as.numeric(priors$sigmaXU)

  # Explicitly check numeric inputs
  numeric_vars <- list(ATE, EFXU, EFUY,
                       priors$sigmaUY, priors$sigmaXU)

  if (!all(sapply(numeric_vars, is.numeric))) {
    stop("Error: ATE, EFXU, EFUY, sigmaUY, sigmaXU must be numeric. For more complex association between the confounder and outcome we recommend simulating directly from the package")
  }

  # Pre-generate all Bayesian random variables
  EFXU_vec <- if (bayesianXU == "Yes") EFXU * exp(rnorm(nbayes, 0, priors$sigmaXU)) else rep(EFXU, nbayes)
  EFUY_vec <- if (bayesianUY == "Yes") rnorm(nbayes, EFUY, priors$sigmaUY) else rep(EFUY, nbayes)

  # Precompute diffusion/drift updates
  drift_observed <- sapply(fit@model@drift, function(term) as.character(term))[2, ]
  diffusion_observed <- sapply(fit@model@diffusion, as.character)

  # Optionally, pre-build the base model once
  base_mod <- setModel(
    drift = drift_observed, diffusion = diffusion_observed,
    state.variable = fit@model@state.variable,
    solve.variable = fit@model@solve.variable,
    time.variable = fit@model@time.variable,
    xinit = initial.value
  )
  samp <- setSampling(Terminal = max(time), n = length(time)-1)

  # Loop only over nbayes to update parameters, simulate, and store
  Simulation_list <- vector("list", nbayes)
  for (i in seq_len(nbayes)) {
    updated_drift <- paste(drift_observed, "/", EFXU_vec[i] * EFUY_vec[i], sep = "")
    updated_diffusion <- paste(diffusion_observed, "/", EFXU_vec[i] * EFUY_vec[i], sep = "")
    mod_i <- setModel(
      drift = updated_drift, diffusion = updated_diffusion,
      state.variable = fit@model@state.variable,
      solve.variable = fit@model@solve.variable,
      time.variable = fit@model@time.variable,
      xinit = initial.value
    )
    Simulation_i <- simulate(mod_i, sampling = samp, true.parameter = fit@coef)
    Simulation_list[[i]] <- cbind(Simulation_i@data@original.data, time)
  }

  # Combine results into a matrix for fast aggregation
  Simulation_mat <- do.call(cbind, lapply(Simulation_list, function(df) df[,1]))
  Simulation_final <- data.frame(
    time = time,
    mean_Confounder = rowMeans(Simulation_mat),
    CIll = apply(Simulation_mat, 1, quantile, probs = alpha/2),
    CIul = apply(Simulation_mat, 1, quantile, probs = 1-alpha/2)
  )

  result <- new("SDEconfounderResultYuima", data = Simulation_final)
  return(result)
}



