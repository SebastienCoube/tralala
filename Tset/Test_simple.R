remove(list = ls())# I dont care if you judge me
library(tralala)
set.seed(1)
# source("R/initialize_model.R")
# source("R/check_data.R")
# source("R/transition_model.R")
# source("R/emission_model.R")
# source("R/utils.R")
# source("R/simulate_data.R")
# source("R/plot.R")

# list of data without proper emissions ####
seq_length <- 100
individual <- list(
  emissions = lapply(seq(seq_length), function(x)return(NA))
)

data_list = lapply(seq(3), function(i)return(individual))
names(data_list) <- paste("individual", seq(length(data_list)), sep = "_")

# beginning model initialization without proper emission ####

# First step of model: providing data and latent states names ####
model = initializeStep1(
  # names of the latent states
  latent_states = c("1", "2", "3"),
  # observations
  data_list = data_list
)

plotTransitionGraph(model)
# BTF per state
print(model$transition_model$to_specify$BTF_per_state)
model = initializeStep2(model)

# Third step: specifying explanatory variables effects on transition parameters ####
model$transition_model$to_specify$explanatory_variables_effects
model = initializeStep3(model)

# Fourth step: intializing emission model with the emission parameter names and the explanatory variables ####
model$emission_model$to_specify$emission_parameters_names <- c(
  "mean", "log_sd")
model = initializeStep4(model)

# (Secret step 1/2) Sampling (hidden) latent states ####
transition_parameters <- createTransitionParameters(model = model)

transition_parameters$`1`[,"Intercept","2"] <- -2
transition_parameters$`1`[,"Intercept","3"] <- -1

transition_parameters$`2`[,"Intercept","1"] <- -1
transition_parameters$`2`[,"Intercept","3"] <- -3

transition_parameters$`3`[,"Intercept","1"] <- -4
transition_parameters$`3`[,"Intercept","2"] <- -2

model <- sampleLatentState(model = model, transition_parameters = transition_parameters, initial_state = "1")

plotLatentState(model, 1)
plotLatentState(model, 2)
plotLatentState(model, 3)

# (Secret step 2/2) Sampling emissions from the latent states ####
emission_regression_coefficients = createEmissionCoeffs(model)

emission_regression_coefficients["Intercept","mean","1"] = -3
emission_regression_coefficients["Intercept","mean","2"] = 0
emission_regression_coefficients["Intercept","mean","3"] = 3
emission_regression_coefficients["Intercept","log_sd","1"] = 0
emission_regression_coefficients["Intercept","log_sd","2"] = 0
emission_regression_coefficients["Intercept","log_sd","3"] = 0

emissionParameters(emission_regression_coefficients = emission_regression_coefficients,
                   explanatory_variables = model$data_list$individual_1$explanatory_variables)

sampleOneEmission <- function(emission_parameter){
  rnorm(1, emission_parameter["mean"], exp(emission_parameter["log_sd"]))
}

model <- sampleEmissions(model, emission_regression_coefficients, sampleOneEmission)
plot(sapply(model$data_list$individual_1$emissions, function(x)x))

# Fifth step: specifying log-prior and log-likelihood for the emission parameters ####
#emission_regression_coefficients <- model$emission_model$to_specify$regression_coefficients_array_NOFILL

model$emission_model$to_specify$emission_regression_coefficients_log_prior <- function(emission_regression_coefficients){
  sum(dnorm(emission_regression_coefficients, 0, 5, log = T))
}

model$emission_model$to_specify$emission_log_likelihood = function(
    emission,
    emission_parameters_vector
){
  dnorm(emission, emission_parameters_vector["mean"], exp(emission_parameters_vector["log_sd"]), log = T)
}

model = initializeStep5(model)


#  # TESTING EQUALITY BETWEEN CPP AND R FILTER
test1 <- forwardR(
  emission_model = model$emission_model, transition_model = model$transition_model,
  data_seq = model$data_list$individual_1,
  emission_regression_coefficients = emission_regression_coefficients,
  transition_parameters = transition_parameters, return_logprob_history = T
)
filtering_probs <- filteringProbs(logprob_history = test1$logprob_history)
par(mfrow = c(2, 1))
plot(sapply(model$data_list$individual_1$emissions, function(x)x))
abline(v = which(diff(as.numeric(model$data_list$individual_1$latent_states))!=0) + .5)
plot(col(filtering_probs),
     filtering_probs + .0025*row(filtering_probs),
     col = row(filtering_probs), pch = ".", cex = 2,
     xlab = "time", ylab = "filtering probabilities")
abline(v = which(diff(as.numeric(model$data_list$individual_1$latent_states))!=0) + .5)
legend("bottomright", fill = seq(nrow(filtering_probs)), legend = row.names(filtering_probs))

table(
  model$data_list$individual_1$latent_states,
  apply(filtering_probs, 2, which.max))


 test <- forwardCpp(
   emission_model = model$emission_model, transition_model = model$transition_model,
   data_seq = model$data_list$individual_1,
   emission_regression_coefficients = emission_regression_coefficients,
   transition_parameters = transition_parameters, return_logprob_history = T
 )
 test1$filtering_log_probs$`1` - test$filtering_log_probs$`1`
 test1$filtering_log_probs$`2` - test$filtering_log_probs$`2`
 test1$filtering_log_probs$`3` - test$filtering_log_probs$`3`

sumLogProbs(unlist(test1$filtering_log_probs))


#
# # TESTING GRADIENT WRT EMISSION PARAMETERS
arbitrary_params <- shapeParams(model = model,
  3 * rnorm(length(emission_regression_coefficients) + Reduce("+", sapply(transition_parameters, length))))
grad_combined <- paramLLGrad(
  emission_model = model$emission_model, transition_model = model$transition_model,
  data_seq = model$data_list$individual_1,
  emission_regression_coefficients = arbitrary_params$emission_coeffs,
  transition_parameters = arbitrary_params$transition_parameters
)
eps <- 1e-8
gradient_emission <- emission_regression_coefficients  # same dim (3-d)
for (i in seq_len(dim(gradient_emission)[1])) {
  for (j in seq_len(dim(gradient_emission)[2])) {
    for (k in seq_len(dim(gradient_emission)[3])) {
      coefs_eps <- arbitrary_params$emission_coeffs
      coefs_eps[i, j, k] <- coefs_eps[i, j, k] + eps
      ll_eps <- paramLL(
        emission_model = model$emission_model, transition_model = model$transition_model,
        data_seq = model$data_list$individual_1,
        emission_regression_coefficients = coefs_eps,
        transition_parameters = arbitrary_params$transition_parameters
      )
      coefs_eps <- arbitrary_params$emission_coeffs
      coefs_eps[i, j, k] <- coefs_eps[i, j, k] - eps
      ll_eps_ <- paramLL(
        emission_model = model$emission_model, transition_model = model$transition_model,
        data_seq = model$data_list$individual_1,
        emission_regression_coefficients = coefs_eps,
        transition_parameters = arbitrary_params$transition_parameters
      )
      gradient_emission[i, j, k] <- (ll_eps - ll_eps_) / (eps * 2)
    }
  }
}

grad_combined$grad_emission
plot(log(1+abs(grad_combined$grad_emission)), log(1+abs(gradient_emission)))
abline(a=0, b=1)


#
# # TESTING GRADIENT WRT TRANSITION PARAMETERS

arbitrary_params <- shapeParams(model = model,
                                rnorm(length(emission_regression_coefficients)
                                       + Reduce("+", sapply(transition_parameters, length))))
grad_combined <- paramLLGrad(
  emission_model = model$emission_model, transition_model = model$transition_model,
  data_seq = model$data_list$individual_1,
  emission_regression_coefficients = arbitrary_params$emission_coeffs,
  transition_parameters = arbitrary_params$transition_parameters
)
eps <- 1e-3
fd_transition_grad <- function(model, emission_regression_coefficients,
                               transition_parameters, h = 1e-3) {
  ll <- function(tp) {
    paramLL(
      emission_model = model$emission_model,
      transition_model = model$transition_model,
      data_seq = model$data_list$individual_1,
      emission_regression_coefficients = emission_regression_coefficients,
      transition_parameters = tp
    )
  }

  # same structure as transition_parameters (names, dims, dimnames)
  grad <- lapply(transition_parameters, function(a) {
    g <- a
    g[] <- NA_real_
    g
  })

  for (s in names(transition_parameters)) {
    for (idx in seq_along(transition_parameters[[s]])) {
      tp_f <- tp_b <- transition_parameters
      tp_f[[s]][idx] <- tp_f[[s]][idx] + h
      tp_b[[s]][idx] <- tp_b[[s]][idx] - h
      grad[[s]][idx] <- (ll(tp_f) - ll(tp_b)) / (2 * h)
    }
  }
  grad
}
grad_fd <- fd_transition_grad(model, arbitrary_params$emission_coeffs, arbitrary_params$transition_parameters)

plot(grad_combined$grad_transition$`1`, grad_fd$`1`)
abline(a=0, b=1)
plot(grad_combined$grad_transition$`2`, grad_fd$`2`)
abline(a=0, b=1)
plot(grad_combined$grad_transition$`3`, grad_fd$`3`)
abline(a=0, b=1)


# initial parameters
x0 <- 0 *
  c(
  as.vector(HMC_prior(current_params = createEmissionCoeffs(model),
                      targetDensity = model$emission_model$emission_regression_coefficients_log_prior,
                      targetDensityGrad = function(x)finiteDiffGrad(model$emission_model$emission_regression_coefficients_log_prior, x)
  )$current_params
  ),
  unlist(lapply(model$transition_model$prior$precisions, function(x)t(chol(solve(x)))%*%rnorm(nrow(x)))))

tset <- optim(
              fn = function(par){
                arbitrary_params <- shapeParams(par, model)
                 paramLL(
                  emission_model = model$emission_model, transition_model = model$transition_model,
                  data_seq = model$data_list$individual_1,
                  emission_regression_coefficients = arbitrary_params$emission_coeffs,
                  transition_parameters = arbitrary_params$transition_parameters
                )
              },
  method = "BFGS", par = x0
)


shapeParams(tset$par, model)
arbitrary_params <- shapeParams(tset$par, model)
paramLLGrad(
  emission_model = model$emission_model, transition_model = model$transition_model,
  data_seq = model$data_list$individual_1,
  emission_regression_coefficients = arbitrary_params$emission_coeffs,
  transition_parameters = arbitrary_params$transition_parameters
)



values <- seq(-30, 30, .2)
plot(values,
sapply(values, function(x){
  emission_regression_coefficients_ <- emission_regression_coefficients
  emission_regression_coefficients_[1,"mean",1] <- x
  paramLL(
    emission_model = model$emission_model, transition_model = model$transition_model,
    data_seq = model$data_list$individual_1,
    emission_regression_coefficients = emission_regression_coefficients_,
    transition_parameters = transition_parameters
  )
})
)
abline( v = emission_regression_coefficients[1,"mean",1])


# ## Testing posterior density gradient
# x <- x0
# x[] <- 100 * rnorm(length(x))
# g <- posteriorDensity(par = x, model = model)$gr + 0
# h <- 1e-6
# num <- numeric(length(x))
# for (i in seq_along(x)) {
#   xp <- xm <- x
#   xp[i] <- x[i] + h
#   xm[i] <- x[i] - h
#   fp <- posteriorDensity(par = xp, model = model)$fn + 0
#   fm <- posteriorDensity(par = xm, model = model)$fn + 0
#   num[i] <- (fp - fm) / (2 * h)
# }
#
# plot(num, g, xlab = "finite difference", ylab = "gr")
# abline(0, 1, col = "red")



test <- optim(par = x0,
              fn = function(par){-posteriorDensity(par = par, model = model)$fn},
              gr = function(par){-posteriorDensity(par = par, model = model)$gr},
              hessian = T, method = "BFGS"
)


test$convergence


sqwdefr = -posteriorDensity(par = test$par, model = model)$gr


estimated_transition <- shapeParams(test$par, model)$transition
qqplot(unlist(estimated_transition), unlist(transition_parameters))
abline(a=0, b=1)

qqplot(
  as.vector(shapeParams(test$par, model)$emiss),
  emission_regression_coefficients
)
abline(a=0, b=1)


## Testing posterior density gradient
x <- x0
g <- posteriorDensity(par = x, model = model)$gr + 0
h <- 1e-6
num <- numeric(length(x))

for (i in seq_along(x)) {
  xp <- xm <- x
  xp[i] <- x[i] + h
  xm[i] <- x[i] - h
  fp <- posteriorDensity(par = xp, model = model)$fn + 0
  fm <- posteriorDensity(par = xm, model = model)$fn + 0
  num[i] <- (fp - fm) / (2 * h)
}

plot(num, g, xlab = "finite difference", ylab = "gr")
abline(0, 1, col = "red")


