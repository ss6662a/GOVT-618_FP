
basic_model <- "model {

  # Case-level linear predictor
  for (i in 1:nCase) {
    mu[i] <- inprod(beta[], X[i, ])
  }

  # Likelihood
  for (n in 1:N) {
    y[n] ~ dbern(p[n])
    logit(p[n]) <- mu[case[n]] + delta * R[just[n]]
  }

  # Priors
  for (k in 1:K) {
    beta[k] ~ dnorm(0, 0.4)
  }
  delta ~ dnorm(0, 0.4)
}
"

