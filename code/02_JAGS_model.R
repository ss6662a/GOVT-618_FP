

jus_model <- "model {

  for (n in 1:N) {
    y[n] ~ dbern(p[n])
    logit(p[n]) <- a[case[n]] + b[just[n]] + gamma[term[n]] * R[just[n]]
  }

  # case effects (centered)
  for (i in 1:nCase) {
    mu.a[i] <- inprod(beta[], X[i, ])
    a[i] ~ dnorm(mu.a[i], tau.a)
  }

  # justice baseline lean (centered)
  for (j in 1:nJust) { b[j] ~ dnorm(0, tau.b) }

  # gamma is a (centered) random walk over all terms, starting in term 1.
  # Before t0 (R = -0.5 for everyone) the data do not inform gamma: prior-driven.
  gamma[1] ~ dnorm(0, 1)
  for (t in 2:nTerm) {
    gamma[t] ~ dnorm(gamma[t - 1], tau.gamma)
  }

  for (k in 1:K) { beta[k] ~ dnorm(0, 0.4) }
  sd.a     ~ dnorm(0, 0.11) T(0, )
  sd.b     ~ dunif(0, 3)
  sd.gamma ~ dunif(0, 1)
  tau.a     <- pow(sd.a, -2)
  tau.b     <- pow(sd.b, -2)
  tau.gamma <- pow(sd.gamma, -2)
}"