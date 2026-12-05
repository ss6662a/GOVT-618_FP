

jus_model <- "model {
  
  # likelihood: y = 1 if justice n casts a con vote, 0 if lib
  for (n in 1:N) {
    y[n] ~ dbern(p[n])
    logit(p[n]) <- a[case[n]] + b[just[n]] + gamma[term[n]] * R[just[n]]
  }

  # case effects
  for (i in 1:nCase) {
    mu.a[i] <- inprod(beta[], X[i, ])
    a.z[i] ~ dnorm(0, 1)
    a[i] <- mu.a[i] + sd.a * a.z[i]
  }

  # justice effects, baseline lean
  for (j in 1:nJust) { b[j] ~ dnorm(0, tau.b) }

  # no Republican appointees before t0, so gamma is not identified there
  for (t in 1:(t0 - 1)) { gamma[t] <- 0 }
  
  # partisan gap over time, effect of appointer part on con vote
  gamma[t0] ~ dnorm(0, 1) # gamma fixed at 0 when no republican-appointees were on court
  
  # after, gamma follows a random walk across terms
  for (t in (t0 + 1):nTerm) {
    gamma.z[t] ~ dnorm(0, 1)
    gamma[t] <- gamma[t - 1] + sd.gamma * gamma.z[t]
  }

  # priors
  for (k in 1:K) { beta[k] ~ dnorm(0, 0.4) }
  sd.a ~ dnorm(0, 0.11) T(0, )
  sd.b ~ dunif(0, 3)
  sd.gamma ~ dunif(0, 1)
  tau.b <- pow(sd.b, -2)
}"
