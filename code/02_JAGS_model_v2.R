
jus_model <- "model {
  for (n in 1:N) {
    y[n] ~ dbern(p[n])
    logit(p[n]) <- a[case[n]] + b[just[n]] + gamma[term[n]] * R[just[n]] + theta * tenure[n]
  }


  for (i in 1:nCase) {
    mu.a[i] <- inprod(beta[], X[i, ])
    a.z[i] ~ dnorm(0, 1)
    a[i] <- mu.a[i] + sd.a * a.z[i]
  }

  for (j in 1:nJust) {
    b.raw[j] ~ dnorm(0, tau.b)
  }

  for (g in 1:2) {
    b.mean[g] <- inprod(b.raw[], G[, g]) / sum(G[, g])
  }

  for (j in 1:nJust) {
    b[j] <- b.raw[j] - b.mean[grp[j]]
  }

  gamma[1] ~ dnorm(0, 1)
  for (t in 2:nTerm) {
    gamma.z[t] ~ dnorm(0, 1)
    gamma[t] <- gamma[t - 1] + sd.gamma * gamma.z[t]
  }
  
  for (k in 1:K) { beta[k] ~ dnorm(0, 0.4) }
  sd.a ~ dnorm(0, 0.11) T(0, )
  sd.b ~ dunif(0, 3)
  sd.gamma ~ dunif(0, 1)
  tau.b <- pow(sd.b, -2)
  theta ~ dnorm(0, 0.16)
}"
