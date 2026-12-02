

# Params ----

nChains = 3
burnIn = 10000
thin = 2
nDraws = 20000

# Model ----

jm <- jags.model(
  textConnection(jus_model),
  data = dat,
  n.chains = nChains
  )

update(jm, n.iter = burnIn) # burn-in

post <- coda.samples( # draws
  jm,
  variable.names = c("beta", "sd.a", "sd.b", "sd.gamma", "gamma", "b", "theta"),
  n.iter = nDraws,
  thin = thin
)


# to save MCMC draws ----

# Save the posterior draws
#dir.create("output", showWarnings = FALSE)
saveRDS(post, "output/post_prelim.rds")

# Later, in a new session
#library(coda)                      # load coda first so the mcmc.list class is recognized
#post <- readRDS("output/post_prelim.rds")






