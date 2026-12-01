set.seed(111427)

# Params ----
nChains = 2
burnIn = 2000
thin = 2
nDraws = 4000

# Data ----
dat_basic <- dat[c("N", "y", "case", "just", "nCase", "X", "K", "R")]

load.module("glm")  

# Model ----
jm_basic <- jags.model(
  textConnection(basic_model),
  data = dat_basic,
  n.chains = nChains
)

update(jm_basic, n.iter = burnIn) # burn-in

post_basic <- coda.samples( # draws
  jm_basic,
  variable.names = c("beta", "delta"),
  n.iter = nDraws,
  thin = thin
)

  # Convergence Diagnostics ----
gelman.diag(post_basic, multivariate = FALSE)
effectiveSize(post_basic)
plot(post_basic[, c("delta", "beta[1]", "beta[2]")])

saveRDS(post_basic, "code/post_basic.rds")
