

nChains <- 3
monitor <- c("beta", "sd.a", "sd.b", "sd.gamma", "gamma", "b")

# Dispersed starting values for the SDs (JAGS defaults can start every chain at the same point)
set.seed(618)
inits <- lapply(1:nChains, function(i) list(
  .RNG.name = "base::Wichmann-Hill",
  .RNG.seed = 618 + i,
  sd.a     = runif(1, 0.2, 3),
  sd.b     = runif(1, 0.2, 1.5),
  sd.gamma = runif(1, 0.05, 0.5)
))

# Fit with run.jags (chains in parallel), or load saved draws if the file exists
run_fit <- function(model, data, file, adapt, burnin, sample, thin = 1) {
  if (file.exists(file)) return(readRDS(file))
  fit <- run.jags(model = jus_model, monitor = monitor, data = data,
                  n.chains = nChains, inits = inits,
                  adapt = adapt, burnin = burnin, sample = sample, thin = thin,
                  method = "parallel", summarise = FALSE)
  post <- as.mcmc.list(fit)
  saveRDS(post, file)   # raw draws, before any post-processing
  post
}




