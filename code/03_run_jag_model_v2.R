# Params ----
nChains = 3
burnIn  = 10000
thin    = 2
nDraws  = 20000      # iterations per chain after burn-in

inits <- lapply(1:nChains, function(i)
  list(.RNG.name = "base::Wichmann-Hill", .RNG.seed = 618 + i))

# Model ----
fit <- run.jags(
  model     = jus_model,
  monitor   = c("beta", "sd.a", "sd.b", "sd.gamma", "gamma", "b"),
  data      = dat,
  n.chains  = nChains,
  inits     = inits,
  adapt     = 1000,
  burnin    = burnIn,
  sample    = nDraws / thin,   # kept draws per chain
  thin      = thin,
  method    = "parallel",
  summarise = FALSE            # skip slow built-in summaries
)

post <- as.mcmc.list(fit)
saveRDS(post, "output/post_final.rds")   # save raw draws BEFORE any post-processing
saveRDS(list(jlook = jlook, term_tbl = term_tbl, t0 = t0), "output/index_maps.rds")