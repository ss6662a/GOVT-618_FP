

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

# Drop constant columns (e.g. gamma_rel[t0] is 0 by construction) so Rhat/ESS are defined
drop_const <- function(post) {
  m <- do.call(rbind, lapply(post, as.matrix))
  post[, colnames(m)[apply(m, 2, sd) > 0]]
}

# Rank-normalized Rhat and ESS for every non-constant parameter
conv_tbl <- function(post) {
  summarise_draws(as_draws_array(drop_const(post)), "rhat", "ess_bulk", "ess_tail")
}
headline <- function(tbl) {
  c(max_rhat = max(tbl$rhat, na.rm = TRUE),
    min_ess_bulk = min(tbl$ess_bulk, na.rm = TRUE),
    min_ess_tail = min(tbl$ess_tail, na.rm = TRUE))
}

# Identified quantities from raw draws:
#  b_c       justice baseline relative to their party's average
#  gamma_rel party effect relative to t0
#  gap       R-minus-D gap per term, averaging b over ALL justices of each party
#  gapS      same gap, averaging b over the justices who served in that term
# gap and gapS are unchanged by the gamma/b trade-off (gamma shifts up by c, R-justice b down
# by 0.5c, D-justice b up by 0.5c), so they are identified levels, not just changes.
recenter <- function(ch) {
  m  <- as.matrix(ch)
  b  <- m[, paste0("b[", 1:nJ, "]")]
  g  <- m[, paste0("gamma[", idx, "]")]
  bR <- rowMeans(b[,  isR, drop = FALSE])
  bD <- rowMeans(b[, !isR, drop = FALSE])
  
  gap  <- g + (bR - bD)
  gapS <- sapply(seq_along(idx), function(k) {
    sR <- isR  & serving[, idx[k]]
    sD <- !isR & serving[, idx[k]]
    g[, k] + rowMeans(b[, sR, drop = FALSE]) - rowMeans(b[, sD, drop = FALSE])
  })
  
  b[,  isR] <- b[,  isR] - bR
  b[, !isR] <- b[, !isR] - bD
  g_rel <- g - g[, 1]
  
  colnames(b)     <- paste0("b_c[", 1:nJ, "]")
  colnames(g_rel) <- paste0("gamma_rel[", idx, "]")
  colnames(gap)   <- paste0("gap[", idx, "]")
  colnames(gapS)  <- paste0("gapS[", idx, "]")
  rest <- m[, !grepl("^(b|gamma)\\[", colnames(m)), drop = FALSE]
  mcmc(cbind(rest, b, g_rel, gap, gapS), start = start(ch), thin = thin(ch))
}




n_adapt_t <- 10; n_upd_t <- 10
tm <- system.time({
  jm_t <- jags.model(textConnection(model_final), data = dat, inits = inits,
                     n.chains = nChains, n.adapt = n_adapt_t)
  update(jm_t, n_upd_t)
})
tm

sec_per_iter <- unname(tm["elapsed"]) / (nChains * (n_adapt_t + n_upd_t))
cores <- min(nChains, parallel::detectCores())

c(sec_per_chain_iter = sec_per_iter,
  est_pilot_minutes = sec_per_iter * (500 + 1000 + 2000) * nChains / cores / 60,
  est_full_hours    = sec_per_iter * (1000 + 10000 + 20000) * nChains / cores / 3600)


post_full <- run_fit(model_final, dat, "output/post_rw1946_final.rds",
                     adapt = 1000, burnin = 10000, sample = 10000, thin = 2)
saveRDS(list(jlook = jlook, term_tbl = term_tbl, t0 = t0), "output/index_maps_t0.rds")




