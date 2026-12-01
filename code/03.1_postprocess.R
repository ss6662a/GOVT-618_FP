

post <- readRDS("output/post_final.rds")
nJ <- dat$nJust; nT <- dat$nTerm; isR <- dat$R > 0
idx <- t0:nT # identified terms only

recenter <- function(ch) {
  m  <- as.matrix(ch)
  b  <- m[, paste0("b[", 1:nJ, "]")]
  g  <- m[, paste0("gamma[", idx, "]")]
  bR <- rowMeans(b[,  isR, drop = FALSE])
  bD <- rowMeans(b[, !isR, drop = FALSE])
  gap <- g + (bR - bD) # R-minus-D appointee gap per term (uses raw b)
  b[,  isR] <- b[,  isR] - bR # within-party centering, per draw
  b[, !isR] <- b[, !isR] - bD
  g_rel <- g - g[, 1] # relative to t0 (first identified term)
  colnames(b)     <- paste0("b_c[", 1:nJ, "]")
  colnames(g_rel) <- paste0("gamma_rel[", idx, "]")
  colnames(gap)   <- paste0("gap[", idx, "]")
  rest <- m[, !grepl("^(b|gamma)\\[", colnames(m)), drop = FALSE]
  mcmc(cbind(rest, b, g_rel, gap), start = start(ch), thin = thin(ch))
}

post_c <- mcmc.list(lapply(post, recenter))
diag <- summarise_draws(as_draws_array(post_c))
diag %>% summarise(max_rhat = max(rhat, na.rm = TRUE), min_ess_bulk = min(ess_bulk, na.rm = TRUE),
                   min_ess_tail = min(ess_tail, na.rm = TRUE))
saveRDS(post_c, "output/post_final_centered.rds")