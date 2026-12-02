post_basic <- readRDS("code/post_basic.rds")
draws_basic <- as.matrix(post_basic)
b <- draws_basic[, c(paste0("beta[", 1:dat$K, "]"), "delta")]
colnames(b) <- c(colnames(X), "partisan_R")

basic_tbl <- tibble(
  term       = colnames(b),
  mean       = colMeans(b),
  lo         = apply(b, 2, quantile, 0.025),
  hi         = apply(b, 2, quantile, 0.975),
  prob_pos   = colMeans(b > 0),   # P(coef > 0 | data): pushes toward conservative
  odds_ratio = exp(colMeans(b))
)
print(basic_tbl, n = Inf)

ggplot(filter(basic_tbl, term != "(Intercept)"),
       aes(mean, reorder(term, mean))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = lo, xmax = hi)) +
  labs(x = "Log-odds of a conservative vote (posterior mean, 95% interval)",
       y = NULL,
       title = "Basic model: coefficient estimates")
;