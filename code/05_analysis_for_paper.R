
# same as 05_analysis, but with different themed graphs


# From Alisun's model run ----

## saved draws, raw and centered ----
post <- readRDS("output/post_rw1946_final.rds")
post_c <- readRDS("output/post_t0_centered.rds")

## index maps ----
maps <- readRDS("output/index_maps_t0.rds")
jlook <- maps$jlook
term_tbl <- maps$term_tbl

## raw justice data ----
jus_raw <- read_csv("data/raw/SCDB_justice.csv")



# Analysis/Visualizations ----

# Paper theme: white page, dark text, light grid ----
bg_col   <- "white"
line_col <- "#6A3D9A"          # darker purple, reads well on white
grid_col <- "grey88"
dem_col  <- "#2166AC"          # Democratic appointees
rep_col  <- "#B2182B"          # Republican appointees

theme_results <- theme(
  panel.background = element_rect(fill = bg_col, color = NA),
  plot.background  = element_rect(fill = bg_col, color = NA),
  panel.grid.major = element_line(color = grid_col, linewidth = 0.4),
  panel.grid.minor = element_blank(),
  text         = element_text(color = "black"),
  axis.text    = element_text(color = "grey20"),
  axis.ticks   = element_line(color = "grey40"),
  plot.title   = element_text(color = "black", face = "bold"),
  plot.subtitle = element_text(color = "grey30"),
  strip.text   = element_text(color = "black", face = "bold")
)

x_scale <- scale_x_continuous(breaks = seq(1955, 2025, 10))




## Raw gap vs model gap ----

nT <- max(jus$term)

# Raw gap: share of conservative votes by R appointees minus D appointees, per term
raw_gap <- jus %>%
  left_join(party_lookup, by = "justice") %>%
  mutate(appointee = ifelse(R > 0, "R", "D")) %>%
  group_by(term, term_year, appointee) %>%
  summarise(p_con = mean(jdir), .groups = "drop") %>%
  pivot_wider(names_from = appointee, values_from = p_con) %>%
  filter(term >= t0) %>%
  mutate(gap = R - D)

# Model gap: posterior mean and 95% interval of gapS per term
gS <- do.call(rbind, lapply(post_c, function(ch)
  as.matrix(ch)[, paste0("gapS[", t0:nT, "]")]))

model_gap <- tibble(term = t0:nT,
                    mean = colMeans(gS),
                    lo = apply(gS, 2, quantile, 0.025),
                    hi = apply(gS, 2, quantile, 0.975)) %>%
  left_join(term_tbl, by = "term")

xlim <- range(raw_gap$term_year)

p_raw <- ggplot(raw_gap, aes(term_year, gap)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_line(color = line_col, linewidth = 1.2) +
  geom_point(color = line_col, size = 1.8) +
  coord_cartesian(xlim = xlim) +
  x_scale +
  labs(x = NULL, y = "Difference in share of\nconservative votes (R − D)",
       title = "Raw Data") +
  theme_results

p_mod <- ggplot(model_gap, aes(term_year, mean)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = line_col, alpha = 0.3) +
  geom_line(color = line_col, linewidth = 1.2) +
  coord_cartesian(xlim = xlim) +
  x_scale +
  labs(x = "Term", y = "Gap in log-odds of a\nconservative vote (R − D)",
       title = "Model Estimate (adjusts for case effects)") +
  theme_results

p1 <- (p_raw / p_mod) +
  plot_annotation(theme = theme(
    plot.background = element_rect(fill = bg_col, color = NA)
  ))
p1
#ggsave("figs/raw_vs_model_gap.png", p1, width = 10, height = 7, dpi = 200, bg = "white")

## gap over time ----

start_year <- 1953   # drop the thin first terms (Warren alone as the R appointee)

gap2 <- model_gap %>% filter(term_year >= start_year)

# One row per era, for shading and labels
eras <- gap2 %>%
  group_by(era) %>%
  summarise(xmin = min(term_year) - 0.5,
            xmax = max(term_year) + 0.5, .groups = "drop") %>%
  arrange(xmin) %>%
  mutate(mid = (xmin + xmax) / 2,
         shade = row_number() %% 2 == 0)   # shade every other era

ytop <- max(gap2$hi) * 1.08

p2 <- ggplot() +
  geom_rect(data = filter(eras, shade),
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            fill = "grey50", alpha = 0.12) +               # was white on dark
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(data = gap2, aes(term_year, ymin = lo, ymax = hi),
              fill = line_col, alpha = 0.3) +
  geom_line(data = gap2, aes(term_year, mean),
            color = line_col, linewidth = 1.2) +
  geom_text(data = eras, aes(mid, ytop, label = era),
            vjust = 1, size = 4, color = "grey15", fontface = "bold") +
  scale_x_continuous(breaks = seq(1960, 2020, 10)) +
  labs(x = "Term",
       y = "Gap in log-odds of a conservative vote (R − D)",
       title = "Partisan Gap on the Supreme Court since 1953",
       subtitle = "Republican minus Democratic-appointed justices") +
  theme_minimal(base_size = 13) +
  theme_results

p2
#ggsave("figs/gapS_by_era.png", p2, width = 12, height = 5.5, dpi = 200, bg = "white")


## contrasts between eras ----

# Keep the same terms as item 2 (columns of gS line up with the rows of model_gap)
keep  <- model_gap$term_year >= start_year
gS_k  <- gS[, keep]
era_k <- model_gap$era[keep]

era_levels <- unique(era_k)     # in time order; check these names look right
era_levels

# One average gap per era, per posterior draw (rows = draws, columns = eras)
era_draws <- sapply(era_levels, function(e) rowMeans(gS_k[, era_k == e, drop = FALSE]))

# Summary per era
era_tbl <- tibble(era  = factor(era_levels, levels = era_levels),
                  mean = colMeans(era_draws),
                  lo   = apply(era_draws, 2, quantile, 0.025),
                  hi   = apply(era_draws, 2, quantile, 0.975))
era_tbl

# Contrasts between eras, with the probability that the later gap is larger
contrast <- function(later, earlier) {
  d <- era_draws[, later] - era_draws[, earlier]
  tibble(contrast = paste(later, "−", earlier),
         mean = mean(d), lo = quantile(d, 0.025), hi = quantile(d, 0.975),
         prob_larger = mean(d > 0))
}

n <- length(era_levels)
contrast_tbl <- bind_rows(
  lapply(2:n, function(i) contrast(era_levels[i], era_levels[i - 1])),  # each era vs. the one before
  contrast(era_levels[n], era_levels[2])                                 # latest vs. second era (edit if you want another pair)
)
contrast_tbl %>% knitr::kable(digits = 2)

# Plot: era averages with 95% intervals
p3 <- ggplot(era_tbl, aes(era, mean)) +
  geom_pointrange(aes(ymin = lo, ymax = hi),
                  color = line_col, linewidth = 1.1, size = 0.9) +
  expand_limits(y = 0) +
  labs(x = NULL,
       y = "Average gap in log-odds (R − D)",
       title = "Average Partisan Gap by Court Era") +
  theme_minimal(base_size = 13) +
  theme_results +
  theme(panel.grid.major.x = element_blank())

p3
#ggsave("figs/gap_by_era.png", p3, width = 7, height = 5, dpi = 200, bg = "white")


## Justice plot ----

nJ <- max(jus$just)

# Draws of b_c for every justice
b_draws <- do.call(rbind, lapply(post_c, function(ch)
  as.matrix(ch)[, paste0("b_c[", 1:nJ, "]")]))

# Justice names and party
jnames <- jus %>% group_by(just) %>% summarise(name = first(justiceName), .groups = "drop")

b_tbl <- tibble(just = 1:nJ,
                mean = colMeans(b_draws),
                lo   = apply(b_draws, 2, quantile, 0.025),
                hi   = apply(b_draws, 2, quantile, 0.975)) %>%
  left_join(jnames, by = "just") %>%
  left_join(jlook %>% select(just, R), by = "just") %>%
  mutate(party = ifelse(R > 0, "Republican appointees", "Democratic appointees"))

p5 <- ggplot(b_tbl, aes(mean, reorder(name, mean), color = party)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey40", linewidth = 0.7) +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.35, linewidth = 0.7) +
  facet_wrap(~ party, scales = "free_y") +
  scale_color_manual(values = c("Democratic appointees" = dem_col,
                                "Republican appointees" = rep_col),
                     guide = "none") +
  labs(x = "Lean relative to party average (log-odds; greater = more conservative)",
       y = NULL,
       title = "Justices Differences Within Party",
       subtitle = "Dashed line is average for that party's appointees") +
  theme_minimal(base_size = 12) +
  theme_results +
  theme(strip.text = element_text(color = "black", face = "bold", size = 12),
        panel.grid.major.y = element_blank(),
        panel.spacing = unit(1.5, "lines"))

p5
#ggsave("figs/justice_lean_within_party.png", p5, width = 11, height = 7, dpi = 200, bg = "white")



## case features plot ----

post_mat <- do.call(rbind, lapply(post, as.matrix))
K <- ncol(X)

beta_draws <- post_mat[, paste0("beta[", 1:K, "]")]
colnames(beta_draws) <- colnames(X)

issue_lab <- c("2" = "Civil rights", "3" = "First Amendment", "4" = "Due process",
               "5" = "Privacy", "6" = "Attorneys", "7" = "Unions",
               "8" = "Economic activity", "9" = "Judicial power", "10" = "Federalism",
               "11" = "Interstate relations", "12" = "Federal taxation",
               "13" = "Miscellaneous", "14" = "Private law", "99" = "Unknown")

beta_tbl <- tibble(term   = colnames(X),
                   median = apply(exp(beta_draws), 2, median),
                   lo     = apply(exp(beta_draws), 2, quantile, 0.025),
                   hi     = apply(exp(beta_draws), 2, quantile, 0.975)) %>%
  filter(term != "(Intercept)") %>%
  mutate(group = case_when(
    str_starts(term, "issue_area") ~ "Issue area (vs. criminal procedure)",
    str_starts(term, "lc_dir")     ~ "Lower-court direction (vs. conservative)",
    str_starts(term, "cert")       ~ "Cert reason (vs. conflict)",
    str_starts(term, "src")        ~ "Case source (vs. federal appeals)",
    str_starts(term, "pet_grp")    ~ "Petitioner (vs. business)",
    str_starts(term, "resp_grp")   ~ "Respondent (vs. business)",
    TRUE                           ~ "Lower-court disagreement"),
    label = str_remove(term, "^(issue_area|lc_dir|cert|src|pet_grp|resp_grp)"),
    label = ifelse(group == "Issue area (vs. criminal procedure)",
                   recode(label, !!!issue_lab), label))

beta_plot <- beta_tbl %>% filter(group != "Lower-court disagreement")

p6a <- ggplot(beta_tbl, aes(median, reorder(label, median))) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "grey40") +
  geom_pointrange(aes(xmin = lo, xmax = hi),
                  color = line_col, size = 0.35, linewidth = 0.7) +
  facet_wrap(~ group, scales = "free_y", ncol = 3,
             labeller = label_wrap_gen(width = 28)) +
  scale_x_log10() +
  labs(x = "Odds ratio for a conservative vote (log scale; greater than 1 = more conservative)",
       y = NULL,
       title = "Case Effects that Gather more Conservative Votes") +
  theme_minimal(base_size = 11) +
  theme_results +
  theme(strip.text         = element_text(color = "black", face = "bold", size = 10),
        panel.grid.major.y = element_blank(),
        panel.spacing      = unit(1.2, "lines"))

p6a
#ggsave("figs/case_effects.png", p6a, width = 13, height = 6.5, dpi = 200, bg = "white")  # note: was "gsave" (typo)


# party vs justice vs case ----

sd_case    <- post_mat[, "sd.a"]            # case-to-case spread, beyond the covariates
sd_justice <- apply(b_draws, 1, sd)         # spread among justices within their own party
party_push <- rowMeans(gS_k) / 2            # party-linked shift per justice: half the average gap

cmp <- bind_rows(
  tibble(source = "Case (unexplained by covariates)", v = sd_case),
  tibble(source = "Individual justice (within party)", v = sd_justice),
  tibble(source = "Party of appointing president (all years)",    v = party_push)
) %>%
  group_by(source) %>%
  summarise(mean = mean(v), lo = quantile(v, 0.025), hi = quantile(v, 0.975))


recent <- era_k == "Roberts"     # edit to match era_levels
party_recent <- rowMeans(gS_k[, recent, drop = FALSE]) / 2

cmp2 <- bind_rows(
  cmp,
  tibble(source = "Party (Roberts era only)", mean = mean(party_recent),
         lo = quantile(party_recent, 0.025), hi = quantile(party_recent, 0.975))
)


p6b <- ggplot(cmp2, aes(mean, reorder(source, mean))) +
  geom_pointrange(aes(xmin = lo, xmax = hi),
                  color = line_col, linewidth = 1.1, size = 0.9) +
  expand_limits(x = 0) +
  labs(x = "Typical size of the push on a vote (log-odds)",
       y = NULL,
       title = "Party vs. Justice vs. Case") +
  theme_minimal(base_size = 13) +
  theme_results +
  theme(panel.grid.major.y = element_blank())

p6b
ggsave("figs/party_vs_case.png", p6b, width = 8, height = 4, dpi = 200, bg = "white")
cmp2

## table of main results ----

era_years <- model_gap %>%
  filter(term_year >= start_year) %>%
  group_by(era) %>%
  summarise(Years = paste(min(term_year), max(term_year), sep = "–"), .groups = "drop")

tab <- tibble(
  era   = era_levels,
  gap   = colMeans(era_draws),
  lo    = apply(era_draws, 2, quantile, 0.025),
  hi    = apply(era_draws, 2, quantile, 0.975),
  or    = apply(exp(era_draws), 2, median)
) %>%
  left_join(era_years, by = "era") %>%
  transmute(Era = era,
            Years,
            `Average gap (log-odds)` = sprintf("%.2f", gap),
            `95% interval`           = sprintf("%.2f to %.2f", lo, hi),
            `Odds ratio (R vs. D)`   = sprintf("%.1f", or))

tab



library(gt)

tab_gt <- gt(tab) %>%
  tab_header(title = "Average Partisan Gap by Court Era") %>%
  tab_options(
    table.background.color         = "white",
    heading.background.color       = "white",
    column_labels.background.color = "grey92",
    table.font.color               = "black",
    column_labels.font.weight      = "bold",
    table_body.hlines.color        = "grey85",
    table.border.top.color         = "white",
    table.border.bottom.color      = "white"
  ) %>%
  cols_align("center", columns = -Era)

tab_gt
gtsave(tab_gt, "figs/era_table.png")   # needs the webshot2 package and Chrome installed