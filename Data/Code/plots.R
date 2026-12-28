## PLOTS FOR EFFECT ON isWorkingFT
res <- readRDS("cf_results_rKaitz_test100.rds")   # skip this line if the objects are still in memory

ok      <- apply(res$boot_ape, 3, function(x) !anyNA(x))
ape_ok  <- res$boot_ape[, , ok, drop = FALSE]
ci      <- apply(ape_ok, c(1, 2), quantile, probs = c(0.025, 0.975), na.rm = TRUE)

plot_df <- do.call(rbind, lapply(seq_along(res$endo_bin), function(j) {
  tibble(deg     = res$endo_bin[j],
         Kaitz   = res$grid_w,
         ape     = res$ape_hat[, j],
         ci_low  = ci[1, , j],
         ci_high = ci[2, , j])
}))
plot_df$deg <- factor(plot_df$deg, levels = res$endo_bin,
                      labels = c("A-level", "Vocational", "Bachelor", "Higher degree"))

ggplot(subset(plot_df, Kaitz > 0.5), aes(x = Kaitz, y = ape)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), fill = "steelblue", alpha = 0.2) +
  geom_line(colour = "steelblue", linewidth = 1) +
  facet_wrap(~deg) +
  labs(x = "Kaitz index",
       y = "Change in P(full-time work) relative to no degree") +
  theme_bw(base_size = 13)


## PLOTS FOR EFFECT ON LWAGE
res <- readRDS("cf_results_lwage.rds")   # skip this line if the objects are still in memory

ok     <- apply(res$boot_me, 3, function(x) !anyNA(x))
me_ok  <- res$boot_me[, , ok, drop = FALSE]
ci     <- apply(me_ok, c(1, 2), quantile, probs = c(0.025, 0.975), na.rm = TRUE)

plot_df <- do.call(rbind, lapply(seq_along(res$endo_bin), function(j) {
  tibble(deg     = res$endo_bin[j],
         Kaitz   = res$grid_w,
         me      = res$me_hat[, j],
         ci_low  = ci[1, , j],
         ci_high = ci[2, , j])
}))
plot_df$deg <- factor(plot_df$deg, levels = res$endo_bin,
                      labels = c("A-level", "Vocational", "Bachelor", "Higher degree"))

ggplot(subset(plot_df, Kaitz > 0.5), aes(x = Kaitz, y = me)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), fill = "steelblue", alpha = 0.2) +
  geom_line(colour = "steelblue", linewidth = 1) +
  facet_wrap(~deg) +
  labs(x = "Regional Kaitz index",
       y = "Marginal effect on log wage") +
  theme_bw(base_size = 13)