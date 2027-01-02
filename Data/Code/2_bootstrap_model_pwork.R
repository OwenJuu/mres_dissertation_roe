#NOTE TO SELF: Parameters to change when doing actual study
# - NBoot: use 500 instead of 100
# - The file name "cf_results_rKaitz_test100.rds" in section 11.
# - length.out = 20 in grid_w  <- seq(min(d$rKaitz), max(d$rKaitz), length.out = 20) to 40 maybe?
# - Uncomment some code if want to include year FE, and add "year_levels", "n_year" into clusterExport

# ---- 1. Data preparation ----
rm(list = setdiff(ls(), c("usoc_complete")))
gc()

post2010 <- usoc_complete %>%
  filter(year >= 2010)

d <- as.data.frame(post2010)
d$sqrt_expyrs  <- sqrt(d$expyrs)
d$birth_year_f <- factor(d$birth_year)
#d$year_f <- factor(d$year)


endo_bin <- c("ALevel", "VOC", "Bachelor", "HigherDeg")   # binary endogenous (probit first stage)
endo_all <- c(endo_bin, "sqrt_expyrs")                    # all endogenous (sqrt_expyrs uses OLS)
ctrl <- c("sex", "race", "numSib", "runemp_current", "rearn_current",
          "OtherDip_exclude", "birth_year_f")             # cohort fixed effects
inst <- c("runemp16_devi", "runemp18_devi", "runemp22_devi",
          "rearn16_devi", "rearn18_devi", "rearn22_devi",
          "hbachfee18_real", "runicount16", "PGLoan2016")

# keep only complete cases for the variables used
vars <- unique(c("isWorkingFT", "pidp", "rKaitz", endo_all, ctrl, inst))
d <- d[complete.cases(d[, vars]), ]
d$birth_year_f <- droplevels(d$birth_year_f)
cohort_levels  <- levels(d$birth_year_f)
n_cohort       <- nlevels(d$birth_year_f)

# IF year FE is added, then drop the comment
#d$year_f       <- droplevels(factor(d$year_f))
#year_levels    <- levels(d$year_f)
#n_year         <- nlevels(d$year_f)

# spline basis columns B1..B4 on regional Kaitz, computed once on the full sample
bcols <- paste0("B", 1:4)
d[bcols] <- as.data.frame(bs(d$rKaitz, df = 4))

# ---- 2. Formula building blocks ----
resid_names <- paste0("v_", endo_all)
inst_b  <- as.vector(outer(inst, bcols, paste, sep = ":"))         # instruments x spline
endo_b  <- as.vector(outer(endo_all, bcols, paste, sep = ":"))     # endogenous x spline
resid_b <- as.vector(outer(resid_names, bcols, paste, sep = ":"))  # residuals x spline

rhs1 <- paste(c(ctrl, bcols, inst, inst_b), collapse = " + ")     # first-stage regressors
rhs2 <- paste(c(ctrl, bcols, endo_all, endo_b, resid_names, resid_b), collapse = " + ")

# ---- 3. Control function estimator ----
cf_fit <- function(dat) {
  # Stop if a bootstrap draw lost a cohort: the reference group would change
  if (nlevels(droplevels(dat$birth_year_f)) != n_cohort)
    stop("cohort missing in this draw")
  dat$birth_year_f <- factor(dat$birth_year_f, levels = cohort_levels)
  
  #if (nlevels(droplevels(dat$year_f)) != n_year)
    #stop("year missing in this draw")
  #dat$year_f <- factor(dat$year_f, levels = year_levels)
  
  # Stage 1, probit: generalised residuals for the binary endogenous variables
  for (v in endo_bin) {
    f1 <- glm(as.formula(paste(v, "~", rhs1)), data = dat,
              family = binomial(link = "probit"))
    xi <- predict(f1, type = "link")
    dv <- dat[[v]]
    dat[[paste0("v_", v)]] <- dv * dnorm(xi) / pnorm(xi) -
      (1 - dv) * dnorm(xi) / pnorm(-xi)
  }
  
  # Stage 1, OLS: ordinary residuals for sqrt(expyrs)
  f1 <- lm(as.formula(paste("sqrt_expyrs ~", rhs1)), data = dat)
  dat$v_sqrt_expyrs <- resid(f1)
  
  # Stage 2, probit: outcome on endogenous, residuals, and their spline interactions
  f2 <- glm(as.formula(paste("isWorkingFT ~", rhs2)), data = dat,
            family = binomial(link = "probit"))
  list(coef = coef(f2), dat = dat)
}

# ---- 4. Spline object and rKaitz grid for the APE curves ----
bs_full <- bs(d$rKaitz, df = 4)
grid_w  <- seq(min(d$rKaitz), max(d$rKaitz), length.out = 20)
f_rhs2  <- as.formula(paste("~", rhs2))

# APE of each degree on the grid, Wooldridge (2015) Eq. 38-39:
# set the spline to w for everyone, switch the degree to 1 and to 0,
# keep each person's CF residuals and cohort, and average the change in P(isWorkingFT = 1).
ape_grid <- function(dat, coefs, grid, bs_obj, degs) {
  n   <- nrow(dat)
  out <- matrix(NA_real_, length(grid), length(degs), dimnames = list(NULL, degs))
  for (g in seq_along(grid)) {
    dat[bcols] <- as.data.frame(matrix(predict(bs_obj, grid[g]), n, 4, byrow = TRUE))
    for (v in degs) {
      d1 <- dat; d1[[v]] <- 1
      d0 <- dat; d0[[v]] <- 0
      X1 <- model.matrix(f_rhs2, d1)
      X0 <- model.matrix(f_rhs2, d0)
      out[g, v] <- mean(pnorm(X1 %*% coefs[colnames(X1)]) -
                          pnorm(X0 %*% coefs[colnames(X0)]))
    }
  }
  out
}

# ---- 5. Point estimate on the full sample ----
fit0    <- cf_fit(d)
est     <- fit0$coef
if (anyNA(est))
  stop("Point estimate has NA coefficients: ",
       paste(names(est)[is.na(est)], collapse = ", "))
ape_hat <- ape_grid(fit0$dat, est, grid_w, bs_full, endo_bin)

# ---- 6. Draw all bootstrap samples (individuals with replacement) ----
idx_by_id <- split(seq_len(nrow(d)), d$pidp)
ids       <- names(idx_by_id)
n_boot    <- 100                       # test run; set to 500 for final results
set.seed(2026)
draws <- lapply(seq_len(n_boot), function(b) {
  picked <- sample(ids, length(ids), replace = TRUE)
  unlist(idx_by_id[picked], use.names = FALSE)
})

# ---- 7. Worker: one replication returns coefficients and APEs ----
boot_one <- function(idx) {
  fit <- tryCatch(cf_fit(d[idx, ]), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  ape <- tryCatch(ape_grid(fit$dat, fit$coef, grid_w, bs_full, endo_bin),
                  error = function(e) NULL)
  list(coef = fit$coef, ape = ape)
}

# ---- 8. Start the cluster and export objects to the workers ----
n_cores <- 7
cl <- makeCluster(n_cores)
clusterEvalQ(cl, library(splines))
clusterExport(cl, c("d", "cf_fit", "ape_grid", "boot_one", "rhs1", "rhs2",
                    "f_rhs2", "bcols", "endo_bin", "bs_full", "grid_w",
                    "cohort_levels", "n_cohort"))

# ---- 9. Storage for all bootstrap output ----
boot_coef <- matrix(NA_real_, n_boot, length(est), dimnames = list(NULL, names(est)))
boot_ape  <- array(NA_real_, dim = c(length(grid_w), length(endo_bin), n_boot),
                   dimnames = list(NULL, endo_bin, NULL))

# ---- 10. Run in batches, printing as each replication finishes ----
for (start in seq(1, n_boot, by = n_cores)) {
  batch <- start:min(start + n_cores - 1, n_boot)
  res   <- parLapply(cl, draws[batch], boot_one)
  for (k in seq_along(res)) {
    b <- batch[k]
    if (!is.null(res[[k]])) {
      boot_coef[b, names(res[[k]]$coef)] <- res[[k]]$coef
      if (!is.null(res[[k]]$ape)) boot_ape[, , b] <- res[[k]]$ape
      cat(sprintf("Bootstrap %d / %d done\n", b, n_boot))
    } else {
      cat(sprintf("Bootstrap %d / %d FAILED\n", b, n_boot))
    }
    flush.console()
  }
}
stopCluster(cl)

# ---- 11. Save everything so plots never need a new bootstrap ----
saveRDS(list(est = est, boot_coef = boot_coef, ape_hat = ape_hat,
             boot_ape = boot_ape, grid_w = grid_w, endo_bin = endo_bin),
        "cf_results_rKaitz_test100.rds")   # change the name for the final run

# ---- 12. Coefficient table (rKaitz terms and cohort dummies included) ----
se <- apply(boot_coef, 2, sd, na.rm = TRUE)
ci <- apply(boot_coef, 2, quantile, probs = c(0.025, 0.975), na.rm = TRUE)

res_tab <- data.frame(estimate = est, boot_se = se, z = est / se,
                      ci_lower = ci[1, ], ci_upper = ci[2, ],
                      row.names = names(est))
res_tab
cat("Failed replications:", sum(!complete.cases(boot_coef)), "\n")
cat("Usable APE draws:", sum(apply(boot_ape, 3, function(x) !anyNA(x))), "\n")