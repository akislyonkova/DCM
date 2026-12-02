
RES_FILE <- "sim_results/all_results.rds"      
res <- readRDS(RES_FILE)
res$gen <- c("orig", "Q")[res$gen_quad + 1]
res$fit <- c("orig", "Q")[res$fit_quad + 1]
res$ds  <- paste(res$gen, res$tau_cond, res$rep, sep = "_")   


summ <- function(df, vars) {
  keys <- unique(df[c("gen", "tau_cond", "fit")])
  do.call(rbind, lapply(seq_len(nrow(keys)), function(k) {
    s <- df[df$gen == keys$gen[k] & df$tau_cond == keys$tau_cond[k] &
            df$fit == keys$fit[k], ]
    cells <- lapply(vars, function(v) {
      x <- s[[v]][!is.na(s[[v]])]
      sprintf("%.3f (%.3f)", mean(x), sd(x) / sqrt(length(x)))
    })
    cbind(keys[k, ], n = nrow(s), as.data.frame(setNames(cells, vars)))
  }))
}


paired_diff <- function(df, v) {
  w <- reshape(df[c("ds", "gen", "tau_cond", "fit", v)],
               idvar = c("ds", "gen", "tau_cond"), timevar = "fit", direction = "wide")
  do.call(rbind, lapply(split(w, list(w$gen, w$tau_cond), drop = TRUE), function(s) {
    d <- s[[paste0(v, ".Q")]] - s[[paste0(v, ".orig")]]
    ci <- if (length(d) > 2 && sd(d) > 0) t.test(d)$conf.int else c(NA, NA)
    data.frame(gen = s$gen[1], tau_cond = s$tau_cond[1], metric = v, n = length(d),
               mean_diff_Q_minus_orig = mean(d), lo = ci[1], hi = ci[2])
  }))
}


res$fit_ok <- res$rhat_max < 1.05 & res$n_div == 0
bad <- tapply(!res$fit_ok, res$ds, any)
cat("Datasets with at least one problematic fit:", sum(bad), "of", length(bad), "\n")
print(table(gen = res$gen, tau = res$tau_cond, fit = res$fit, ok = res$fit_ok))
cat("Fits with Pareto k > 0.7:", sum(res$max_pareto_k > 0.7), "of", nrow(res), "\n")
cat("Min n_eff across fits:", round(min(res$neff_min)), "\n")


ok <- res[!bad[res$ds], ]

matched <- ok[ok$matched, ]
cat("\n== Parameter recovery, matched fits: mean (MCSE) over replications ==\n")
print(summ(matched, c("bias_l0", "bias_lam", "bias_tau",
                      "rmse_l0", "rmse_lam", "rmse_tau")))
cat("\n== 95% interval coverage (target 0.95) ==\n")
print(summ(matched, c("cover_l0", "cover_lam", "cover_tau")))


cat("\n== Probability recovery and classification, all fits ==\n")
print(summ(ok, c("prob_rmse", "prob_max", "pccr", "accr")))

cat("\n== Paired differences, Q minus orig (same datasets) ==\n")
cat("prob_rmse < 0 => Q recovers probabilities better; pccr/accr > 0 => Q classifies better\n")
print(do.call(rbind, lapply(c("prob_rmse", "pccr", "accr"), function(v) paired_diff(ok, v))),
      row.names = FALSE)


cat("\n== Posterior |cor| of tau with l0 / lam, and posterior SD of tau ==\n")
print(summ(ok, c("abs_cor_l0_tau", "abs_cor_lam_tau", "post_sd_tau")))


one <- ok[ok$fit_quad == 1, ]                    # one row per dataset
one$pick_Q    <- one$elpd_diff_Q_orig > 0
one$decisive  <- abs(one$elpd_diff_Q_orig) > 2 * one$elpd_diff_se
one$correct   <- ifelse(one$gen == "Q", one$pick_Q, !one$pick_Q)
one$correct_decisive <- one$correct & one$decisive
cat("\n== LOO picks the generating model (share of datasets) ==\n")
print(aggregate(cbind(correct, decisive, correct_decisive) ~ gen + tau_cond,
                data = one, FUN = mean))


pdf(file.path(dirname(RES_FILE), "sim_plots.pdf"), width = 9, height = 6)
ok$cell <- paste0("gen=", ok$gen, ", tau=", ok$tau_cond)
par(mar = c(9, 4, 3, 1))
boxplot(prob_rmse ~ fit + cell, data = ok, las = 2, col = c("grey85", "grey55"),
        ylab = "RMSE of P(Y = m | item, profile)",
        main = "Probability recovery by fitted model (orig = light, Q = dark)")
boxplot(pccr ~ fit + cell, data = ok, las = 2, col = c("grey85", "grey55"),
        ylab = "Pattern classification accuracy", main = "Classification accuracy")
boxplot(elpd_diff_Q_orig ~ cell, data = one, las = 2,
        ylab = "elpd(Q) - elpd(orig)", main = "LOO difference (>0 favours FDCM-Q)")
abline(h = 0, lty = 2)
dev.off()
cat("\nPlots saved to", file.path(dirname(RES_FILE), "sim_plots.pdf"), "\n")
