res <- all_results
res$tau_cond <- as.character(res$tau_cond)
res$tau_cond[res$tau_cond == "realistic"] <- "small"   # relabel "realistic" -> "small"
res$ds    <- paste(res$tau_cond, res$Np, res$rep, sep = "_")
res$cell  <- paste0("tau=", res$tau_cond, ", N=", res$Np)
res$prior <- factor(res$prior, levels = c("paper", "tau1", "tau05", "all1"))
res$tau_cond <- factor(res$tau_cond, levels = c("small", "moderate", "large"))


summ <- function(df, vars) {                      
  keys <- unique(df[c("tau_cond", "Np", "prior")])
  keys <- keys[order(keys$tau_cond, keys$Np, keys$prior), ]
  do.call(rbind, lapply(seq_len(nrow(keys)), function(k) {
    s <- df[df$tau_cond == keys$tau_cond[k] & df$Np == keys$Np[k] &
              df$prior == keys$prior[k], ]
    cells <- lapply(vars, function(v) {
      x <- s[[v]][!is.na(s[[v]])]
      sprintf("%.3f (%.3f)", mean(x), sd(x) / sqrt(length(x)))
    })
    cbind(keys[k, ], n = nrow(s), as.data.frame(setNames(cells, vars)))
  }))
}

paired_vs_ref <- function(df, v, ref = "paper") {  
  r <- df[df$prior == ref, c("ds", v)]; names(r)[2] <- "ref"
  o <- merge(df[df$prior != ref, c("ds", "tau_cond", "Np", "prior", v)], r, by = "ds")
  o$d <- o[[v]] - o$ref
  do.call(rbind, lapply(split(o, list(o$tau_cond, o$Np, o$prior), drop = TRUE), function(s) {
    ci <- if (nrow(s) > 2 && sd(s$d) > 0) t.test(s$d)$conf.int else c(NA, NA)
    data.frame(tau_cond = s$tau_cond[1], Np = s$Np[1], prior = s$prior[1], metric = v,
               n = nrow(s), mean_diff = mean(s$d), lo = ci[1], hi = ci[2])
  }))
}


res$fit_ok <- res$rhat_max < 1.05 & res$n_div == 0
cat("Problematic fits:", sum(!res$fit_ok), "of", nrow(res), "\n")
print(table(cell = res$cell, prior = res$prior, ok = res$fit_ok))
cat("Min n_eff:", round(min(res$neff_min)), "  Pareto k > 0.7:", sum(res$max_pareto_k > 0.7), "\n")
bad <- tapply(!res$fit_ok, res$ds, any)
ok  <- res[!bad[res$ds], ]                        
cat("Datasets dropped:", sum(bad), "of", length(bad), "\n")


cat("\n== Does the paper's 'large tau' failure reproduce? (paper prior) ==\n")
print(summ(ok[ok$prior == "paper", ],
           c("bias_tau", "rmse_tau", "cover_tau", "bias_l0", "bias_lam",
             "cover_l0", "cover_lam", "prob_rmse")))


cat("\n== Tau recovery and prior influence by prior ==\n")
print(summ(ok, c("bias_tau", "rmse_tau", "cover_tau", "tau_contraction", "tau_near0")))

cat("\n== Everything else by prior ==\n")
print(summ(ok, c("bias_lam", "rmse_lam", "cover_lam", "bias_l0", "cover_l0",
                 "prob_rmse", "pccr", "accr")))

cat("\n== Paired differences vs. paper prior (same datasets), 95% CI ==\n")
cat("rmse_tau/prob_rmse < 0 => better than paper prior; pccr/accr > 0 => better\n")
print(do.call(rbind, lapply(c("rmse_tau", "bias_tau", "prob_rmse", "pccr", "accr"),
                            function(v) paired_vs_ref(ok, v))), row.names = FALSE)


cat("\n== elpd difference vs. paper prior (|diff| < 2 SE => indistinguishable) ==\n")
print(summ(ok[ok$prior != "paper", ], c("elpd_diff_vs_paper", "elpd_diff_se")))


# ---- Plots: one file per graph --------------------------------------------------------
plot_dir <- file.path(OUT_DIR, "plots")
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

# Open a device, draw, close it, and report the path. `draw` is a function that plots.
save_plot <- function(name, draw, width = 10, height = 6) {
  path <- file.path(plot_dir, paste0(name, ".", PLOT_FORMAT))
  if (PLOT_FORMAT == "pdf") pdf(path, width = width, height = height)
  else png(path, width = width, height = height, units = "in", res = 300)
  on.exit(dev.off())
  par(mar = c(10, 4, 3, 1))
  draw()
  cat("Saved", path, "\n")
}


ok$cellp <- interaction(ok$prior, ok$cell, sep = " | ", lex.order = TRUE)
n_cells  <- nlevels(droplevels(ok$cellp)) / nlevels(ok$prior)
cols     <- rep(c("grey90", "grey70", "grey50", "grey30"), each = n_cells)

save_plot("tau_bias", function() {
  boxplot(bias_tau ~ cellp, data = ok, las = 2, col = cols, cex.axis = 0.6, xlab = "",
          ylab = "Bias in tau (mean over items)", main = "Tau bias by prior and condition")
  abline(h = 0, lty = 2)
})

save_plot("tau_coverage", function() {
  boxplot(cover_tau ~ cellp, data = ok, las = 2, col = cols, cex.axis = 0.6, xlab = "",
          ylab = "95% interval coverage for tau", main = "Tau coverage")
  abline(h = 0.95, lty = 2)
})

save_plot("classification_accuracy", function() {
  boxplot(pccr ~ cellp, data = ok, las = 2, col = cols, cex.axis = 0.6, xlab = "",
          ylab = "Pattern classification accuracy", main = "Classification accuracy")
})

