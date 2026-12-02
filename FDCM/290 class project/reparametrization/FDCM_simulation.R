library(rstan)
library(loo)
rstan_options(auto_write = TRUE)

setwd("/home/akislyonkova/DCM/fdcm_sim/290")   
source("FDCM_helpers.R")


PILOT <- TRUE     # TRUE: tiny run to test the pipeline; FALSE: full run

cfg <- list(
  Np = 500, Ni = 15, Na = 3, Ns = 5,       
  rho = 0.5,
  l0_rng = c(-1, 0), lam_rng = c(0.8, 2),
  tau_rng = list(low = c(0.1, 0.4), high = c(0.4, 0.9)),
  chains = 2, iter = 2000,                 
  R = 30
)
if (PILOT) { cfg$R <- 2; cfg$iter <- 1000; cfg$Np <- 300 }

design <- expand.grid(gen_quad = c(0, 1), tau_cond = c("low", "high"),
                      rep = seq_len(cfg$R), stringsAsFactors = FALSE)

out_dir <- if (PILOT) "sim_results_pilot" else "sim_results"
dir.create(out_dir, showWarnings = FALSE)

mod <- stan_model("FDCM_flex.stan")
Nc  <- 2^cfg$Na

fit_one <- function(dat, quad, seed) {
  sdat <- list(Np = nrow(dat$Y), Ni = ncol(dat$Y), Na = cfg$Na, Ns = dat$Ns,
               att = dat$att, quad = quad, Y = dat$Y)
  sampling(mod, data = sdat, chains = cfg$chains, iter = cfg$iter,
           init = function(chain_id) list(Vc = rep(1 / Nc, Nc)),
           seed = seed, refresh = 0, cores = cfg$chains)
}


for (r in seq_len(nrow(design))) {
  f <- file.path(out_dir, sprintf("res_%03d.rds", r))
  if (file.exists(f)) next
  d <- design[r, ]
  cat(sprintf("[%s] dataset %d/%d  gen=%s tau=%s rep=%d\n",
              format(Sys.time(), "%H:%M:%S"), r, nrow(design),
              c("orig", "Q")[d$gen_quad + 1], d$tau_cond, d$rep))
  
  dat <- simulate_fdcm(cfg$Np, cfg$Ni, cfg$Na, cfg$Ns, gen_quad = d$gen_quad,
                       l0_rng = cfg$l0_rng, lam_rng = cfg$lam_rng,
                       tau_rng = cfg$tau_rng[[d$tau_cond]], rho = cfg$rho,
                       seed = 1000 + r)
  
  fits <- lapply(c(0, 1), function(q) fit_one(dat, q, seed = 5000 + r))
  loos <- lapply(fits, get_loo)
  dif  <- elpd_diff(loos[[1]], loos[[2]])      
  
  rows <- lapply(1:2, function(j) {
    s <- summarize_fit(fits[[j]], dat, fit_quad = c(0, 1)[j])
    s$elpd_loo         <- loos[[j]]$estimates["elpd_loo", "Estimate"]
    s$max_pareto_k     <- max(loos[[j]]$diagnostics$pareto_k)
    s$elpd_diff_Q_orig <- dif["diff"]          # >0 favours FDCM-Q
    s$elpd_diff_se     <- dif["se"]
    cbind(d, s)
  })
  saveRDS(do.call(rbind, rows), f)
}


res <- do.call(rbind, lapply(
  list.files(out_dir, pattern = "^res_\\d+\\.rds$", full.names = TRUE), readRDS))
res$gen <- c("orig", "Q")[res$gen_quad + 1]
res$fit <- c("orig", "Q")[res$fit_quad + 1]

agg <- function(vars, dat = res) {
  aggregate(dat[vars], by = list(gen = dat$gen, tau = dat$tau_cond, fit = dat$fit),
            FUN = mean, na.rm = TRUE)
}


print(agg(c("abs_cor_l0_tau", "abs_cor_lam_tau", "post_sd_tau",
            "rhat_max", "neff_min", "n_div")))


print(agg(c("bias_l0", "absbias_l0", "rmse_l0", "bias_lam", "absbias_lam", "rmse_lam",
            "bias_tau", "absbias_tau", "rmse_tau"), dat = res[res$matched, ]))


print(agg(c("cover_l0", "cover_lam", "cover_tau",
            "ciwidth_l0", "ciwidth_lam", "ciwidth_tau"), dat = res[res$matched, ]))


print(agg(c("prob_rmse", "prob_mae", "prob_max")))


print(agg(c("pccr", "accr")))


one <- res[res$fit_quad == 1, ]                    
one$favours_Q  <- one$elpd_diff_Q_orig > 0
one$decisive   <- abs(one$elpd_diff_Q_orig) > 2 * one$elpd_diff_se
print(aggregate(cbind(favours_Q, decisive) ~ gen + tau_cond, data = one, FUN = mean))

saveRDS(res, file.path(out_dir, "all_results.rds"))
