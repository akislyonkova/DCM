library(rstan)
library(loo)
rstan_options(auto_write = TRUE)

setwd("/home/akislyonkova/DCM/fdcm_sim/290")   
source("FDCM_helpers.R")

PILOT <- FALSE     # TRUE: tiny pipeline test; FALSE: full run


cfg <- list(
  Ni = 27, Na = 3, Ns = 5, rho = 0.5,
  l0_rng  = c(-1, 0), lam_rng = c(0.8, 2),
  tau_rng = list(realistic = c(0.05, 0.35),
                 moderate  = c(0.35, 0.90),
                 large     = c(0.90, 2.00)),
  Np_levels = c(1000, 2000),
  chains = 2, iter = 2000, R = 20
)
priors <- list(                       
  paper = c(l0 = 2, lam = 2, tau = 2),     
  tau1  = c(l0 = 2, lam = 2, tau = 1),
  tau05 = c(l0 = 2, lam = 2, tau = 0.5),
  all1  = c(l0 = 1, lam = 1, tau = 1)
)
a_Vc <- 2

if (PILOT) { cfg$R <- 2; cfg$iter <- 1000; cfg$Np_levels <- 300 }

design <- expand.grid(tau_cond = names(cfg$tau_rng), Np = cfg$Np_levels,
                      rep = seq_len(cfg$R), stringsAsFactors = FALSE)

out_dir <- if (PILOT) "priors_results_pilot" else "priors_results"
dir.create(out_dir, showWarnings = FALSE)

mod <- stan_model("FDCM_prior.stan")
Nc  <- 2^cfg$Na

fit_one <- function(dat, pr, seed) {
  sdat <- list(Np = nrow(dat$Y), Ni = ncol(dat$Y), Na = cfg$Na, Ns = dat$Ns,
               att = dat$att, Y = dat$Y,
               sd_l0 = pr[["l0"]], sd_lam = pr[["lam"]], sd_tau = pr[["tau"]], a_Vc = a_Vc)
  sampling(mod, data = sdat, chains = cfg$chains, iter = cfg$iter,
           init = function(chain_id) list(Vc = rep(1 / Nc, Nc)),
           seed = seed, refresh = 0, cores = cfg$chains)
}

for (r in seq_len(nrow(design))) {
  f <- file.path(out_dir, sprintf("res_%03d.rds", r))
  if (file.exists(f)) next
  d <- design[r, ]
  cat(sprintf("[%s] dataset %d/%d  tau=%s Np=%d rep=%d\n",
              format(Sys.time(), "%H:%M:%S"), r, nrow(design), d$tau_cond, d$Np, d$rep))

  dat <- simulate_fdcm(d$Np, cfg$Ni, cfg$Na, cfg$Ns, gen_quad = 0,
                       l0_rng = cfg$l0_rng, lam_rng = cfg$lam_rng,
                       tau_rng = cfg$tau_rng[[d$tau_cond]], rho = cfg$rho,
                       seed = 1000 + r)
  
  cnt     <- apply(dat$Y, 2, function(y) tabulate(y, nbins = dat$Ns))  
  min_cnt <- apply(cnt, 2, min)
  sparse  <- data.frame(
    mean_min_cat_n = mean(min_cnt),            
    prop_sparse10  = mean(min_cnt < 10),       
    prop_cat1_lt5  = mean(cnt[1, ] < 5),       
    prop_catK_lt5  = mean(cnt[dat$Ns, ] < 5)   
  )

  fits <- lapply(names(priors), function(p) fit_one(dat, priors[[p]], seed = 5000 + r))
  names(fits) <- names(priors)
  loos <- lapply(fits, get_loo)

  rows <- lapply(names(priors), function(p) {
    s  <- summarize_fit(fits[[p]], dat, fit_quad = 0)     
    dt <- rstan::extract(fits[[p]], "tau")$tau            
    sd_prior_tau <- priors[[p]][["tau"]] * sqrt(1 - 2 / pi)   
    s$tau_contraction <- 1 - (mean(apply(dt, 2, sd)) / sd_prior_tau)^2   
    s$tau_near0       <- mean(dt < 0.05)           
    s$tau_post_mean   <- mean(colMeans(dt))
    s$tau_true_mean   <- mean(dat$truth$tau)
    s$elpd_loo        <- loos[[p]]$estimates["elpd_loo", "Estimate"]
    dif <- elpd_diff(loos[["paper"]], loos[[p]])          
    s$elpd_diff_vs_paper <- unname(dif["diff"]); s$elpd_diff_se <- unname(dif["se"])
    s$max_pareto_k    <- max(loos[[p]]$diagnostics$pareto_k)
    cbind(d, prior = p, s, sparse)
  })
  saveRDS(do.call(rbind, rows), f)
}

res <- do.call(rbind, lapply(
  list.files(out_dir, pattern = "^res_\\d+\\.rds$", full.names = TRUE), readRDS))
saveRDS(res, file.path(out_dir, "all_results.rds"))
cat("Done:", nrow(res), "fits saved to", out_dir, "\n")
