library(rstan)
library(loo)
rstan_options(auto_write = TRUE)

n_chains <- 2
options(mc.cores = n_chains)

target_wd <- "/home/akislyonkova/DCM/fdcm"
if (dir.exists(target_wd) && normalizePath(getwd()) != normalizePath(target_wd)) setwd(target_wd)
source("FDCM_helpers.R")

respMatrix <- as.matrix(read.table("dark3.txt"))
respMatrix <- respMatrix[sample(nrow(respMatrix), 1000), ]
storage.mode(respMatrix) <- "integer"

Ns <- 5
Na <- 3
Nc <- 2^Na
Ni <- ncol(respMatrix)
Np <- nrow(respMatrix)
att <- rep(1:Na, each = Ni / Na)          # items 1-9, 10-18, 19-27

stopifnot(Ni == 27, !anyNA(respMatrix), all(respMatrix >= 1L & respMatrix <= Ns))

model <- stan_model("FDCM_flex.stan")

fit_model <- function(quad, seed = 2026) {
  sdat <- list(Np = Np, Ni = Ni, Na = Na, Ns = Ns, att = att, quad = quad, Y = respMatrix)
  t0 <- Sys.time()
  fit <- sampling(model, data = sdat, chains = n_chains, iter = 6000, seed = seed,
                  init = function(chain_id) list(Vc = rep(1 / Nc, Nc)))
  print(difftime(Sys.time(), t0, units = "mins"))
  saveRDS(fit, sprintf("fdcm_D3_%s.rds", c("orig", "Q")[quad + 1]))
  fit
}

fit_orig <- fit_model(0)
fit_Q    <- fit_model(1)


for (nm in c("orig", "Q")) {
  fit <- get(paste0("fit_", nm))
  cat("\n==", nm, "==\n")
  check_hmc_diagnostics(fit)
  s <- summary(fit, pars = c("Vc", "l0", "lam", "tau"))$summary
  cat("max Rhat:", round(max(s[, "Rhat"], na.rm = TRUE), 3), "\n")
}


cor_l0_tau <- function(fit) {
  d <- rstan::extract(fit, c("l0", "tau"))
  sapply(seq_len(Ni), function(i) cor(d$l0[, i], d$tau[, i]))
}
cat("\nMean |cor(l0, tau)|  orig:", round(mean(abs(cor_l0_tau(fit_orig))), 2),
    "  Q:", round(mean(abs(cor_l0_tau(fit_Q))), 2), "\n")


loo_orig <- get_loo(fit_orig)
loo_Q    <- get_loo(fit_Q)
print(loo_compare(loo_orig, loo_Q))
print(elpd_diff(loo_orig, loo_Q))     # Q minus orig; positive favours FDCM-Q


cl_orig <- classify_from_fit(fit_orig, Na)
cl_Q    <- classify_from_fit(fit_Q, Na)
cat("\nProfile agreement (orig vs Q):", round(mean(cl_orig$map_class == cl_Q$map_class), 3), "\n")
cat("Attribute-level agreement:", round(colMeans(cl_orig$attr_hat == cl_Q$attr_hat), 3), "\n")
print(table(orig = cl_orig$map_class, Q = cl_Q$map_class))
