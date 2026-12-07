
make_A <- function(Na) {
  Nc <- 2^Na
  sapply(seq_len(Na), function(k) ((0:(Nc - 1)) %/% 2^(k - 1)) %% 2)
}


cat_probs <- function(x, tau, Ns, quad) {
  K <- Ns - 1
  m <- 0:K
  tc <- if (quad == 1) m * (K - m) else ifelse(m == 0, 0, Ns - m)
  eta <- outer(x, m) + tau * matrix(tc, nrow = length(x), ncol = Ns, byrow = TRUE)
  eta <- eta - apply(eta, 1, max)
  p <- exp(eta)
  p / rowSums(p)
}


prob_array <- function(l0, lam, tau, att, A, Ns, quad) {
  Ni <- length(l0); Nc <- nrow(A)
  out <- array(NA_real_, c(Ni, Nc, Ns))
  for (i in seq_len(Ni)) {
    x <- l0[i] + lam[i] * A[, att[i]]
    out[i, , ] <- cat_probs(x, tau[i], Ns, quad)
  }
  out
}


simulate_fdcm <- function(Np, Ni, Na, Ns, gen_quad,
                          l0_rng = c(-1, 0), lam_rng = c(0.8, 2),
                          tau_rng = c(0.1, 0.4), rho = 0.5, seed = NULL) {
  stopifnot(Ni %% Na == 0)
  if (!is.null(seed)) set.seed(seed)
  
  att <- rep(seq_len(Na), each = Ni / Na)
  l0  <- runif(Ni, l0_rng[1],  l0_rng[2])
  lam <- runif(Ni, lam_rng[1], lam_rng[2])
  tau <- runif(Ni, tau_rng[1], tau_rng[2])
  
  Sigma <- matrix(rho, Na, Na); diag(Sigma) <- 1
  Z     <- matrix(rnorm(Np * Na), Np, Na) %*% chol(Sigma)
  alpha <- (Z > 0) * 1
  class_true <- 1L + as.integer(alpha %*% 2^(0:(Na - 1)))
  
  Y <- matrix(NA_integer_, Np, Ni)
  for (i in seq_len(Ni)) {
    x  <- l0[i] + lam[i] * alpha[, att[i]]
    P  <- cat_probs(x, tau[i], Ns, gen_quad)
    cp <- t(apply(P, 1, cumsum))
    u  <- runif(Np)
    Y[, i] <- 1L + as.integer(rowSums(u > cp[, 1:(Ns - 1), drop = FALSE]))
  }
  
  list(Y = Y, Ns = Ns, att = att, alpha = alpha, class_true = class_true,
       gen_quad = gen_quad, truth = list(l0 = l0, lam = lam, tau = tau))
}


classify_from_fit <- function(fit, Na) {
  A    <- make_A(Na)
  post <- rstan::extract(fit, pars = "post")$post          # draws x Np x Nc
  pbar <- apply(post, c(2, 3), mean)                        # Np x Nc
  list(pbar       = pbar,
       map_class  = max.col(pbar, ties.method = "first"),   # class index 1..Nc
       attr_prob  = pbar %*% A,                             # P(alpha_k = 1)
       attr_hat   = ((pbar %*% A) > 0.5) * 1)
}


get_loo <- function(fit) {
  ll    <- loo::extract_log_lik(fit, parameter_name = "log_lik", merge_chains = FALSE)
  r_eff <- loo::relative_eff(exp(ll))
  loo::loo(ll, r_eff = r_eff)
}


elpd_diff <- function(loo1, loo2) {
  d <- loo2$pointwise[, "elpd_loo"] - loo1$pointwise[, "elpd_loo"]
  c(diff = sum(d), se = sqrt(length(d)) * sd(d))
}


summarize_fit <- function(fit, dat, fit_quad) {
  Na <- ncol(dat$alpha)
  Ni <- ncol(dat$Y)
  matched <- (fit_quad == dat$gen_quad)
  
  d  <- rstan::extract(fit, pars = c("l0", "lam", "tau"))
  sm <- rstan::summary(fit, pars = c("Vc", "l0", "lam", "tau"))$summary
  
  cor_l0  <- sapply(seq_len(Ni), function(i) cor(d$l0[, i],  d$tau[, i]))
  cor_lam <- sapply(seq_len(Ni), function(i) cor(d$lam[, i], d$tau[, i]))
  
  cl <- classify_from_fit(fit, Na)
  out <- data.frame(
    fit_quad    = fit_quad,
    matched     = matched,
    rhat_max    = max(sm[, "Rhat"], na.rm = TRUE),
    neff_min    = min(sm[, "n_eff"], na.rm = TRUE),
    n_div       = rstan::get_num_divergent(fit),
    abs_cor_l0_tau  = mean(abs(cor_l0)),
    abs_cor_lam_tau = mean(abs(cor_lam)),
    post_sd_tau = mean(apply(d$tau, 2, sd)),
    pccr        = mean(cl$map_class == dat$class_true),        
    accr        = mean(cl$attr_hat == dat$alpha)               
  )
  
  A    <- make_A(Na)
  Ns   <- dat$Ns
  ndr  <- nrow(d$l0)
  idx  <- unique(round(seq(1, ndr, length.out = min(200, ndr))))
  P_true <- prob_array(dat$truth$l0, dat$truth$lam, dat$truth$tau,
                       dat$att, A, Ns, dat$gen_quad)
  P_hat  <- Reduce(`+`, lapply(idx, function(s)
    prob_array(d$l0[s, ], d$lam[s, ], d$tau[s, ], dat$att, A, Ns, fit_quad))) / length(idx)
  out$prob_rmse <- sqrt(mean((P_hat - P_true)^2))
  out$prob_mae  <- mean(abs(P_hat - P_true))
  out$prob_max  <- max(abs(P_hat - P_true))      # worst single cell
  

  for (p in c("l0", "lam", "tau")) {
    est <- colMeans(d[[p]]); tr <- dat$truth[[p]]
    ci  <- apply(d[[p]], 2, quantile, probs = c(0.025, 0.975))   # 2 x Ni
    out[[paste0("bias_",     p)]] <- if (matched) mean(est - tr)           else NA_real_
    out[[paste0("absbias_",  p)]] <- if (matched) mean(abs(est - tr))      else NA_real_
    out[[paste0("rmse_",     p)]] <- if (matched) sqrt(mean((est - tr)^2)) else NA_real_
    out[[paste0("cover_",    p)]] <- if (matched) mean(tr >= ci[1, ] & tr <= ci[2, ]) else NA_real_
    out[[paste0("ciwidth_",  p)]] <- if (matched) mean(ci[2, ] - ci[1, ])  else NA_real_
  }
  out
}