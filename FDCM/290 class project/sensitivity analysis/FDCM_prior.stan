functions {
  array[] matrix item_logprob(vector l0, vector lam, vector tau, matrix A,
                              array[] int att, row_vector mc, row_vector tc) {
    int Ni = num_elements(l0);
    int Nc = rows(A);
    int Ns = num_elements(mc);
    array[Ni] matrix[Nc, Ns] LP;
    for (i in 1:Ni) {
      vector[Nc] x = l0[i] + lam[i] * A[:, att[i]];
      matrix[Nc, Ns] eta = x * mc + tau[i] * rep_matrix(tc, Nc);
      for (c in 1:Nc) {
        LP[i, c] = eta[c] - log_sum_exp(eta[c]);
      }
    }
    return LP;
  }
}

data {
  int<lower=1> Np;
  int<lower=1> Ni;
  int<lower=1> Na;
  int<lower=2> Ns;
  array[Ni] int<lower=1, upper=Na> att;
  array[Np, Ni] int<lower=1, upper=Ns> Y;
  real<lower=0> sd_l0;
  real<lower=0> sd_lam;
  real<lower=0> sd_tau;
  real<lower=0> a_Vc;
}

transformed data {
  int Nc = 1;
  for (k in 1:Na) Nc *= 2;

  array[Na] int bit;
  bit[1] = 1;
  for (k in 2:Na) bit[k] = 2 * bit[k - 1];

  matrix[Nc, Na] A;
  for (c in 1:Nc)
    for (k in 1:Na)
      A[c, k] = ((c - 1) %/% bit[k]) % 2;

  row_vector[Ns] mc;
  row_vector[Ns] tc;
  for (s in 1:Ns) {
    int m = s - 1;
    mc[s] = m;
    tc[s] = (s == 1) ? 0 : Ns - m;
  }

  array[Ni, Np] int Yt;
  for (i in 1:Ni)
    for (p in 1:Np) Yt[i, p] = Y[p, i];
}

parameters {
  simplex[Nc] Vc;
  vector[Ni] l0;
  vector<lower=0>[Ni] lam;
  vector<lower=0>[Ni] tau;
}

model {
  l0  ~ normal(0, sd_l0);
  lam ~ normal(0, sd_lam);
  tau ~ normal(0, sd_tau);
  Vc  ~ dirichlet(rep_vector(a_Vc, Nc));

  array[Ni] matrix[Nc, Ns] LP = item_logprob(l0, lam, tau, A, att, mc, tc);
  matrix[Nc, Np] ll = rep_matrix(log(Vc), Np);
  for (i in 1:Ni)
    ll += LP[i][:, Yt[i]];
  for (p in 1:Np)
    target += log_sum_exp(col(ll, p));
}

generated quantities {
  vector[Np] log_lik;
  matrix[Np, Nc] post;
  {
    array[Ni] matrix[Nc, Ns] LP = item_logprob(l0, lam, tau, A, att, mc, tc);
    matrix[Nc, Np] ll = rep_matrix(0, Nc, Np);
    for (i in 1:Ni)
      ll += LP[i][:, Yt[i]];
    for (p in 1:Np) {
      vector[Nc] lj = log(Vc) + col(ll, p);
      log_lik[p] = log_sum_exp(lj);
      post[p] = softmax(lj)';
    }
  }
}
