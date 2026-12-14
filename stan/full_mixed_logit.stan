// Luke Miratrix's hierarchical conditional logit for paired choices (memo, Nov 2026).
// D holds first-minus-second profile differences in the full one-hot coding (no
// reference level). Each row of D sums to zero within an attribute, so D * u equals
// D * (u centred within attribute): the direction the likelihood can't see drops out
// here, and only summaries of u need centring (done in 05_full_model.R).
data {
  int<lower=1> N; int<lower=1> T; int<lower=1> L;
  array[T] int<lower=1, upper=N> id;
  matrix[T, L] D;
  array[T] int<lower=0, upper=1> y;
  int<lower=0> Th; array[Th] int<lower=1, upper=N> idh;
  matrix[Th, L] Dh; array[Th] int<lower=0, upper=1> yh;
  real<lower=0> tau_scale; real<lower=0> eta_lkj;
}
parameters {
  real alpha; real<lower=0> sd_pos; vector[N] nu;
  vector[L] beta; vector<lower=0>[L] tau;
  cholesky_factor_corr[L] Lc;
  matrix[N, L] z;
}
model {
  matrix[N, L] U = z * diag_pre_multiply(tau, Lc)';   // local: not written to the draws
  alpha ~ normal(0, 1); sd_pos ~ normal(0, 1); nu ~ std_normal();
  beta ~ normal(0, 1.5); tau ~ normal(0, tau_scale);
  Lc ~ lkj_corr_cholesky(eta_lkj); to_vector(z) ~ std_normal();
  y ~ bernoulli_logit(alpha + sd_pos * nu[id] + D * beta + rows_dot_product(D, U[id]));
}
generated quantities {
  vector[Th] ph;
  {
    matrix[N, L] U = z * diag_pre_multiply(tau, Lc)';
    ph = inv_logit(alpha + sd_pos * nu[idh] + Dh * beta + rows_dot_product(Dh, U[idh]));
  }
}
