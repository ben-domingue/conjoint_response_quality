// The paper's model (one multiplier per person and attribute), fit jointly rather than
// on plugged-in pooled scores: part-worths of person i on attribute a are (1 + b_ia) beta_a.
data {
  int<lower=1> N; int<lower=1> T; int<lower=1> L; int<lower=1> K;
  array[L] int<lower=1, upper=K> att;
  array[T] int<lower=1, upper=N> id;
  matrix[T, L] D;
  array[T] int<lower=0, upper=1> y;
  int<lower=0> Th; array[Th] int<lower=1, upper=N> idh;
  matrix[Th, L] Dh; array[Th] int<lower=0, upper=1> yh;
  real<lower=0> omega_scale;
}
parameters {
  real alpha; real<lower=0> sd_pos; vector[N] nu;
  vector[L] beta; vector<lower=0>[K] omega; matrix[N, K] z;
}
model {
  matrix[N, L] B;
  for (l in 1:L) B[, l] = beta[l] * (1 + omega[att[l]] * z[, att[l]]);
  alpha ~ normal(0, 1); sd_pos ~ normal(0, 1); nu ~ std_normal();
  beta ~ normal(0, 1.5); omega ~ normal(0, omega_scale); to_vector(z) ~ std_normal();
  y ~ bernoulli_logit(alpha + sd_pos * nu[id] + rows_dot_product(D, B[id]));
}
generated quantities {
  vector[Th] ph;
  {
    matrix[N, L] B;
    for (l in 1:L) B[, l] = beta[l] * (1 + omega[att[l]] * z[, att[l]]);
    ph = inv_logit(alpha + sd_pos * nu[idh] + rows_dot_product(Dh, B[idh]));
  }
}
