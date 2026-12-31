// Solar Generation Model: Two-Level with Gamma Loss
// Level 1: Peak performance Y0 as smooth function of (azimuth, zenith)
// Level 2: Deviations modeled as gamma (always >= 0)
//
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   - Y0[i] is smooth function of (azimuth[i], zenith[i]), pre-fit upper envelope
//   - epsilon[i] ~ gamma(alpha, beta)
//   - epsilon[i] represents all losses (clouds, snow, dust, etc.)
//   - Constraint: observed_generation[i] <= Y0[i] (enforced in R, guaranteed in data)

data {
  int<lower=0> N;                    // number of observations
  vector<lower=0>[N] generation;     // observed generation (kWh)
  vector<lower=0>[N] Y0;             // peak performance capacity (kWh), pre-computed
}

parameters {
  real<lower=0> alpha;               // shape parameter
  real<lower=0> beta;                // rate parameter
}

model {
  // Priors: weakly informative
  alpha ~ exponential(0.5);          // prefer simpler (lower alpha)
  beta ~ exponential(1);
  
  // Model: loss follows gamma
  vector[N] loss = Y0 - generation;
  loss ~ gamma(alpha, beta);
}

generated quantities {
  // Log-likelihood for LOO-CV
  vector[N] log_lik;
  
  // Posterior predictive
  vector[N] loss_predicted;
  vector[N] generation_predicted;
  real mean_loss;
  
  mean_loss = alpha / beta;          // mean of gamma
  
  vector[N] loss = Y0 - generation;
  for (i in 1:N) {
    log_lik[i] = gamma_lpdf(loss[i] | alpha, beta);
    loss_predicted[i] = gamma_rng(alpha, beta);
    generation_predicted[i] = fmax(Y0[i] - loss_predicted[i], 0);
  }
}
