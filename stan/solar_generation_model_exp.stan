// Solar Generation Model: Two-Level with Exponential Loss
// Level 1: Peak performance Y0 as smooth function of (azimuth, zenith)
// Level 2: Deviations modeled as exponential (always >= 0)
//
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   - Y0[i] is smooth function of (azimuth[i], zenith[i]), pre-fit upper envelope
//   - epsilon[i] ~ exponential(lambda)
//   - epsilon[i] represents all losses (clouds, snow, dust, etc.)
//   - Constraint: observed_generation[i] <= Y0[i] (enforced in R, guaranteed in data)

data {
  int<lower=0> N;                    // number of observations
  vector<lower=0>[N] generation;     // observed generation (kWh)
  vector<lower=0>[N] Y0;             // peak performance capacity (kWh), pre-computed
}

parameters {
  real<lower=0> lambda;              // rate parameter of exponential loss
}

model {
  // Prior
  lambda ~ exponential(1);            // weakly informative
  
  // Model: loss follows exponential
  vector[N] loss = Y0 - generation;
  loss ~ exponential(lambda);
}

generated quantities {
  // Log-likelihood for LOO-CV
  vector[N] log_lik;
  
  // Posterior predictive
  vector[N] loss_predicted;
  vector[N] generation_predicted;
  
  vector[N] loss = Y0 - generation;
  for (i in 1:N) {
    log_lik[i] = exponential_lpdf(loss[i] | lambda);
    loss_predicted[i] = exponential_rng(lambda);
    generation_predicted[i] = fmax(Y0[i] - loss_predicted[i], 0);
  }
}
