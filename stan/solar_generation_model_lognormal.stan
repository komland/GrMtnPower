// Solar Generation Model: Two-Level with Log-Normal Loss
// Level 1: Peak performance Y0 as smooth function of (azimuth, zenith)
// Level 2: Deviations modeled as log-normal (always >= 0)
//
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   - Y0[i] is smooth function of (azimuth[i], zenith[i]), pre-fit upper envelope
//   - epsilon[i] ~ lognormal(mu, sigma)
//   - epsilon[i] represents all losses (clouds, snow, dust, etc.)
//   - Constraint: observed_generation[i] <= Y0[i] (enforced in R, guaranteed in data)

data {
  int<lower=0> N;                    // number of observations
  vector<lower=0>[N] generation;     // observed generation (kWh)
  vector<lower=0>[N] Y0;             // peak performance capacity (kWh), pre-computed
}

parameters {
  real mu;                           // location parameter (log-scale)
  real<lower=0> sigma;               // scale parameter
}

model {
  // Priors: weakly informative
  mu ~ normal(-1, 2);                // expect most losses small
  sigma ~ exponential(1);
  
  // Model: loss follows log-normal
  vector[N] loss = Y0 - generation;
  loss ~ lognormal(mu, sigma);
}

generated quantities {
  // Log-likelihood for LOO-CV
  vector[N] log_lik;
  
  // Posterior predictive
  vector[N] loss_predicted;
  vector[N] generation_predicted;
  
  vector[N] loss = Y0 - generation;
  for (i in 1:N) {
    log_lik[i] = lognormal_lpdf(loss[i] | mu, sigma);
    loss_predicted[i] = lognormal_rng(mu, sigma);
    generation_predicted[i] = fmax(Y0[i] - loss_predicted[i], 0);
  }
}
