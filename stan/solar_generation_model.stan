// Solar Generation Model: Two-Level Hierarchical Model
// Level 1: Peak performance Y0 as smooth function of (azimuth, zenith)
// Level 2: Deviations modeled as log-normal (always >= 0)
//
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   - Y0[i] is smooth function of (azimuth[i], zenith[i])
//   - epsilon[i] ~ lognormal(mu_loss, sigma_loss)
//   - epsilon[i] represents all losses (clouds, snow, dust, etc.)
//   - Constraint: observed_generation[i] <= Y0[i] (always, by construction)

data {
  int<lower=0> N;                    // number of observations
  vector[N] generation;              // observed generation (kWh)
  vector[N] azimuth;                 // solar azimuth (degrees, 0-360)
  vector[N] zenith;                  // solar zenith (degrees, 0-90 is day)
  
  // Spline basis for smooth surface (pre-computed in R)
  int<lower=0> K_basis;              // number of basis functions
  matrix[N, K_basis] X_basis;        // basis matrix for Y0 smooth surface
}

transformed data {
  // Pre-compute log-space basis to ensure Y0 > 0
  matrix[N, K_basis] log_X_basis = log(X_basis + 1);  // add 1 to avoid log(0)
}

parameters {
  vector[K_basis] beta;              // coefficients for smooth surface
  real<lower=0> sigma_loss;          // scale of log-normal losses
  real mu_loss;                      // location of log-normal losses (can be negative)
}

model {
  // Priors
  beta ~ normal(0, 10);
  sigma_loss ~ exponential(0.5);
  mu_loss ~ normal(-1, 2);           // expect most loss is small
  
  // Model: observed generation with log-normal loss
  // Y0 = exp(X_basis * beta)  to keep Y0 positive
  vector[N] Y0 = exp(X_basis * beta);
  vector[N] loss = Y0 - generation;
  
  // Likelihood: loss values follow log-normal
  // This constrains loss >= 0, ensuring generation <= Y0
  loss ~ lognormal(mu_loss, sigma_loss);
}

generated quantities {
  // For posterior predictive checks and diagnostics
  vector[N] loss_predicted;
  vector[N] generation_predicted;
  
  vector[N] Y0_gen = exp(X_basis * beta);
  for (i in 1:N) {
    loss_predicted[i] = lognormal_rng(mu_loss, sigma_loss);
    generation_predicted[i] = Y0_gen[i] - loss_predicted[i];
  }
}
