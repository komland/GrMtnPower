data {
  int<lower=0> N;
  vector[N] generation;
  vector[N] doy_sin;
  vector[N] doy_cos;
  vector[N] hour_sin;
  vector[N] hour_cos;
  vector[N] doy_sin_hour_sin;
  vector[N] doy_sin_hour_cos;
  vector[N] doy_cos_hour_sin;
  vector[N] doy_cos_hour_cos;
  
  // Prior means and SDs from Stage 2
  vector[9] prior_mean;
  vector[9] prior_sd;
  real prior_dispersion_mean;
  real prior_dispersion_sd;
}

parameters {
  vector[9] beta;  // Fourier coefficients
  real<lower=0.1> dispersion;  // Gamma shape parameter (lower bounded for stability)
}

model {
  vector[N] mu;
  vector[N] alpha;  // Gamma shape
  vector[N] beta_param;  // Gamma rate = alpha / mu
  
  // Linear predictor (log scale)
  mu = exp(beta[1] +
           beta[2] * doy_sin +
           beta[3] * doy_cos +
           beta[4] * hour_sin +
           beta[5] * hour_cos +
           beta[6] * doy_sin_hour_sin +
           beta[7] * doy_sin_hour_cos +
           beta[8] * doy_cos_hour_sin +
           beta[9] * doy_cos_hour_cos);
  
  // Gamma parameterization: shape = 1/dispersion, rate = shape/mu
  alpha = rep_vector(1.0 / dispersion, N);
  beta_param = alpha ./ mu;
  
  // Prior: informative Gaussian on coefficients from Stage 2
  beta ~ normal(prior_mean, prior_sd);
  
  // Prior: weak prior on dispersion
  dispersion ~ normal(prior_dispersion_mean, prior_dispersion_sd);
  
  // Likelihood: Gamma distribution for positive values, ignore zeros
  for (n in 1:N) {
    if (generation[n] > 0) {
      generation[n] ~ gamma(alpha[n], beta_param[n]);
    }
  }
}

generated quantities {
  vector[N] log_lik;
  
  for (n in 1:N) {
    real mu_n = exp(beta[1] +
                    beta[2] * doy_sin[n] +
                    beta[3] * doy_cos[n] +
                    beta[4] * hour_sin[n] +
                    beta[5] * hour_cos[n] +
                    beta[6] * doy_sin_hour_sin[n] +
                    beta[7] * doy_sin_hour_cos[n] +
                    beta[8] * doy_cos_hour_sin[n] +
                    beta[9] * doy_cos_hour_cos[n]);
    real alpha_n = 1.0 / dispersion;
    real beta_n = alpha_n / mu_n;
    
    if (generation[n] > 0) {
      log_lik[n] = gamma_lpdf(generation[n] | alpha_n, beta_n);
    } else {
      log_lik[n] = 0;
    }
  }
}
