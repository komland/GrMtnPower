// Joint Hierarchical Solar Generation Model - Version 2
// ROBUST version using truncated likelihood for exponential loss
// 
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   Y0[i] = exp(c_0 + c_1·zen[i] + c_2·zen[i]^2 + Σ_k (a_k cos(k·az[i]) + b_k sin(k·az[i])))
//   epsilon[i] ~ exponential(lambda), truncated to [1e-5, ∞) for numerical stability
//
// Key improvements:
// - Truncated exponential avoids likelihood errors from very small loss values
// - Stronger prior on lambda (rate) to prevent divergence
// - Log-scale parameterization for numerical stability

data {
  int<lower=0> N;                    // number of observations
  vector<lower=0>[N] generation;     // observed generation (kWh)
  vector[N] azimuth;                 // azimuth in degrees [0, 360)
  vector<lower=0,upper=100>[N] zenith;  // zenith in degrees [0, 100]
  
  int<lower=1> K_fourier;            // number of Fourier harmonics (e.g., 5)
}

transformed data {
  // Convert azimuth to radians for Fourier series
  vector[N] az_rad = azimuth * pi() / 180.0;
  
  // Polynomial basis for zenith (normalized to [0,1])
  vector[N] zen_norm = zenith / 100.0;
  vector[N] zen2 = zen_norm .* zen_norm;
  
  real truncation_point = 1e-5;  // minimum allowed loss value
}

parameters {
  // Polynomial coefficients for zenith modulation
  real c0;                           // intercept (log scale)
  real c1;                           // linear zenith effect (log scale)
  real c2;                           // quadratic zenith effect (log scale)
  
  // Fourier coefficients for azimuth (K_fourier harmonics)
  vector[K_fourier] a_fourier;       // cosine amplitudes (log scale)
  vector[K_fourier] b_fourier;       // sine amplitudes (log scale)
  
  // Loss distribution: use log-normal instead to avoid exponential issues
  real mu_loss;                      // mean of log(loss)
  real<lower=0> sigma_loss;          // SD of log(loss)
}

model {
  // Priors: reasonably informative to prevent divergence
  c0 ~ normal(1, 0.8);               // log-scale peak ~2.7 kWh
  c1 ~ normal(-0.3, 0.4);            // modest zenith decay
  c2 ~ normal(0, 0.2);               // small quadratic
  
  a_fourier ~ normal(0, 0.3);        // regularize Fourier
  b_fourier ~ normal(0, 0.3);
  
  mu_loss ~ normal(-2, 1);           // expect loss ~ 0.1-0.2 kWh (log scale)
  sigma_loss ~ exponential(1);       // standard deviation
  
  // Construct Y0: peak performance capacity
  vector[N] Y0_log = c0 + c1 * zen_norm + c2 * zen2;
  
  // Add Fourier component
  for (k in 1:K_fourier) {
    Y0_log += a_fourier[k] * cos(k * az_rad) + b_fourier[k] * sin(k * az_rad);
  }
  
  vector[N] Y0 = exp(Y0_log);
  
  // Likelihood: loss distribution (log-normal for numerical stability)
  vector[N] loss = fmax(Y0 - generation, truncation_point);
  loss ~ lognormal(mu_loss, sigma_loss);
}

generated quantities {
  // For posterior predictive and diagnostics
  vector[N] Y0_pred;
  vector[N] loss_pred;
  vector[N] gen_pred;
  
  // Reconstruct Y0
  vector[N] Y0_log_gq = c0 + c1 * zen_norm + c2 * zen2;
  for (k in 1:K_fourier) {
    Y0_log_gq += a_fourier[k] * cos(k * az_rad) + b_fourier[k] * sin(k * az_rad);
  }
  Y0_pred = exp(Y0_log_gq);
  
  // Posterior predictive for generation
  for (i in 1:N) {
    loss_pred[i] = lognormal_rng(mu_loss, sigma_loss);
    gen_pred[i] = fmax(Y0_pred[i] - loss_pred[i], 0);
  }
  
  // Summary statistics
  real mean_loss = exp(mu_loss + 0.5 * sigma_loss^2);  // mean of log-normal
  real median_loss = exp(mu_loss);
}
