// Joint Hierarchical Solar Generation Model
// Level 1: Peak performance Y0(azimuth, zenith) via Fourier series + polynomial
// Level 2: Exponential loss distribution
//
// Model: observed_generation[i] = Y0[i] - epsilon[i]
// where:
//   Y0[i] = exp(c_0 + c_1·zen[i] + c_2·zen[i]^2 + Σ_k (a_k cos(k·az[i]) + b_k sin(k·az[i])))
//   epsilon[i] ~ exponential(lambda)
//
// Key: Fourier series on azimuth (periodic), polynomial on zenith (monotonic decay)
// All parameters fit jointly in Stan.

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
}

parameters {
  // Polynomial coefficients for zenith modulation
  real c0;                           // intercept
  real c1;                           // linear zenith effect
  real c2;                           // quadratic zenith effect
  
  // Fourier coefficients for azimuth (K_fourier harmonics)
  vector[K_fourier] a_fourier;       // cosine amplitudes
  vector[K_fourier] b_fourier;       // sine amplitudes
  
  // Loss distribution
  real<lower=0> lambda;              // exponential rate parameter
}

model {
  // Priors: tighter regularization for stability
  c0 ~ normal(1, 1);                 // expect log(Y0) ~ 1 at reference
  c1 ~ normal(-0.5, 0.5);            // zenith effect negative
  c2 ~ normal(0, 0.3);               // quadratic should be small
  
  a_fourier ~ normal(0, 0.5);        // tighter Fourier regularization
  b_fourier ~ normal(0, 0.5);
  
  lambda ~ exponential(1);
  
  // Construct Y0: peak performance capacity
  vector[N] Y0_log = c0 + c1 * zen_norm + c2 * zen2;
  
  // Add Fourier component (sum over harmonics)
  for (k in 1:K_fourier) {
    Y0_log += a_fourier[k] * cos(k * az_rad) + b_fourier[k] * sin(k * az_rad);
  }
  
  // Convert to linear scale (ensure Y0 > 0)
  vector[N] Y0 = exp(Y0_log);
  
  // Likelihood: exponential loss
  // Important: enforce Y0 >= observed generation to keep loss >= 0
  vector[N] loss = fmax(Y0 - generation, 1e-6);  // small positive floor
  loss ~ exponential(lambda);
}

generated quantities {
  // For diagnostics and predictions
  vector[N] Y0_pred;
  vector[N] loss_pred;
  vector[N] gen_pred;
  
  // Reconstruct Y0 for all observations
  vector[N] Y0_log_gq = c0 + c1 * zen_norm + c2 * zen2;
  for (k in 1:K_fourier) {
    Y0_log_gq += a_fourier[k] * cos(k * az_rad) + b_fourier[k] * sin(k * az_rad);
  }
  Y0_pred = exp(Y0_log_gq);
  
  // Posterior predictive for loss and generation
  for (i in 1:N) {
    loss_pred[i] = exponential_rng(lambda);
    gen_pred[i] = fmax(Y0_pred[i] - loss_pred[i], 0);
  }
}
