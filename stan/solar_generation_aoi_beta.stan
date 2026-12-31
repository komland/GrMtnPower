// Joint model: Y0(AOI) + Beta-distributed efficiency
// FIXED: Includes cos(AOI) term, relaxed lower bound
//
// Y0 = c0_base * max(cos(AOI), 0.0001) * exp(c1*AOI_norm + c2*AOI_norm^2)
// 
// efficiency η = generation / Y0 ~ Beta(alpha, beta)
//
// Panel specs: aspect=227° (SW), slope=32°, 6.741 kW nominal
// Data filter: generation > 0, zenith <= 100 (morning) or <= 90 (evening)

data {
  int<lower=1> N;
  vector<lower=0, upper=180>[N] aoi_deg;      // angle of incidence (degrees)
  vector<lower=0>[N] generation;              // observed generation (kWh/hr)
}

parameters {
  real<lower=0.1> c0_base;                    // Y0 base amplitude
  real<lower=-1, upper=1> c1;                 // AOI linear coefficient
  real<lower=-1, upper=1> c2;                 // AOI quadratic coefficient
  real<lower=0.1, upper=100> alpha;           // Beta shape 1
  real<lower=0.1, upper=100> beta_param;      // Beta shape 2
}

transformed parameters {
  // Convert AOI to radians and normalize
  vector[N] aoi_rad = aoi_deg * pi() / 180.0;
  vector[N] aoi_norm = 2 * (aoi_deg / 90.0) - 1.0;
  
  // Y0(AOI) = c0_base * cos(AOI) * exp(polynomial correction)
  // cos(AOI) enforces physical constraint: Y0 → 0 as AOI → 90°
  // Polynomial allows small deviations from pure cosine
  vector<lower=0.0001>[N] Y0 = 
    c0_base * fmax(cos(aoi_rad), 0.0001) .* exp(c1 * aoi_norm + c2 * aoi_norm .* aoi_norm);
  
  // Efficiency: generation / Y0, clipped to Beta support
  vector<lower=0.001, upper=0.999>[N] eta = 
    fmax(fmin(generation ./ Y0, 0.999), 0.001);
}

model {
  // Informative priors
  c0_base ~ lognormal(0, 0.5);
  c1 ~ normal(0, 0.3);
  c2 ~ normal(0, 0.3);
  alpha ~ exponential(0.5);
  beta_param ~ exponential(0.5);
  
  // Likelihood
  eta ~ beta(alpha, beta_param);
}

generated quantities {
  vector[N] eta_pred;
  for (n in 1:N) {
    eta_pred[n] = beta_rng(alpha, beta_param);
  }
}
