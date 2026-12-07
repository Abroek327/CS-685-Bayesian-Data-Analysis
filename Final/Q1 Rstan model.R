library(rstan)

df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/engine_failures_200_cars.csv")
df$mod_miles<-df$miles_observed/10000

N=200
Y<-df$engine_failures
K=1
Kc=0
X<-model.matrix(~1,data=df)

Z_1_2<-setNames(df$mod_miles, 1:N)
J_1<-df$car_id
N_1=200
M_1=2
NC_1=1
Prior_only=0

Z_1_1<-setNames(rep(1,N), 1:N)

stan_data<-list(
  N=N,
  Y=Y,
  K=K,
  Kc=Kc,
  X=X,
  Z_1_1=Z_1_1,
  Z_1_2=Z_1_2,
  J_1=J_1,
  N_1=N_1,
  M_1=M_1,
  NC_1=NC_1,
  prior_only=prior_only
)

stan_code<-"
functions {
  /* compute correlated group-level effects
  * Args:
    *   z: matrix of unscaled group-level effects
  *   SD: vector of standard deviation parameters
  *   L: cholesky factor correlation matrix
  * Returns:
    *   matrix of scaled group-level effects
  */
    matrix scale_r_cor(matrix z, vector SD, matrix L) {
      // r is stored in another dimension order than z
      return transpose(diag_pre_multiply(SD, L) * z);
    }
}
data {
  int<lower=1> N;  // total number of observations
  array[N] int Y;  // response variable
  // data for group-level effects of ID 1
  int<lower=1> N_1;  // number of grouping levels
  int<lower=1> M_1;  // number of coefficients per level
  array[N] int<lower=1> J_1;  // grouping indicator per observation
  // group-level predictor values
  vector[N] Z_1_1;
  vector[N] Z_1_2;
  int<lower=1> NC_1;  // number of group-level correlations
  int prior_only;  // should the likelihood be ignored?
}
transformed data {
}
parameters {
  real Intercept;  // temporary intercept for centered predictors
  real<lower=0> shape;  // shape parameter
  vector<lower=0>[M_1] sd_1;  // group-level standard deviations
  matrix[M_1, N_1] z_1;  // standardized group-level effects
  cholesky_factor_corr[M_1] L_1;  // cholesky factor of correlation matrix
}
transformed parameters {
  matrix[N_1, M_1] r_1;  // actual group-level effects
  // using vectors speeds up indexing in loops
  vector[N_1] r_1_1;
  vector[N_1] r_1_2;
  // prior contributions to the log posterior
  real lprior = 0;
  // compute actual group-level effects
  r_1 = scale_r_cor(z_1, sd_1, L_1);
  r_1_1 = r_1[, 1];
  r_1_2 = r_1[, 2];
  lprior += student_t_lpdf(Intercept | 3, 0, 2.5);
  lprior += gamma_lpdf(shape | 100, 0.5);
  lprior += exponential_lpdf(sd_1 | 1);
  lprior += lkj_corr_cholesky_lpdf(L_1 | 2);
}
model {
  // likelihood including constants
  if (!prior_only) {
    // initialize linear predictor term
    vector[N] mu = rep_vector(0.0, N);
    mu += Intercept;
    for (n in 1:N) {
      // add more terms to the linear predictor
      mu[n] += r_1_1[J_1[n]] * Z_1_1[n] + r_1_2[J_1[n]] * Z_1_2[n];
    }
    target += neg_binomial_2_log_lpmf(Y | mu, shape);
  }
  // priors including constants
  target += lprior;
  target += std_normal_lpdf(to_vector(z_1));
}
generated quantities {
  // actual population-level intercept
  real b_Intercept = Intercept;
  // compute group-level correlations
  corr_matrix[M_1] Cor_1 = multiply_lower_tri_self_transpose(L_1);
  vector<lower=-1,upper=1>[NC_1] cor_1;
  // additionally sample draws from priors
  real prior_Intercept = student_t_rng(3,0,2.5);
  real prior_shape = gamma_rng(100,0.5);
  real prior_sd_1 = exponential_rng(1);
  real prior_cor_1 = lkj_corr_rng(M_1,2)[1, 2];
  // extract upper diagonal of correlation matrix
  for (k in 1:M_1) {
    for (j in 1:(k - 1)) {
      cor_1[choose(k - 1, 2) + j] = Cor_1[j, k];
    }
  }
  // use rejection sampling for truncated priors
  while (prior_shape < 0) {
    prior_shape = gamma_rng(100,0.5);
  }
  while (prior_sd_1 < 0) {
    prior_sd_1 = exponential_rng(1);
  }
}
  
"

fit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=8000, warmup = 2000, seed=123)
print(fit)

