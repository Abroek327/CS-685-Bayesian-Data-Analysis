library(rstan)
library(tidyr)
library(dplyr)
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Rats/rat test.csv")

df_long <- df %>%
  mutate(id = row_number()) %>%
  pivot_longer(
    cols = starts_with("day"),
    names_to = "day",
    names_prefix = "day",       # Strips the word "day" from "day8", "day15", etc.
    values_to = "measurement"
  ) %>%
  mutate(day = as.numeric(day)) # Converts "8", "15" into numbers for regression

#print(df_long)

dplyr::glimpse(df_long)
N=150
Y<-df_long$measurement
K=4
X<-model.matrix(~id+day+Gender, df_long)
Kc=3
N_1=2
M_1=1
NC_1=0
prior_only=0
J_1<-as.integer(df_long$Gender+1) #hey it worked after the +1 dont ask, probably should've nested an as.factor()
Z_1_1<-rep(1, nrow(df_long))

stan_data<-list(
  N=N,
  Y=Y,
  K=K,
  X=X,
  Kc=Kc,
  N_1=N_1,
  M_1=M_1,
  NC_1=NC_1,
  prior_only=prior_only,
  J_1=J_1,
  Z_1_1=Z_1_1
)
stan_code<-"

data {
  int<lower=1> N;  // total number of observations
  vector[N] Y;  // response variable
  int<lower=1> K;  // number of population-level effects
  matrix[N, K] X;  // population-level design matrix
  int<lower=1> Kc;  // number of population-level effects after centering
  // data for group-level effects of ID 1
  int<lower=1> N_1;  // number of grouping levels
  int<lower=1> M_1;  // number of coefficients per level
  array[N] int<lower=1> J_1;  // grouping indicator per observation
  // group-level predictor values
  vector[N] Z_1_1;
  int prior_only;  // should the likelihood be ignored?
}
transformed data {
  matrix[N, Kc] Xc;  // centered version of X without an intercept
  vector[Kc] means_X;  // column means of X before centering
  for (i in 2:K) {
    means_X[i - 1] = mean(X[, i]);
    Xc[, i - 1] = X[, i] - means_X[i - 1];
  }
}
parameters {
  vector[Kc] b;  // regression coefficients
  real Intercept;  // temporary intercept for centered predictors
  real<lower=0> sigma;  // dispersion parameter
  vector<lower=0>[M_1] sd_1;  // group-level standard deviations
  array[M_1] vector[N_1] z_1;  // standardized group-level effects
}
transformed parameters {
  vector[N_1] r_1_1;  // actual group-level effects
  // prior contributions to the log posterior
  real lprior = 0;
  r_1_1 = (sd_1[1] * (z_1[1]));
  lprior += student_t_lpdf(Intercept | 3, 246, 75.6);
  lprior += student_t_lpdf(sigma | 3, 0, 75.6)
    - 1 * student_t_lccdf(0 | 3, 0, 75.6);
  lprior += student_t_lpdf(sd_1 | 3, 0, 75.6)
    - 1 * student_t_lccdf(0 | 3, 0, 75.6);
}
model {
  // likelihood including constants
  if (!prior_only) {
    // initialize linear predictor term
    vector[N] mu = rep_vector(0.0, N);
    mu += Intercept;
    for (n in 1:N) {
      // add more terms to the linear predictor
      mu[n] += r_1_1[J_1[n]] * Z_1_1[n];
    }
    target += normal_id_glm_lpdf(Y | Xc, mu, b, sigma);
  }
  // priors including constants
  target += lprior;
  target += std_normal_lpdf(z_1[1]);
}
generated quantities {
  // actual population-level intercept
  real b_Intercept = Intercept - dot_product(means_X, b);
}


"

fit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
print(fit)