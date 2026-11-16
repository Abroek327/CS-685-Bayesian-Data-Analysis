library(rstan)


df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Homework 3/Heart Disease/wcgs.csv")

X<-model.matrix( ~age+bmi+smoking, df)

N=3154
Y=df$chd
K=4
Kc=3
prior_only=0


stan_data<-list(
  N=N,
  X=X,
  Y=Y,
  K=K,
  Kc=Kc,
  prior_only=prior_only
  
)



stan_code<-"

data {
  int<lower=1> N;  // total number of observations
  array[N] int Y;  // response variable
  int<lower=1> K;  // number of population-level effects
  matrix[N, K] X;  // population-level design matrix
  int<lower=1> Kc;  // number of population-level effects after centering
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
}
transformed parameters {
  // prior contributions to the log posterior
  real lprior = 0;
  lprior += student_t_lpdf(Intercept | 3, 0, 2.5);
}
model {
  // likelihood including constants
  if (!prior_only) {
    target += bernoulli_logit_glm_lpmf(Y | Xc, Intercept, b);
  }
  // priors including constants
  target += lprior;
}
generated quantities {
  // actual population-level intercept
  real b_Intercept = Intercept - dot_product(means_X, b);
}
"
fit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
print(fit)