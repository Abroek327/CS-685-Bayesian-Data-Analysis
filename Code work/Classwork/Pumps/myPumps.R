#My pumps test

library(brms)

df<-data.frame(
  Failure=c(5, 1, 5, 14, 3, 19, 1, 1, 4, 22),
  op_time=c(94.3, 15.7, 62.9, 126, 5.24,
            31.4, 1.05, 1.05, 2.1, 10.5),
  Pump=c(1,2,3,4,5,6,7,8,9,10)
)

# 1. Define alpha and beta in Stan's parameters block, and assign their priors
#hyperpriors <- 
  # Inject variables into parameters block
 # stanvar(scode = "real<lower=0> alpha;", block = "parameters") +
#  stanvar(scode = "real<lower=0> beta;", block = "parameters") +

  # Inject the prior distributions into the model block
 # stanvar(scode = "target += exponential_lpdf(alpha | 1);", block = "model") +
#  stanvar(scode = "target += gamma_lpdf(beta | 0.1, 1);", block = "model")

# 2. Assign theta's distribution using set_prior
# Assuming 'theta' maps to a structural parameter class in brms (e.g., shape)
#model_prior <- set_prior("gamma(alpha, beta)", class = "shape")

#prior<- c(set_prior(""))

model<-brm(Failure~(op_time|Pump), data=df)

