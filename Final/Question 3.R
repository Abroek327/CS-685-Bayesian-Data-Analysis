library(brms)
library(rstan)

df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/asthma_attacks_1000_children.csv")

#View(df)
library(dplyr)
library(brms)

# Assuming 'df' contains: attacks, baseline_attacks, week, treatment, child_id
df <- df %>%
  mutate(
    time_c = week - 1,
    treatment = factor(treatment),
    child_id = factor(child_id)
  )
#str(df)
#View(df)
#fit<-brm(asthma_attacks~+treatment+baseline_attacks_4wk+time_c+(1|child_id), data=df, family=negbinomial(link="log"),
#         prior=c(prior(gamma(0.01,0.01), class="shape"),
#                 prior(exponential(2), class="sd")), 
#         sample_prior = "yes", cores = 4
#         )

#summary(fit)
#plot(fit)


stan_code<-stancode(fit)

stan_data<-standata(fit)


#rfit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
#print(rfit)


