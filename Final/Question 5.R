library(brms)
library(rstan)
options(buildtools.check = function(action) TRUE)
#df<-read.csv("gre_rasch_2000_students.csv")
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/gre_rasch_2000_students.csv")

library(tidyr)
library(dplyr)

df_long <- df %>%
  pivot_longer(
    cols = c(Q1,Q2,Q3,Q4,Q5,Q6,Q7),
    names_to = "performance",
    values_to = "response"
  )

#View(df_long)

fit<-brm(response~(1|student_id)+(1|performance), data=df_long, family=bernoulli(link="logit"),
         prior=prior(normal(0,2), class="Intercept"), sample_prior = "yes")

summary(fit)
plot(fit)

stan_code<-stancode(fit)
stan_data<-standata(fit)

rfit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
print(rfit)