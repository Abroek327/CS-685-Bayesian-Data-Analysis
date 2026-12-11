library(brms)
library(rstan)
options(buildtools.check = function(action) TRUE)
#df<-read.csv("antibiotic_dose_response.csv")
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/antibiotic_dose_response.csv")
df$concentration_count<-log2(df$concentration_ug_ml/0.125)
#View(df)

fit<-brm(colony_count~concentration_count+(1|replicate_id),data=df,family=negbinomial(link="log"),
         prior=c(prior(normal(0,2.5), class="Intercept"),
                 prior(normal(0,1.5), class="b"),
                 prior(exponential(3), class="sd"),
                 prior(gamma(100,0.5), class="shape")),
         sample_prior = "yes")

summary(fit)
plot(fit)

stan_code<-stancode(fit)
stan_data<-standata(fit)

rfit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
print(rfit)