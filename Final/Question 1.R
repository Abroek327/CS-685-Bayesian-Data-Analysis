library(brms)
library(rstan)
#options(buildtools.check = function(action) TRUE)

#df<-read.csv("engine_failures_200_cars.csv")
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/engine_failures_200_cars.csv")
#df$fail_rate<-df$engine_failures/(df$miles_observed/1000)
#df$log_miles<-as.numeric(scale(log(df$miles_observed), scale = FALSE))
df$mod_miles<-df$miles_observed/10000

#View(df)


#fit<-brm(engine_failures~(1+mod_miles|car_id), data=df, family=negbinomial(),
#          prior=c(prior(gamma(100,0.5), class="shape"),
#                  prior(exponential(1), class="sd"),
#                  prior(lkj(2), class="cor")),sample_prior = "yes", iter=8000, control = list(adapt_delta=0.9))#

#summary(fit)
#coef(fit3)
#plot(fit)

stan_code<-stancode(fit)
stan_data<-standata(fit)

stan_code<-stancode(fit)

stan_data<-standata(fit)


rfit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=4000, warmup = 2000, seed=123)
print(rfit)


#priors: weakly uninformative gamma prior for the shape parameter of the negbin/gamma-poisson dist
#priors: Weakly uninformative exp. prior on the sd to prevent the variance from exploding everywhere since
#the sample size is not that large