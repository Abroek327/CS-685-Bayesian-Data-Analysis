library(brms)
library(rstan)
options(buildtools.check = function(action) TRUE)
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/paint_thickness_500_cars.csv")
#df<-read.csv("paint_thickness_500_cars.csv")
#View(df)



#fit<-brm(paint_thickness_um~(1|batch_id/car_id), data=df, family=gaussian(),
#         prior=c(prior(normal(0,5), class="sd", group="batch_id"),
#                 prior(normal(0,0.5), class="sd", group="batch_id:car_id"),
#                 prior(normal(100,30), class="Intercept")),
#         sample_prior="yes", iter=6000, cores = 2)

#summary(fit)

#plot(fit)

stan_code<-stancode(fit)
stan_data<-standata(fit)

rfit<-stan(model_code = stan_code, data=stan_data, chains=4, iter=6000, warmup = 2000, seed=123)
print(rfit)
#make_standata(fit)