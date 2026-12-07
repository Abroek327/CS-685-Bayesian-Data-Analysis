library(brms)
#options(buildtools.check = function(action) TRUE)

#df<-read.csv("engine_failures_200_cars.csv")
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/engine_failures_200_cars.csv")
#df$fail_rate<-df$engine_failures/(df$miles_observed/1000)
#df$log_miles<-as.numeric(scale(log(df$miles_observed), scale = FALSE))
df$mod_miles<-df$miles_observed/10000

#View(df)


#fit3<-brm(engine_failures~(1+mod_miles|car_id), data=df, family=negbinomial(),
#          prior=c(prior(gamma(100,0.5), class="shape"),
#                  prior(exponential(1), class="sd"),
#                  prior(lkj(2), class="cor")),sample_prior = "yes", iter=8000, control = list(adapt_delta=0.9))

#summary(fit3)
#coef(fit3)
#plot(fit3)

#stancode(fit3)
standata(fit3)
#predict(fit3)
#summary(df$miles_observed)
#priors<-c(prior(gamma(100,0.5), class="shape"), 
#          prior(normal(10,100), class="Intercept"))

#fit<-brm(engine_failures~offset(log(miles_observed))+(1|car_id),data=df, family = negbinomial(),
#         prior = c(prior(gamma(100,0.5), class="shape"),
#                   prior(exponential(2), class="sd")),
#                   #prior(normal(0,5), class='b')),
#         sample_prior = "yes")#, control = list(max_treedepth = 15))

#fit2<-brm(engine_failures~log_miles+(1+log_miles|car_id),data=df, family = negbinomial(),
#         prior = c(prior(gamma(100,0.5), class="shape"),
#                   prior(exponential(2), class="sd"),
#                  prior(normal(0,5), class='b')), sample_prior = "yes")
#, control = list(max_treedepth = 15))




#summary(fit2)
#coef(fit2)


#priors: weakly uninformative gamma prior for the shape parameter of the negbin/gamma-poisson dist
#priors: Weakly uninformative exp. prior on the sd to prevent the variance from exploding everywhere since
#the sample size is not that large