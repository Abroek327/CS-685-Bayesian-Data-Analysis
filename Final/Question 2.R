library(brms)
#options(buildtools.check = function(action) TRUE)
df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Final/paint_thickness_500_cars.csv")
#df<-read.csv("paint_thickness_500_cars.csv")
#View(df)


#uhh<-paint_thickness_um~(1|batch_id/car_id/location_id)
#get_prior(uhh, data=df,family=gaussian())

fit<-brm(paint_thickness_um~(1|batch_id/car_id/location_id), data=df, family=gaussian(),
         prior=c(prior(normal(0,5), class="sd", group="batch_id"),
                 #prior(normal(0,5), class="Intercept"),
                 prior(normal(0,0.5), class="sd", group="batch_id:car_id"),
                 #prior(normal(0,5), class="Intercept", group="batch_id:car_id"),
                 prior(exponential(10), class="sd", group="batch_id:car_id:location_id")),
         #prior(normal(0,5), class="Intercept", group="batch_id:car_id:location_id")), 
         sample_prior="yes", iter=8000)

summary(fit)

plot(fit)