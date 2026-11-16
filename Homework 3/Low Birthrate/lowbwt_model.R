#Andrew Broek
#11/12/2026

#We want to find the effects of mother’s weight, smoking status, hypertension status
#and uterine irritability on the birthweight of babies

library(brms)

df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Homework 3/Low Birthrate/lowbwt.csv")

model<-brm(bwt~lwt+smoke+ht+ui, data=df)
summary(model)