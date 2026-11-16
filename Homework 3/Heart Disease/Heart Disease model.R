#Andrew Broek 11/15/26
#Find impact of age, bmi, and smoking on disease odds

library(brms)

df<-read.csv("C:/Users/Andrew/OneDrive/Documents/School/Chapman/CS 685/Homework 3/Heart Disease/wcgs.csv")



model<-brm(chd~age+bmi+smoking, data=df, family=bernoulli(link="logit"))

summary(model)