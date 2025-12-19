
## LINEAR MODELLING ---------

data <- read.csv("Changes.csv")
View(data)
attach(data)

cor(Prices,Scores)

#####
#Predict Scores(y) using Prices(x)
#H0: There is no significant relationship between the variables.
#H1: There is significant relationship between the variables.
model = lm(Scores~Prices, data = data)
model
summary(model)
predict = predict(model,as.data.frame(Scores))
predict = as.numeric(predict)
predict
par(mfrow = c(1,1))
plot(data$Scores, type = "l", xlim = c(0,20))
lines(11:21,predict, col = "red")

new_predict = c(data$Scores[11],predict)
par(mfrow = c(1,1))
plot(data$Scores, type = "l", xlim = c(0,20))
lines(11:22,new_predict, col = "red")
#The p-value is 3.619% which is less than 5%.
#Hence, we reject H0 at 5% level of significance.
#Conclusion:  There is significant relationship between the variables.

#####
#Predict Prices(y) using Scores(x)
#H0: There is no significant relationship between the variables.
#H1: There is significant relationship between the variables.
model1 = lm(Prices~Scores, data = data)
model1
summary(model1)
predict1 = predict(model1,as.data.frame(Scores))
predict1 = as.numeric(predict1)
predict1
par(mfrow = c(1,1))
plot(data$Prices, type = "l", xlim = c(0,20))
lines(11:21,predict1, col = "red")

new_predict = c(data$Prices[11],predict1)
par(mfrow = c(1,1))
plot(data$Prices, type = "l", xlim = c(0,20))
lines(11:22,new_predict, col = "red")
#The p-value is 3.619% which is less than 5%.
#Hence, we reject H0 at 5% level of significance.
#Conclusion: There is significant relationship between the variables.

