#SEMESTER PROJECT 
#GROUP 7


# RANDOM FORESTS ----------------------------------------------

#BITCOIN
install.packages("keras")
library(keras)

# Load the dataset
bitcoin <- read.csv("BitcoinUSD1.csv")
bitcoin$Close2 = scale(bitcoin$Close, TRUE,TRUE)
bitcoin$Close[1:20]
bitcoin$Close2[1:20]

str(bitcoin)

# Split the data into training and test sets
train_size <- floor(nrow(bitcoin) * 0.6)
train_bitcoin <- bitcoin[1:train_size, ]
test_bitcoin <- bitcoin[(train_size + 1):nrow(bitcoin), ]
head(bitcoin)
View(bitcoin)

# Train the model
library(randomForest)
set.seed(123)

model_bitcoin <- randomForest( Close ~ ., data = train_bitcoin, ntree = 400)

model_bitcoin

model_bitcoin1 <- randomForest( Close ~ Open + Volume + Market.Cap+ Returns, 
                                data = train_bitcoin, ntree = 400,
                                replace = FALSE, maxnode = 2)
model_bitcoin1

#Predict on the test set
predictions_bitcoin <- predict(model_bitcoin, newdata = test_bitcoin)

predictions_bitcoin1 <- predict(model_bitcoin1, newdata = test_bitcoin)

predictions_bitcoin[22]
bitcoin$Close[1827]
bitcoin_prices = predictions_bitcoin1 
predictions_bitcoin2 = c(bitcoin$Close[1827], bitcoin_prices)
predictions_bitcoin2 = predictions_bitcoin2[1:60]
length(predictions_bitcoin)
length(predictions_bitcoin2)

plot(bitcoin$Close, xlim = c(0,1900),type = "l")
lines(1827:1886,predictions_bitcoin2, col ="red")
predictions_bitcoin2[24]


MAPE <- mean(abs((test_bitcoin$Close - predictions_bitcoin) / test_bitcoin$Close) * 100)
MAPE

MAPE1 <- mean(abs((test_bitcoin$Close - predictions_bitcoin1) / test_bitcoin$Close) * 100)
MAPE1


#ETHEREUM 

ETH <- read.csv("ETH-USD1.csv")

# Split the data into training and test sets
train_size <- floor(nrow(ETH) * 0.6)
train_ETH <- ETH[1:train_size, ]
test_ETH <- ETH[(train_size + 1):nrow(ETH), ]
head(ETH)
View(ETH)

# Train the model
library(randomForest)
set.seed(123)
model_ETH <- randomForest( Close ~ ., data = train_ETH, ntree = 700)
model_ETH

model_ETH1 <- randomForest( Close ~ Open + Volume + Market.Cap+ Returns, 
                            data = train_ETH, ntree = 500,
                            replace = FALSE, maxnode = 10)
model_ETH1


# Predict on the test set
predictions_ETH <- predict(model_ETH, newdata = test_ETH)
predictions_ETH1 <- predict(model_ETH1, newdata = test_ETH)

prediction_prices = predictions_ETH[1:90]
prediction_prices[1:10]
ETH$Close[1827]
predictions_ETH2 = c(ETH$Close[1827], prediction_prices)

plot(ETH$Close, xlim = c(0,1900),type = "l")
lines(1827:1917,predictions_ETH2, col ="red")

prediction_prices[24]


MAPE_eth <- mean(abs((test_ETH$Close - predictions_ETH) / test_bitcoin$Close) * 100)
MAPE_eth

MAPE1_eth <- mean(abs((test_ETH$Close - predictions_ETH1) / test_bitcoin$Close) * 100)
MAPE1_eth



# GEOMETRIC BROWNIAN MOTION ----------------------------------------------

#BITCOIN

install.packages("LSMRealOptions")
library(LSMRealOptions)
btc = read.csv("BitcoinUSD1.csv")

S0 = btc$Close[1]
mu = mean(btc$Returns) 
sigma = sqrt(var(btc$Returns)) # Volatility
dt = 1/252 # Time step size


gbm = GBM_simulate(1, 1, mu*252, sigma*sqrt(252), S0,dt)
gbm
plot(gbm, type = "l")


#ETHEREUM

install.packages("LSMRealOptions")
library(LSMRealOptions)
eth = read.csv("ETH-USD1.csv")

S0 = eth$Close[1]
mu = mean(eth$Returns) 
sigma = sqrt(var(eth$Returns)) # Volatility
dt = 1/252 # Time step size


gbm2 = GBM_simulate(1, 1, mu*252, sigma*sqrt(252), S0,dt)
gbm2
plot(gbm2, type = "l")



#LINEAR REGRESSION - SENTIMENT SCORE ----------------------------------------------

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
