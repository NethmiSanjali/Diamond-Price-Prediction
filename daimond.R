#--------------------------------------------------------------------------------
#IMPORT AND DATA SETUP
#--------------------------------------------------------------------------------
data<-read.csv(file = "Diamonds Prices2022.csv")
#--------------------------------------------------------------------------------
#CLEAN DATASET
#--------------------------------------------------------------------------------

data<-subset(data,select = -c(X)) # Remove unnecessary index column

data<-subset(data,!(x<=0|y<=0|z<=0))  # Removing rows with impossible dimensions

#Find & Remove duplicated rows
duplicates <- data[duplicated(data), ]
data<-data[!duplicated(data),]


#--------------------------------------------------------------------------------
#CREATE PLOTS TO GET INSIGHTS
#--------------------------------------------------------------------------------



#Identify & Remove Outliers 

data<-data[data$x<9, ]


data<-data[data$y<30, ]


data<-data[data$z<30 & data$z>2, ]

data<-data[data$depth<70 & data$depth>55, ]

data<-data[data$table<75 & data$table>45, ]

#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
# MODEL BUILDING
#---------------------------------------------------------------------------------------------

#Factor Coversion

data$cut<-as.factor(data$cut)
data$color<-as.factor(data$color)
data$clarity<-as.factor(data$clarity)

#Splitting the data into training and testing sets

library(caTools)
set.seed(1)
split<-sample.split(data$price,SplitRatio = 0.7) 
trainingset<-subset(data,split==TRUE)
testset<-subset(data,split==FALSE)


# Build initial linear regression model

lm.fit<-lm(formula = price~carat + depth + table+x+y+z+color+clarity+cut,data=trainingset)

# Check multicollinearity

library(car)
vif(lm.fit)

cor(data[, c("x", "y", "z")])

# Add volume as a new feature (product of x, y, z)
trainingset$volume <- trainingset$x * trainingset$y * trainingset$z
testset$volume <- testset$x * testset$y * testset$z
# Update model with volume
lm.fit<-lm(formula = price~carat + depth + table+volume+color+clarity+cut,data=trainingset)
# Check multicollinearity
vif(lm.fit)
cor(trainingset$carat, trainingset$volume)

# Final model without volume due to multicollinearity

lm.fit <- lm(formula = price ~ carat + depth + table+color+clarity+cut, data = trainingset)

vif(lm.fit)
summary(lm.fit)

#---------------------------------------------------------------------------------------------
#MODEL PREDICTIONS
#---------------------------------------------------------------------------------------------
# Predict on test set and calculate error
predicted<-predict(lm.fit,newdata = testset)
error<-testset$price - predicted



#---------------------------------------------------------------------------------------------
#MODEL DIAGNOSTICS & EVALUATION
#---------------------------------------------------------------------------------------------
# Residual plots to check for homoscedasticity
plot(lm.fit$fitted.values, lm.fit$residuals, col = "#2f5a84", 
     xlab = "Fitted Values", ylab = "Residuals", 
     main = "Residual Plot")
abline(h = 0, col = "red")
# Q-Q plot to check normality of residuals
qqnorm(residuals(lm.fit),col="#2f5a84")
qqline(lm.fit$residuals,col="red")

#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
#SQRT TRANSFORMATION OF PRICE (ALTERNATIVE MODEL)
#---------------------------------------------------------------------------------------------
# Transform prices to square root and build alternative model
testset$sqrt_price <- sqrt(testset$price)
trainingset$sqrt_price <- sqrt(trainingset$price)

# Build initial linear regression model
lm.fit <- lm(formula = sqrt_price ~ carat+cut + depth + table+color+clarity, data = trainingset)
summary(lm.fit)
# Build second model without depth and table since they are not significant

lm.fit <- lm(formula = sqrt_price ~ carat+cut +color+clarity, data = trainingset)

summary(lm.fit)


#---------------------------------------------------------------------------------------------
#MODEL PREDICTIONS
#---------------------------------------------------------------------------------------------
# Predict on test set and calculate error
predicted<-predict(lm.fit,newdata = testset)
error<-testset$sqrt_price - predicted
# Convert back to original prices and view
original_predicted_prices <- predicted^2


#---------------------------------------------------------------------------------------------
#MODEL DIAGNOSTICS & EVALUATION
#---------------------------------------------------------------------------------------------
# Residual plots to check for homoscedasticity
plot(lm.fit$fitted.values, lm.fit$residuals, col = "#2f5a84", 
     xlab = "Fitted Values", ylab = "Residuals", 
     main = "Residual Plot")
abline(h = 0, col = "red")
# Q-Q plot to check normality of residuals
qqnorm(residuals(lm.fit),col="#2f5a84")
qqline(lm.fit$residuals,col="red")



#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
#LOG TRANSFORMATION OF PRICE (ALTERNATIVE MODEL)
#---------------------------------------------------------------------------------------------
# Transform prices to log scale and build alternative model
testset$log_price<-log(testset$price)
trainingset$log_price<-log(trainingset$price)

# Build initial linear regression model
lm.fit <- lm(formula = log_price ~ carat+cut +depth+ table+color+clarity, data = trainingset)
summary(lm.fit)
# Build second model without depth since it is not significant
lm.fit <- lm(formula = log_price ~ carat+cut + table+color+clarity, data = trainingset)
summary(lm.fit)

#---------------------------------------------------------------------------------------------
#MODEL PREDICTIONS
#---------------------------------------------------------------------------------------------
# Predict on test set and calculate error
predicted<-predict(lm.fit,newdata = testset)
error<-testset$log_price - predicted


#---------------------------------------------------------------------------------------------
#MODEL DIAGNOSTICS & EVALUATION
#---------------------------------------------------------------------------------------------
# Residual plots to check for homoscedasticity
plot(lm.fit$fitted.values, lm.fit$residuals, col = "#2f5a84", 
     xlab = "Fitted Values", ylab = "Residuals", 
     main = "Residual Plot")
abline(h = 0, col = "red")
# Q-Q plot to check normality of residuals
qqnorm(residuals(lm.fit),col="#2f5a84")
qqline(lm.fit$residuals,col="red")


#---------------------------------------------------------------------------------------------
#---------------------------------------------------------------------------------------------
#LOG TRANSFORMATION OF PRICE WITH POLYNOMIAL TERM (ALTERNATIVE MODEL)
#---------------------------------------------------------------------------------------------

# Build initial linear regression model with polynomial term for carat

lm.fit <- lm(formula = log_price ~ poly(carat, 3) + cut + color +table + clarity+depth, data = trainingset)

summary(lm.fit)

#---------------------------------------------------------------------------------------------
#MODEL PREDICTIONS
#---------------------------------------------------------------------------------------------
# Predict on test set and calculate error
predicted <- predict(lm.fit, newdata = testset)
error <- testset$log_price - predicted



#---------------------------------------------------------------------------------------------
#MODEL DIAGNOSTICS & EVALUATION
#---------------------------------------------------------------------------------------------
# Residual plots to check for homoscedasticity
plot(lm.fit$fitted.values, lm.fit$residuals, col = "#2f5a84", 
     xlab = "Fitted Values", ylab = "Residuals", 
     main = "Residual Plot")
abline(h = 0, col = "red")
# Q-Q plot to check normality of residuals
qqnorm(residuals(lm.fit),col="#2f5a84")
qqline(lm.fit$residuals,col="red")

# Calculate Mean Squared Error (MSE), Root Mean Squared Error (RMSE) & R-squared
MSE <- mean(error^2)
RMSE <- sqrt(MSE)
ss_total <- sum((testset$log_price - mean(testset$log_price))^2)
ss_residual <- sum(error^2)
R_squared <- 1 - (ss_residual / ss_total)

# Print the model performance metrics
print(paste("MSE:", MSE))
print(paste("RMSE:", RMSE))
print(paste("R-squared:", R_squared))

# Convert back to original prices and view predicted values
testset$predicted_price <- exp(predicted)
View(testset)
dd <- subset(testset, select = c(price, predicted_price))
View(dd)
#correlation of actual vs predicted values
cor(testset$price,testset$predicted_price)
# Plot actual vs predicted values
plot(testset$price,testset$predicted_price,
     main = "Actual vs Predicted Prices",
     xlab = "Actual Prices",
     ylab = "Predicted Prices",
     col = "#2f5a84", 
     pch = 19,  
     cex = 0.8)
# Add a reference line where predicted = actual
abline(0, 1, col = "red", lwd = 2)  # Line y = x

#--------------------------------------------------------------------------------
# FINAL EVALUATION OF MODELS
#--------------------------------------------------------------------------------
# The log-transformed model with a polynomial term performed best, exhibiting the lowest MSE and RMSE, alongside the highest R-squared value.
# The inclusion of the polynomial term not only improved the model's fit but also helped normalize the residuals,
# stabilizing variance and enhancing the model's predictive power. This makes it the best choice among the models evaluated.


