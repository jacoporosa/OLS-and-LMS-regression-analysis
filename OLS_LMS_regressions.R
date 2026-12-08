#_COMPARISON_BETWEEN_OLS_AND_LMS________________________________________________ 

# Library for the Latex file
# install.packages('xtable')
library(xtable)

# Upload a dataset
possum <- read.csv(file="c:\\RData\\possum.txt",head=FALSE,sep=",")
colnames(possum) <- c("case","site","Pop","sex","age","hdlngth","skullw","totlngth",
                      "taill","footlgth","earconch","eye","chest","belly")
head(possum)

# Shuffle the dataset  
set.seed(17263)
possum_shuffle <- possum[sample(1:nrow(possum)),] 
head(possum_shuffle)

# Training Set: consider the first 91 instances of the dataset 
k <- 91 
train <- possum_shuffle[1:k,]

# Test set: the last 13 instances of the dataset
test <- possum_shuffle[(k+1):length(possum[,1]),]

# Independent variable
x <- train[,"totlngth"] #the total length is measured in cm
x_test <- test[,"totlngth"]

# Dependent variable
y <- train[,"hdlngth"] #the head length is measured in mm
y_test <- test[,"hdlngth"]

# Scatterplot
plot(x, y, 
     main = "Head length ~ total length", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]")


#_ORDINARY_LEAST_SQUARES_REGRESSION_____________________________________________

# Build the model
model.ols <- lm(y~x)

# Coefficients of the OLS regression line
model.ols$coefficients 
w.ols <- model.ols$coefficients[[2]] #0.5835177
b.ols <- model.ols$coefficients[[1]] #41.9010598

# Adding the regression line to the scatterplot
plot(x, y, 
     main = "Ordinary least squares regression", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]")

abline(model.ols, col="purple")

legend("topleft",
       legend = "ols",
       col = "purple",
       lty = 1,)

# Linear correlation
cor.test(x, y, alternative = "greater", method = "pearson") #0.6763259

# Intercept of the constant OLS regression line
mu <- mean(y) #92.44396

# Degree of improvement over constant OLS regression
summary(model.ols)
summary(model.ols)$r.squared #0.4574167
R.ols = 1 - sum((y-w.ols*x-b.ols)^2)/(sum((y-mu)^2)) #0.4574167

# Check the applicability of OLS
shapiro.test(model.ols$residuals) 


#_LEAST_MEDIAN_SQUARES_REGRESSION_______________________________________________

# Load package MASS
library(MASS)

# Build the model 
model.lms <- lmsreg(x, y)

# Coefficients of the LMS regression line
model.lms$coefficients
w.lms <- model.lms$coefficients[[2]] #0.3789474
b.lms <- model.lms$coefficients[[1]] #59.1868421

# Adding the regression line to the scatterplot
plot(x, y, 
     main = "Least median square regression", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]")

abline(model.lms, col="blue")

legend("topleft",
       legend = "lms",
       col = "blue",
       lty = 1,)

# Intercept of the constant LMS regression line
m <- lqs(y~y, method = "lms")$coefficients[1] #92.9

# Degree of improvement over constant LMS regression
R.lms = 1 - median(abs(y-w.lms*x-b.lms))/(median(abs(y-m))) #0.2756233
S.lms = 1 - median((y-w.lms*x-b.lms)^2)/(median((y-m)^2)) #0.4752784


#_COMPARISON_BETWEEN_OLS_AND_LMS________________________________________________

# Regression lines
plot(x, y, 
     main = "Regression lines comparison", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]")

abline(model.ols, col="purple")

abline(model.lms, col="blue")

legend("topleft",
       legend = c("ols","lms"),
       col = c("purple","blue"),
       lty = c(1,1))

# Predictions
na <- array(NA, dim = length(test[,1]))
pred <- data.frame(OLS = na,
                  LMS = na,
                  Actual_Values = y_test,
                  row.names = c(1:length(y_test)))

pred[,"OLS"] <- w.ols*x_test + b.ols #predictions of OLS 

pred[,"LMS"] <- w.lms*x_test + b.lms #predictions of LMS 


#_REMOVAL_OF_THE_OUTLIERS_______________________________________________________

# Threshold 4/l 
remove_outliers_cook4l <- function(x,y) {
  done = FALSE
  while ( !done ) {
    model <- lm(y ~ x)
    cooks_distances <- cooks.distance(model)
    max_cooks_distance <- max(cooks_distances)
    l <- length(y)
    if(max_cooks_distance < 4/l) { done <- TRUE; break; }
    remove_next <- which.max(cooks_distances)
    y <- y[-remove_next]
    x <- x[-remove_next]
  }
  return (list(x,y))
}
non_outliers_cook4l <- remove_outliers_cook4l(x, y)
length(non_outliers_cook4l[[1]]) #with threshold 4l we remove 9 data points

# Threshold 1
remove_outliers_cook1 <- function(x,y) {
  done <- FALSE
  while ( !done ) {
    model <- lm(y ~ x)
    cooks_distances <- cooks.distance(model)
    max_cooks_distance <- max(cooks_distances)
    if(max_cooks_distance < 1) { done <- TRUE; break; }
    remove_next <- which.max(cooks_distances)
    y <- y[-remove_next]
    x <- x[-remove_next]
  }
  return (list(x,y))
}
non_outliers_cook1 <- remove_outliers_cook1(x, y)
length(non_outliers_cook1[[1]]) #with threshold 1 we don't remove data points

#We choose the threshold 4/l because it actually changes the data set. 


#_VARIABLES_AFTER_THE_REMOVAL_OF_THE_OUTLIERS___________________________________

# Scatterplot of entire training set  
plot(x, y, 
     main = "Dataset with outliers", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]",
     col = "red")

# New independent variable
x.out <- non_outliers_cook4l[[1]]

# New dependent variable
y.out <- non_outliers_cook4l[[2]] 

#The test set does not change because the removal of outliers is applied only on
#the training set.

# Non outliers data points
points(x.out, y.out, col = "black")

# Legend
legend("topleft",
       legend = "outliers",
       fill = "red")


#_ORDINARY_LEAST_SQUARES_REGRESSION_AFTER_REMOVAL_OF_OUTLIERS___________________

# Build the model
model.ols.out <- lm(y.out~x.out)

# Coefficients of the new OLS regression line
model.ols.out$coefficients 
w.ols.out <- model.ols.out$coefficients[[2]] #0.6044222
b.ols.out <- model.ols.out$coefficients[[1]] #39.9076964

# Comparison between regression lines before and after removal of outliers
plot(x, y, 
     main = "Comparison between old and new ols regression lines", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]",
     col = "red")
points(x.out, y.out, col = "black")

abline(model.ols, col="purple") #with outliers

abline(model.ols.out, col="green") #without outliers

legend("topleft",
       legend = c("before removal","after removal"),
       col = c("purple","green"),
       lty = c(1,1))

# Linear correlation
cor.test(x.out, y.out, alternative = "greater", method = "pearson") #0.7644207

# Intercept of the constant OLS regression line
mu.out = mean(y.out) #92.1939

# Degree of improvement over constant OLS regression
summary(model.ols.out)
summary(model.ols.out)$r.squared #0.5843391
R.ols.out = 1 - sum((y.out-w.ols.out*x.out-b.ols.out)^2)/(sum((y.out-mu.out)^2)) #0.5843391

# Check the applicability of OLS
shapiro.test(model.ols.out$residuals) 


#_LEAST_MEDIAN_SQUARES_REGRESSION_AFTER_REMOVAL_OF_OUTLIERS_____________________

# Build the model 
model.lms.out <- lmsreg(x.out, y.out)

# Coefficients of the new LMS regression line
model.lms.out$coefficients
w.lms.out <- model.lms.out$coefficients[[2]] #0.4266667
b.lms.out <- model.lms.out$coefficients[[1]] #55.2366667

# Intercept of the constant LMS regression line
m.out <- lqs(y.out~y.out, method = "lms")$coefficients[1] #92.75

# Comparison between regression lines before and after removal of outliers
plot(x, y, 
     main = "Comparison between old and new lms regression lines", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]",
     col = "red")
points(x.out, y.out, col = "black")

abline(model.lms, col="blue") #before removal outliers

abline(model.lms.out, col="magenta") #after removal outliers

legend("topleft",
       legend = c("before removal","after removal"),
       col = c("blue","magenta"),
       lty = c(1,1))

# Degree of improvement over constant LMS regression
R.lms.out = 1 - median(abs(y.out-w.lms.out*x.out-b.lms.out))/(median(abs(y.out-m.out))) #0.3491228
S.lms.out = 1 - median((y.out-w.lms.out*x.out-b.lms.out)^2)/(median((y.out-m.out)^2)) #0.5781999


#_COMPARISON_BETWEEN_OLS_AND_LMS_AFTER_REMOVAL_OF_OUTLIERS______________________

# Regression lines
plot(x, y, 
     main = "Regression lines comparison after removal of outliers", 
     xlab = "Total length [cm]",
     ylab = "Head length [mm]",
     col = "red")
points(x.out, y.out, col = "black")

abline(model.ols.out, col="green")

abline(model.lms.out, col="magenta")

legend("topleft",
       legend = c("ols","lms"),
       col = c("green","magenta"),
       lty = c(1,1))

# Predictions
na <- array(NA, dim = length(test[,1]))
pred.out <- data.frame(OLS = na,
                   LMS = na,
                   Actual_Values = y_test,
                   row.names = c(1:length(y_test)))

pred.out[,"OLS"] <- w.ols*x_test + b.ols #predictions of OLS after removal of ouliers

pred.out[,"LMS"] <- w.lms*x_test + b.lms #predictions of LMS after removal of ouliers


#_MEAN_SQUARE_ERROR_BEFORE_AND_AFTER_REMOVAL_OF_OUTLIERS________________________

mse_outlier <- data.frame(before = c(NA,NA),
                          after = c(NA,NA),
                          row.names = c("OLS","LMS"))

# MSE of OLS before removal of outliers
mse_outlier["OLS","before"] <- sum((y_test - w.ols*x_test - b.ols)^2)/length(x_test) #4.775816

# MSE of LMS before removal of outliers
mse_outlier["LMS","before"]  <- sum((y_test - w.lms*x_test - b.lms)^2)/length(x_test) #5.251646

# MSE of OLS after removal of outliers
mse_outlier["OLS","after"]  <- sum((y_test - w.ols.out*x_test - b.ols.out)^2)/length(x_test) #4.538403

# MSE of LMS after removal of outliers
mse_outlier["LMS","after"] <- sum((y_test - w.lms.out*x_test - b.lms.out)^2)/length(x_test) #4.772791

xtable(mse_outlier)


#_MEAN_ABSOLUTE_ERROR_BEFORE_AND_AFTER_REMOVAL_OF_OUTLIERS______________________

mdae_outlier <- data.frame(before = c(NA,NA),
                          after = c(NA,NA),
                          row.names = c("OLS","LMS"))

# MdAE of OLS before removal of outliers
mdae_outlier["OLS","before"] <- median(abs(y_test - w.ols*x_test - b.ols)) #1.617657

# MdAE of LMS before removal of outliers
mdae_outlier["LMS","before"] <- median(abs(y_test - w.lms*x_test - b.lms)) #0.9868421

# MdAE of OLS after removal of outliers
mdae_outlier["OLS","after"] <- median(abs(y_test - w.ols.out*x_test - b.ols.out)) #1.505695

# MdAE of LMS after removal of outliers
mdae_outlier["LMS","after"] <- median(abs(y_test - w.lms.out*x_test - b.lms.out)) #1.116667

xtable(mdae_outlier)
