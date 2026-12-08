#_CROSS_VALIDATION_FOR_OLS_AND_LMS______________________________________________

# Library for the Latex file
# install.packages('xtable')
library(xtable)

# Library for lms
library(MASS)

# Upload a dataset
possum <- read.csv(file="c:\\RData\\possum.txt",head=FALSE,sep=",")
colnames(possum) <- c("case","site","Pop","sex","age","hdlngth","skullw","totlngth",
                      "taill","footlgth","earconch","eye","chest","belly")
head(possum)

# Shuffle the dataset  
set.seed(17263)
possum_shuffle <- possum[sample(1:nrow(possum)),] 
head(possum_shuffle)

# Function for removal of outliers with Cook distance and threshold 1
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

#Since the dataset is small we choose threshold 1 not to remove too much data points.


#_K-FOLD_CROSS_VALIDATION_______________________________________________________

K <- 8 #number of folds
m <- length(possum[,1])/K #number of instances in each fold 

# Data frame to store MSE error
na <- array(NA, dim=K)
MSE <- data.frame(MSE_of_OLS = na,
                  MSE_of_LMS = na,
                  row.names = c(1:K))

# Data frame to store MdAE error
na <- array(NA, dim=K)
MdAE <- data.frame(MdAE_of_OLS = na,
                  MdAE_of_LMS = na,
                  row.names = c(1:K))


for(j in 1:K){
  
  train <- possum_shuffle[-c((m*(j-1)+1):(m*j)),]
  test <- possum_shuffle[c((m*(j-1)+1):(m*j)),]
  
  # Independent variable
  x <- train[,"totlngth"] #the total length is measured in cm
  x_test <- test[,"totlngth"]
  
  # Dependent variable
  y <- train[,"hdlngth"] #the head length is measured in mm
  y_test <- test[,"hdlngth"]
  
  # Removal of outliers
  non_outliers_cook1 <- remove_outliers_cook1(x,y)
  x <- non_outliers_cook1[[1]]
  y <- non_outliers_cook1[[2]]
  
  
  #_ORDINARY_LEAST_SQUARES_REGRESSION___________________________________________
  
  # Build the model
  model.ols <- lm(y~x)
  
  # Coefficients of the OLS regression line
  w.ols <- model.ols$coefficients[[2]] 
  b.ols <- model.ols$coefficients[[1]] 
  
  # Mean Square Error
  MSE[j,"MSE_of_OLS"] = sum((y_test - w.ols*x_test - b.ols)^2)/length(x_test)
  
  # Mean Absolute Error
  MdAE[j,"MdAE_of_OLS"] = median(abs(y_test - w.ols*x_test - b.ols)) 
  
  
  #_LEAST_MEDIAN_SQUARES_REGRESSION_____________________________________________
  
  # Build of the model 
  model.lms <- lmsreg(x, y)
  
  # Coefficients of the LMS regression line
  model.lms$coefficients
  w.lms <- model.lms$coefficients[[2]] 
  b.lms <- model.lms$coefficients[[1]] 
  
  # Mean Square Error
  MSE[j,"MSE_of_LMS"] = sum((y_test - w.lms*x_test - b.lms)^2)/length(x_test)
  
  # Median Absolute Error
  MdAE[j,"MdAE_of_LMS"] = median(abs(y_test - w.lms*x_test - b.lms)) 
}

View(MSE)
xtable(MSE)

View(MdAE)
xtable(MdAE)


# Means of cross validation errors
mean_cross_val_err <- data.frame(OLS = c(NA,NA), 
                                LMS = c(NA,NA),
                                row.names = c("Mean MSE","Mean MdAE")) 

mean_cross_val_err["Mean MSE","OLS"] <- mean(MSE[,"MSE_of_OLS"]) #6.796998

mean_cross_val_err["Mean MSE","LMS"] <- mean(MSE[,"MSE_of_LMS"]) #7.536539

mean_cross_val_err["Mean MdAE","OLS"] <- mean(MdAE[,"MdAE_of_OLS"]) #1.644923

mean_cross_val_err["Mean MdAE","LMS"] <- mean(MdAE[,"MdAE_of_LMS"]) #1.708962

View(mean_cross_val_err)
xtable(mean_cross_val_err)
