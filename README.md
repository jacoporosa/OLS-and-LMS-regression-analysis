# Regressions analysis 
This project is part of the final exam of the course of Intelligent Systems that I attended during my MSc in Mathematics at the University of Insubria, Italy. 

The objective of the project was to train, test and compare two regression analysis models. 

- I considered a dataset containing measurements of the physical characteristics, the genre, the age and the living site of 104 possums. After diving the dataset in a train set and a test set, I built an Ordinary Least Square (OLS) regression model and a Least Median of Squares (LMS) one that predict the head length of possums from their total body length.
- I investigated the existence of a linear correlation between the variables calculating the Pearson’s correlation coefficient, and I measured the improvement of using these linear regression models instead of constant ones with Pearson’s R^2 measure for the OLS model and the corresponding measure for the LMS.
- Before testing the models, I used the Cook's distance to check the existence of outliers in the dataset and applied a routine for removing them one by one.
- Then, using the test set, I measured the errors of the predictions using the Mean Square Error (MSE) and the Median of Absolute Error (MdAE).
- In the end, I applied a 8-fold cross validation for evaluating the models. 

The OLS model performed a bit better on both MSE and MdAE than LMS.

<p align="center">
  <img src="https://github.com/user-attachments/assets/28d2e055-eaf0-4dcf-b8b9-d82f87a80fe5" alt="Training_set" width="293" height="240" />
  <img src="https://github.com/user-attachments/assets/0b95e01a-29c3-4546-b47d-ada0b3c31f79" alt="comparison_after" width="293" height="240" />
</p>
