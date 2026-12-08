###############################################
##             STATISTICS                    ##
###############################################

###############################################
#                LABORATORY 4                 #
###############################################

# Topics:
# - Linear regression
# - Multiple linear regression


##############################
###  LINEAR REGRESSION     ###
##############################

setwd("C:/Users/giuli/Desktop/Statistics 2025/Lab 4")

##############
# EXERCISE 1 #
##############

data = read.table(file='AppendiceA.txt', header = T)
dim(data)
str(data)

x11()
pairs(data[,2:4],col = ifelse( data$Sex == 'F', 'pink', 'royalblue'))


# We want to see if there is a linear relationship between Weight
# (variable data$Weight, which we will call Y) and the Cholesterol
# (variable data$Cholesterol, which we will call X).



# let's graphically analyze the relationship between the two 
x11()
plot( data$Cholesterol, data$Weight, pch = 16, xlab = 'Cholesterol', ylab = 'Weight' )
x11()
plot( data$Cholesterol, data$Weight, pch = 16, xlab = 'Cholesterol', ylab = 'Weight',
      col = ifelse( data$Sex == 'F', 'pink', 'royalblue' ) )
legend( 'bottomright', fill = c( 'pink', 'royalblue' ), legend = c( 'Females', 'males' ) )

# We only want to study males, so we isolate them
# and build a new data.frame
males = data[ which(data$Sex == 'M' ), ]

# review the graph, considering only males
x11()
plot( males$Cholesterol, males$Weight, pch = 16, xlab = 'Cholesterol', ylab = 'Weight',
      col = 'royalblue')


#Regression is a method of estimating the numerical relationship between variables
#We are interested in how well one variable can be used to predict another

#We have 2 kinds of variables: 
#the outcome variable which we are trying to predict: dependent variable
#the predictor or explanatory variable (they could be more than one): independent variable(s)

# Linear Model:
# assumptions -> linear relationship btw Y and X;
#             -> Normality and randomness of the errors ~ N(0, sigma^2)
# parameters to estimate -> coefficients (beta), variability of the errors (sigma)

attach(males)

#We use the command lm that is for linear model
regression = lm ( Weight ~ Cholesterol) 

# Now let's draw the line on the scatterplot
x11()
plot( Cholesterol, Weight, ylab = "Weight", xlab = "Cholesterol", pch = 19 )
abline( regression, col = "red", lwd = 2 )

# In R, through the summary () command, you get a lot of information on the built model

summary( regression )

# Specifically, the first column of the "Coefficients" table tells us the
# values of the estimated coefficients of the line; 
# Then we have the standard error of the estimate, the test statistics and the last column tells us
# if the corresponding coefficient must be included in the
# regression (i.e. if the variable that we are using is significant in describing/predicting
# the outcome). 
# H0: coeff = 0 vs H1 coeff different from 0 -> if the value of Pr (> | t |) is small (<0.05)
# then the coefficient must be considered non-zero, otherwise
# can be considered equal to 0 and therefore must be excluded from the model.

# COMMENTS: R ^ 2 tells us the percentage of variability of the data that 
# our model can explain.
# Here, R ^ 2 is telling us that our model explains
# just under half the variability of our data (39%).


## ASSUMPTIONS ABOUT THE ERROR
# We assume that the errors are random variables i.i.d. as a
# Gaussian with mean 0 and variance sigma ^ 2. 
# The variance is constant and does not depend
# on observations (it is the same for all observations: this is called the 
#"homoskedasticity property").

# When doing a regression, therefore, you need first to check that
# the residuals are actually distributed like a normal.
# To do this you can use two graphs and a test:
# 1) view the residual histogram to get an idea of the shape
# of the residual distribution, which we expect to be symmetric
# 2) visualization of the QQ plot, which is a graph that represents
# the relationship between empirical residual quantiles and theoretical 
# quantiles of a Gaussian random variable (-> If the points are arranged 
# along a straight line, this indicates normality of the residuals).
# 3) Shapiro-wilk test (H0: residuals distributed as a normal)

names(regression)

res = regression$residuals
res

shapiro.test(res)

x11()
par(mfrow=c(2,2))
plot(regression)

# STANDARDIZATION OF RESIDUALS
# This procedure allows you to analyze the behavior of residuals.
# Standardized residuals are obtained by dividing
# the residuals of the model by their estimated standard deviation,
# which in the summary is called Residual standard error. 
# Calculating standardized residuals is convenient as
# allows comparison with the normal standard N (0,1).
# In other words, how much data is left out of range (which should contain 95%)
# is evaluated

# COMMENTS: no particular asymmetries are seen from the histogram and
# the points in the QQ plot appear to be arranged along a straight line (with small
# deviations at the extremes), but the Shapiro Wilk test confirms that the residuals can be considered normal.
# Furthermore, from the residuals graph, we see a random cloud centered at 0 and
# the variance appears to be constant, therefore residuals can be considered homoskedastic.


# CONFIDENCE INTERVALS

# We can compute the confidence intervals for the betas 
confint(regression, level=0.95)


### Prediction of the mean of Weight for a new value of Cholesterol

# Now we want to exploit the model for the estimation of the mean Weight in correspondence 
# of unseen values of Cholesterol

c0 = data.frame(Cholesterol=171)
# Point estimate
w.pred=predict(regression,c0,se.fit=TRUE)
w.pred$fit
w.pred$se.fit

# fit = estimate of Weight for the new values of Cholesterol
# se.fit = standard error for each predicted value
#          se.fit=sigma2_hat*sqrt(1+1/n+(x.new-mean.x)^2/Sxx)
# df = residual degrees of freedom
# residual.scale = SS_E of the linear model used for the prediction

# Confidence intervals for Weight in the new values of Cholesterol 
w.conf.int=predict(regression,c0,interval='confidence')
w.conf.int


# Plot estimates of Weight, confidence intervals
x11()
plot(Cholesterol,Weight,main='Scatterplot of Weight vs Cholesterol',lwd=2,
     xlab='Cholesterol', ylab='Weight')
coef=regression$coef
chol=seq(min(Cholesterol),max(Cholesterol),length=100)
lines(chol,coef[1]+coef[2]*chol,lwd=1,col='red')
points(c0,w.pred$fit,col='green',lwd=2,cex=1)
lines(c(c0, c0, c0),w.conf.int,lwd=2,col='blue')


# We now build the confidence intervals for many values cholesterol,
# creating confidence bands
n=1000

chol.new=data.frame(Cholesterol=seq(160,230,len=n))

w.pred=predict(result,chol.new,se.fit=TRUE)
w.pred

# Confidence interval for the mean of Weight in the new values of Cholesterol 
w.conf.int=predict(regression,chol.new,interval='confidence')
w.conf.int


# Plot estimates of Weight, confidence intervals
x11()
matplot(chol.new$Cholesterol,w.conf.int,
        col=c('black','red','red'), type='l', lwd=2, lty=1,
        xlab='chol.new', ylab='Predicted Weight', main='Predicted Weight, with CI')
abline(coef[1],coef[2],lwd=2)
legend(700, 31000, legend=c('Predicted Weight','CI'),
       col=c('black','red','red'), lwd=2, cex=0.85)
points(Cholesterol,Weight,lwd=2,col='forestgreen') # Data 

# PREDICTION INTERVALS

# Prediction interval for the mean of Weight in the new values of Cholesterol 
w.pred.int=predict(regression,chol.new,interval='prediction')
w.pred.int


# Plot estimates of Weight, confidence intervals
x11()
matplot(chol.new$Cholesterol,w.pred.int,
        col=c('black','red','red'), type='l', lwd=2, lty=1,
        xlab='chol.new', ylab='Predicted Weight', main='Predicted Weight, with PI')
abline(coef[1],coef[2],lwd=2)
legend(700, 31000, legend=c('Predicted Weight','PI'),
       col=c('black','red','red'), lwd=2, cex=0.85)
points(Cholesterol,Weight,lwd=2,col='forestgreen') #Data

##############
# EXERCISE 2 #
##############

# MULTIPLE LINEAR MODEL

# Now we want to see what happens if we add the Pressure variable to the previous 
# linear model:

# assumptions -> Weight = beta_0 + beta_C*Cholesterol + beta_P*Pressure
#             -> Normality and randomness of the errors ~ N(0, sigma^2)
# parameters to estimate -> coefficients (beta_0, beta_C, beta_P), variability of the errors (sigma)

x11()
pairs(males[,2:4],pch = 16,col="royalblue")

#We use the command lm that is for linear model
regression = lm ( Weight ~ Cholesterol + Pressure) 

library(rgl)
open3d()
plot3d(regression)


# In R, through the summary () command, you get a lot of information on the built model

summary( regression )

# All the coefficients are significantly non-zero and the R-squared is higher than the model
# without the Pressure variable. Let's check the residuals assumptions:

par(mfrow=c(2,2))
plot(regression)

# We can observe that homoskedasticity and normality are realistic assumptions

shapiro.test(regression$residuals) #normality accepted

##############
# EXERCISE 3 #
##############

# Analysis of the data 'anscombe' present in the package 'datasets' of R. 
# 'anscombe' contains 4 x-y dataset which have the same mean, variance, correlation, 
#            and regression line, yet are quite different. 

# Study the relation between x_i and y_i. 

library(datasets)
data(anscombe)
anscombe

# Sample size
n=dim(anscombe)[1]
n

# Compute means, variances, correlations
sample.means=apply(anscombe,2,mean)
sample.means
sample.var=apply(anscombe,2,var)
sample.var
cor=cor(anscombe[,1:4],anscombe[,5:8])
cor

attach(anscombe)

### CASE 1 : predictor = x1, response = y1
X=x1
Y=y1

# Scatterplot of Y vs X

x11()
par(mfrow=c(2,2))
plot(X,Y,main='Scatterplot of Y vs X, case 1', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[1]), ylab=expression(y[1]))

# Linear regression
result1=lm(Y ~ X)
summary(result1)


# Add regression line to the plot
coef1=result1$coef
abline(coef1[1],coef1[2],col='red',lwd=2)

#or
abline(result1, col = "red", lwd = 2 )

# Data seem well represented by the regression line


### CASE 2 : predictor = x2, response = y2
X=x2
Y=y2

# Scatterplot of Y vs X

plot(X,Y,main='Scatterplot of Y vs X, case 2', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[2]), ylab=expression(y[2]))

# Linear regression
result2=lm(Y ~ X)
summary(result2)

# Add regression line to the plot
coef2=result2$coef
abline(coef2[1],coef2[2],col='red',lwd=2)

# Data don't seem well represented by the regression line... 
# They seem to have a quadratic trend (parabola)


### CASE 3 : predictor = x3, response = y3
X=x3
Y=y3

# Scatterplot of Y vs X

plot(X,Y,main='Scatterplot of Y vs X, case 3', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[3]), ylab=expression(y[3]))

# Linear regression
result3=lm(Y ~ X)
summary(result3)

# Add regression line to the plot
coef3=result3$coef
abline(coef3[1],coef3[2],col='red',lwd=2)

# It seems that the data lie on a straight line, 
# but there is an outlier (leverage point)


### CASE 4 : predictor = x4, response = y4
X=x4
Y=y4

# Scatterplot of Y vs X
plot(X,Y,main='Scatterplot of Y vs X, case 4', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[4]), ylab=expression(y[4]))

# Linear regression
result4=lm(Y ~ X)
summary(result4)

# Add regression line to the plot
coef4=result4$coef
abline(coef4[1],coef4[2],col='red',lwd=2)

# All the data are concentrated on the same X, 
# except for one single observation with a different X 
# (leverage point)


### How can I realize that there are problems in the regressions 2, 3 and 4?
### Use diagnostic plots!

# Get residuals
res1=result1$residuals
res2=result2$residuals
res3=result3$residuals
res4=result4$residuals

# Plot of residuals vs X, in the 4 cases
x11()
par(mfrow=c(2,2))
plot(x1,res1,main='Residuals vs X, case 1',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(x2,res2,main='Residuals vs X, case 2',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(x3,res3,main='Residuals vs X, case 3',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(x4,res4,main='Residuals vs X, case 4',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Get fitted Y
Y_hat1=result1$fitted.values
Y_hat2=result2$fitted.values
Y_hat3=result3$fitted.values
Y_hat4=result4$fitted.values

# Plot of residuals vs fitted Y, in the 4 cases
x11()
par(mfrow=c(2,2))
plot(Y_hat1,res1,main='Residuals vs fitted Y, case 1',lwd=2,
     xlab='Fitted Y',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(Y_hat2,res2,main='Residuals vs fitted Y, case 2',lwd=2,
     xlab='Fitted Y',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(Y_hat3,res3,main='Residuals vs fitted Y, case 3',lwd=2,
     xlab='Fitted Y',ylab='Residuals')
abline(h=0,lwd=2,col='red')
plot(Y_hat4,res4,main='Residuals vs fitted Y, case 4',lwd=2,
     xlab='Fitted Y',ylab='Residuals')
abline(h=0,lwd=2,col='red')

### What can I do to improve the fitting?

### CASE 2 : predictor = x2, response = y2
### Add a quadratic term!
X=x2
Y=y2

# Scatterplot of Y vs X
x11()
plot(X,Y,main='Scatterplot of Y vs X, case 2', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[2]), ylab=expression(y[2]))

# Multiple linear regression, with a quadratic term
result2bis=lm(Y ~ X+I(X^2))
summary(result2bis)

# All regressor are significant
# R2 is 1 (artificial example!)

# Add the regression polynomial
coef2bis=result2bis$coef
ascissa=seq(min(X),max(X),length=100)
lines(ascissa,coef2bis[1]+coef2bis[2]*ascissa+coef2bis[3]*ascissa^2,col='red',lwd=2)

# Perfect fit (it's not our aim-> it's just an example!)

### CASE 3 : predictor = x3, response = y3
### If the outlier is a measurment error, I can delete it from the dataset
X=x3
Y=y3

# Scatterplot of Y vs X
x11()
plot(X,Y,main='Scatterplot of Y vs X, case 3', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[3]), ylab=expression(y[3]))

# Delete the outlier from the dataset
X=x3[y3<10]
Y=y3[y3<10]

# Scatterplot of Y vs X, without outlier
x11()
plot(X,Y,main='Scatterplot of Y vs X, case 3', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[3]), ylab=expression(y[3]))

# Linear regression
result3bis=lm(Y ~ X)
summary(result3bis)

# Add regression line to the plot
coef3=result3bis$coef
abline(coef3[1],coef3[2],col='red',lwd=2)

# Perfect fit (R2 is equal to 1)


### CASE 4 : predictor = x4, response = y4
### Delete the outlier?
X=x4
Y=y4

# Scatterplot of Y vs X
x11()
plot(X,Y,main='Scatterplot of Y vs X, case 4', lwd=2,xlim=c(4,19),ylim=c(3,13),
     xlab=expression(x[4]), ylab=expression(y[4]))

# Apart from the outlier, we have only one value for X, so it doesn't make sense 
# to fit a regression

detach(anscombe)

rm(list=ls())
graphics.off()

##############
# EXERCISE 4 #
##############

# The file 'cement.txt' contains the following data, 
# about 13 different cement mixtures. 
# Predictors:
# Aluminum: percentage of Ca_3Al_2O_6
# Silicate: percentage of C_2S
# Aluminum_ferrite: percentage of 4CaO Al_2O_3 Fe_2O_3
# Silicate_bic: percentage of C_3S
# Response:
# Hardness_cement: hardness of cement produced mixing the four components

# Study, using a multiple linear regression model, how the variable 
# 'Hardness_cement' depends on the 4 predictors. 


# Import data in R
data=read.table('cement.txt',header=TRUE)
data

dim(data)

# Sample size
n=dim(data)[1]

attach(data)

# Scatterplot of Y vs X
# Now we need a plot for each covariate!
x11()
par(mfrow=c(2,2))
plot(Aluminum, Hardness_cement, main='Scatterplot of Hardness vs Aluminum', lwd=2, xlab='Aluminum', ylab='Hardness_cement')
plot(Silicate, Hardness_cement, main='Scatterplot of Hardness vs Silicate', lwd=2, xlab='Silicato', ylab='Hardness_cement')
plot(Aluminum_ferrite, Hardness_cement, main='Scatterplot of Hardness vs Aluminum_ferrite', lwd=2, xlab='Aluminum_ferrite', ylab='Hardness_cement')
plot(Silicate_bic, Hardness_cement, main='Scatterplot of Hardness vs Silicate_bic', lwd=2, xlab='Silicate_bic', ylab='Hardness_cement')
# - Positive correlation between variables in the first two plots
# - Negative correlation in the last two


### Multiple linear regression: Y=beta_0+beta_1*X_1+beta_2*X_2+beta_3*X_3+beta_4*X_4+epsilon
###                             epsilon: random error with mean 0 and variance sigma^2

result=lm(Hardness_cement ~ Aluminum + Silicate + Aluminum_ferrite + Silicate_bic)
summary(result)

# Comments:
# 1) the estimated betas express the variation of the mean response when the 
#    corresponding regressor is increased by one unity
# 2) in the column Pr(>|t|), the p-value of the test H0: beta_i=0 vs H1: beta_i != 0
#    is reported. The test is based on T-statistics, whose observed value 
#    is in the column t value. Normality is assumed for this test. If one of the 
#    p-values is large, the corresponding regressor could be not significant in 
#    predicting the response
# 3) the p-value at the bottom is the one for the test: H0: beta_1 = ... = beta_p = 0 
#    vs H1: at least one beta different from 0. If the p-value is small, there is evidence
#    that at least one predictor is correlated with the output
# 4) R-squared is an indicator of the goodness-of-fit for the model. If it is close to 1,
#    the variability explained by the model is close to the total variability of the 
#    response (good model). Conversely, if it is close to 0, the model does not capture
#    the variability of the response.
# 5) R-squared adjusted is a modified version of the Rsquared, in which the number of 
#    regressors is taken into account. It is a more appropriate indicator than the 
#    Rsquared in the case of multiple regression.
#    Rsquared adjusted = 1 - SSE/SST * (n-1)/(n-p-1), where p is the number of regressors

# - Not all covariates seem significantly different from zero
# - The p-value of the whole model is low, hence at least one covariate is significant
# - High R2 and adjusted R2

# Try to fit a simpler model
# Backward selection: we eliminate the covariates one by one
#                     (starting from the covariate with high p-value)

# Eliminate Silicate
result1=lm(Hardness_cement ~  Aluminum + Aluminum_ferrite + Silicate_bic)
summary(result1)

# - R2 and adjusted R2 still high
# - Adjusted R2 higher the previous model
# - Aluminum_ferrite p-value not very low

# Eliminate X3 (Aluminum_ferrite)
result2=lm(Hardness_cement ~  Aluminum + Silicate_bic)
summary(result2)

# - R2 and adjusted R2 still high
# - Adjusted R2 is a bit lower than the previous model, but still very high
# - All covariates are significantly different from zero

# NOTE: looking at t-test results we can remove only a single predictor at a time!

#In order to compare two nested models we can use the Likelihood Ratio Test
#H_0: model1 = model2 -> we have a non-significant difference in the information
#contained in the 2 models that I am comparing

anova(result, result2)

#high p_value -> I can't reject H_0 -> we removed only var that are not usefull,
#so in order to maintain the simplest model we choose model 2 

# Diagnostic plots

# Extract residuals and fitted Y
res=result2$residuals
Y_hat=result2$fitted.values

# Residuals vs Aluminum
x11()
plot(Aluminum,res,main='Residuals vs Aluminum',lwd=2,
     xlab='Aluminum',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Residuals vs Silicate_bic
x11()
plot(Silicate_bic,res,main='Residuals vs Silicate_bic',lwd=2,
     xlab='Silicate_bic',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Residuals vs fitted Y (Hardness_cement)
x11()
plot(Y_hat,res,main='Residuals vs fitted Y', lwd=2,
     xlab='Fitted Y', ylab='Residuals')
abline(h=0, lwd=2,col='red')

# - The residuals are homoscedastic (same variance)
# - No trends 

# Q-Q plot of residuals
x11()
qqnorm(res,main='QQ-plot of residuals')
qqline(res,lwd=2,col='red')

# Shapiro-Wilk test for normality
shapiro.test(res)

# We cannot reject the gaussianity of the residuals


# We can try to add the interactions between the two variables
result3=lm(Hardness_cement ~ Aluminum + Silicate_bic + Aluminum:Silicate_bic) 
summary(result3)

# The interaction is not significant 

# We choose the model Y=beta_0+beta_1*X1+beta_4*X4+epsilon
# i.e.              Hardness_cement = beta_0+beta_1*Aluminum+beta_4*Silicate_bic+epsilon





################
# EXERCISE 5  #
################

### Dataset of brain and body weights for 62 animals
data <- read.table('brain_weight.txt', header=T)

head(data)
dim(data)
dimnames(data)

attach(data)

X <- body
Y <- brain

detach(data)


X11()
plot(X, Y, main='Scatterplot brain weight vs body weight', lwd=2,
     xlab='Body weight', ylab='Brain weight',col='white',xlim=c(-1000,8000))
text(X, Y,dimnames(data)[[1]],cex=1)


result <- lm(Y ~ X)
coef <- result$coef

X11()
plot(X, Y, main='Scatterplot brain weight vs body weight', lwd=2,
     xlab='Body weight', ylab='Brain weight')
abline(coef[1],coef[2], lwd=2,col='red')

summary(result)

# diagnostics of the residuals
x11()
par (mfrow=c(2,2))
plot(result)

shapiro.test(residuals(result))

# There seems to be outliers. Should we exclude the outliers?
x11()
plot(X[which(Y<3000)], Y[which(Y<3000)], main='Scatterplot brain weight vs body weight', lwd=2,
     xlab='Body weight', ylab='Brain weight',col='white',xlim=c(-100,600))
text(X[which(Y<3000)], Y[which(Y<3000)],dimnames(data)[[1]],cex=1)

# Let's try a logarithmic transformation of the data
log.X <- log(X)
log.Y <- log(Y)

x11()
plot(log.X, log.Y, main='Scatterplot ln(Brain weight) vs ln(Body weight)', lwd=2,
     xlab='ln(Body weight)', ylab='ln(Brain weight)')

result.log <- lm(log.Y ~ log.X)
summary(result.log)

x11()
plot(log.X, log.Y, main='Scatterplot ln(Brain weight) vs ln(Body weight)', lwd=2,
     xlab='ln(Body weight)', ylab='ln(Brain weight)')
coef.log= result.log$coef
abline(coef.log[1],coef.log[2], lwd=2,col='red')

# diagnostics of the residuals
x11()
par (mfrow=c(2,2))
plot(result.log)

shapiro.test(residuals(result.log))

# confidence intervals and prediction intervals
X11()
plot(log.X, log.Y, main='Scatterplot ln(Brain weight) vs ln(Body weight)', lwd=2,
     xlab='ln(Body weight)', ylab='ln(Brain weight)')

X.new.log <- data.frame(log.X = seq(min(log.X), max(log.X), len=100))

IC.log <-predict(result.log ,X.new.log,interval="confidence",level=0.95)
matplot(X.new.log,IC.log,add=T,type='l',col=c('black','blue','blue'),lwd=2,lty=2)

IP.log <-predict(result.log ,X.new.log,interval="prediction",level=0.95)
matplot(X.new.log,IP.log,add=T,type='l',col=c('black','green','green'),lwd=2,lty=2)

legend('topleft', legend=c('regression line','confidence intervals','prediction intervals'),
       col=c('black','blue','green'), lwd=2, cex=0.85)


# plot on the original data
x11()
plot(X, Y, main='Scatterplot Brain weight vs Body weight', lwd=2,
     xlab='Body weight', ylab='Brain weight')
IC <- exp(IC.log)
IP <- exp(IP.log)
X.new <- exp(X.new.log)
matplot(X.new,IC,add=T,type='l',col=c('black','blue','blue'),lwd=2,lty=2)
matplot(X.new,IP,add=T,type='l',col=c('black','green','green'),lwd=2,lty=2)

graphics.off()

################
# EXERCISE 6  #
################

# Analysis of the data in 'prod.txt', 
# where the variables X and Y are:
# X = number of produced pieces
# Y = production cost

# Study the relation between X and Y. 


# Import data in R
data=read.table('prod.txt',header=TRUE)
data

dim(data)

# Sample size
n=dim(data)[1]

attach(data)


# Scatterplot of Y vs X
x11()
plot(X,Y,main='Scatterplot of Y vs X',lwd=2,
     xlab='Number of produced pieces (X)', ylab='Production cost (Y)')
# We observe a linear trend between X and Y

### Linear regression Y=beta_0+beta_1*X+epsilon
###                   epsilon: random error with mean 0 and variance sigma^2
### E[Y|X] = beta_0+beta_1*X 


# Simple linear model
result=lm(Y ~ X)
result
# NOTE: the intercept is automatically inserted in the model

# More detailed output
summary(result)


# Scatterplot of Y vs X, with fitted regression line

x11()
plot(X, Y, main='Scatterplot of Y vs X', lwd=2,
     xlab='Number of produced pieces', ylab='Production cost')
# Add regression line
abline(result,lwd=2,col='red')

# Add fitted Y
Y_hat=result$fitted.values
points(X,Y_hat,col='blue',lwd=2,pch=3)

### MODEL DIAGNOSTIC PLOTS

# 1) Residual plots

# Extract residuals
res=result$residuals

# Residuals vs X
x11()
plot(X,res,main='Residuals vs X',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Residuals vs fitted Y
x11()
plot(Y_hat,res,main='Residuals vs fitted Y', lwd=2,
     xlab='Fitted Y', ylab='Residuals')
abline(h=0, lwd=2,col='red')

# - Homoscedastic residuals (variance independent of X and Y)
# - No trends (cloud around 0)

# 2) Normal Probability Plot of residuals (are the residuals normally distributed?)

# Q-Q plot
x11()
qqnorm(res,main='QQ-plot of residuals')
qqline(res,lwd=2,col='red')

# Shapiro-Wilk test for normality
shapiro.test(res)

# We can't reject the null hypothesis that the residuals are normally distributed

# We can compute the confidence intervals for the betas 
confint(result, level=0.95)


### Prediction of the mean of Y for a new value of X
# Now we want to exploit the model for the estimation of the mean Y in correspendence 
# of unseen values of X

x0 = data.frame(X=1700)
# Point estimate
X.pred=predict(result,x0,se.fit=TRUE)
X.pred$fit

# fit = estimate of Y for the new values of X
# se.fit = standard error for each predicted value
#          se.fit=sigma2_hat*sqrt(1+1/n+(x.new-mean.x)^2/Sxx)
# df = residual degrees of freedom
# residual.scale = SS_E of the linear model used for the prediction

# Confidence intervals for Y in the new values of X 
result.conf=predict(result,x0,interval='confidence')
result.conf



# Plot estimates of Y, confidence intervals
x11()
plot(X,Y,main='Scatterplot of Y vs X',lwd=2,
     xlab='Number of produced pieces (X)', ylab='Production cost (Y)')
coef=result$coef
x=seq(min(X),max(X),length=100)
lines(x,coef[1]+coef[2]*x,lwd=1,col='red')
points(x0,X.pred$fit,col='green',lwd=2,cex=1)
lines(c(x0, x0, x0),result.conf,lwd=2,col='blue')


# We now build the confidence intervals for many values x,
# creating confidence bands
X.new=data.frame(X=seq(500,3000,len=n))

X.pred=predict(result,X.new,se.fit=TRUE)
X.pred

# Confidence interval for the mean of Y in the new values of X 
result.conf=predict(result,X.new,interval='confidence')
result.conf


# Plot estimates of Y, confidence intervals
x11()
matplot(X.new$X,result.conf,
        col=c('black','red','red'), type='l', lwd=2, lty=1,
        xlab='X.new', ylab='Predicted Y', main='Predicted Y, with CI')
abline(coef[1],coef[2],lwd=2)
legend(700, 31000, legend=c('Predicted Y','CI'),
       col=c('black','red','red'), lwd=2, cex=0.85)
points(X,Y,lwd=2,col='forestgreen') # Data 

# the bands represent point-wise CI 

detach(data)


##############
# EXERCISE 6 #
##############
### Polynomial regression

# Analysis of the data in 'cars.txt'. 
# The variable 'speed' represents the speed of the car before braking, 
# while 'dist' represents the distance travelled by the car before it completely stops.

# Verify if the distance travelled during the braking depends 
# on the starting velocity of the car. 
# 1) Choose the best model to explain the distance as function of the speed. 
# 2) Predict the braking distance when the car speed is 25 km/h, 
#    using a point estimate and a prediction interval.


# Import data in R
data=read.table('cars.txt',header=TRUE)
head(data)

# Sample size
n=dim(data)[1]

# Different names for ease of notation
Y=data$dist
X=data$speed

# Scatterplot of Y vs X
x11()
plot(X,Y,main='Scatterplot of Speed vs Distance',xlab='Speed (km/h)',ylab='Stopping distance (m)',lwd=2,las=1)


# 1) Best model to explain the distance as function of the speed


# Single linear regression
result=lm(Y ~ X)
summary(result)

# Add the regression line
abline(result,lwd=2,col='red')

# - The regressor is significant
# - High R2 and adjusted R2


# Diagnostic plots

# Extract residuals and fitted Y
res=result$residuals
Y_hat=result$fitted.values

# Residuals vs X
x11()
plot(X,res,main='Residuals vs X',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Residuals vs fitted Y
x11()
plot(Y_hat,res,main='Residuals vs fitted Y', lwd=2,
     xlab='Fitted Y', ylab='Residuals')
abline(h=0, lwd=2,col='red')

# Quadratic trend!!! 
# Low and high values of X (and Y) correspond to positive residuals
# Middle values of X (and Y) correspond to negative residuals

# Q-Q plot of residuals
x11()
qqnorm(res,main='QQ-plot of residuals')
qqline(res,lwd=2,col='red')

# Shapiro-Wilk test for normality
shapiro.test(res)

# The tails deviate from the line, but we fail to reject the normality hypothesis


# Add a quadratic term
result1=lm(Y ~ X + I(X^2))
summary(result1)

# The linear term is not significant in the model

# Consider only the quadratic term
result2=lm(Y ~ I(X^2))
summary(result2)

# - R2 and adjusted R2 are high, higher than the ones in the linear model
# - The regressor is significant

# Add the regression model to the scatterplot
x11()
plot(X,Y,main='Scatterplot of Speed vs Distance',xlab='Speed (km/h)',ylab='Stopping distance (m)',lwd=2,las=1)
coef=result2$coef
x=seq(min(X),max(X),length=100)
lines(x,coef[1]+coef[2]*x^2,lwd=2,col='red')


# Diagnostic plots

# Extract residuals and fitted Y
res=result2$residuals
Y_hat=result2$fitted.values

# Residuals vs X
x11()
plot(X,res,main='Residuals vs X',lwd=2,
     xlab='X',ylab='Residuals')
abline(h=0,lwd=2,col='red')

# Residuals vs fitted Y
x11()
plot(Y_hat,res,main='Residuals vs fitted Y', lwd=2,
     xlab='Fitted Y', ylab='Residuals')
abline(h=0, lwd=2,col='red')

# - Homoscedastic residuals
# - Cloud of points

# Q-Q plot of residuals
x11()
qqnorm(res,main='QQ-plot of residuals')
qqline(res,lwd=2,col='red')

# Shapiro-Wilk test for normality
shapiro.test(res)

# The residuals are normally distributed

# We choose the model with only the quadratic term


# 2) Predict the braking distance when the car speed is 25 km/h
X.new=data.frame(X=25)

# Point estimate
X.pred=predict(result2,X.new,se.fit=TRUE)
X.pred

# Prediction intervals for Y in the new values of X 
result.conf=predict(result2,X.new,interval='confidence')
result.conf

# Plot estimates of Y, confidence  intervals
x11()
plot(X,Y,main='Scatterplot of Speed vs Distance',xlab='Speed (km/h)',ylab='Stopping distance (m)',lwd=2,las=1)
coef=result2$coef
x=seq(min(X),max(X),length=100)
lines(x,coef[1]+coef[2]*x^2,lwd=2,col='red')
points(X.new$X,X.pred$fit,col='blue',lwd=3,cex=1)
lines(c(X.new$X,X.new$X,X.new$X),result.conf,lwd=3,col='blue')


