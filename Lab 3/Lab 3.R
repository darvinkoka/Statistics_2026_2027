###############################################
##               STATISTICS                  ##
###############################################

###############################################
#                LABORATORY 3                 #
#            CONFIDENCE INTERVALS             #
#              HYPOTHESIS TESTS               #
###############################################

# Topics:
# - Confidence intervals for the mean, known variance
# - Confidence intervals for the mean, unknown variance
# - Confidence intervals for a proportion
# - Hypothesis test on the mean, known variance
# - Hypothesis test on the mean, unknown variance
# - Hypothesis test on a proportion
# - Hypothesis test on the difference between means of two populations


########################
# CONFIDENCE INTERVALS #
########################


##############
# EXERCISE 1 #
##############

#### CONFIDENCE INTERVAL FOR THE MEAN OF A NORMAL DISTRIBUTION 
#### WITH KNOWN VARIANCE (Z interval)

# Construct a confidence interval for the mean of a normal population 
# with unknown mean and known variance. 
# Verify the theoretical confidence level using simulations. 

# Consider n=10 (small number) random variables distributed as a Normal 
# with mean 150 (that we suppose UNKNOWN) and variance 9 (that we suppose KNOWN). 

setwd("C:/Users/giuli/Desktop/Statistics 2024/Lab 3")

set.seed(120)

n=100
mu=150 # UNKNOWN
sigma=3 # KNOWN


# Simulate n observations from a distribution N(mu,sigma^2)
data.sim=rnorm(n,mean=mu,sd=sigma)
data.sim

# Compute the confidence interval with level 95%
alpha=0.01
z.alpha=qnorm(1-alpha/2)
sample.mean=mean(data.sim)

CI.alpha=c(sample.mean-z.alpha*sigma/sqrt(n),sample.mean+z.alpha*sigma/sqrt(n))
CI.alpha

# Plot CI and data
x11()
plot(rep(1,n),data.sim,col=4,ylim=range(data.sim),xlab='',ylab='CI',main=paste0('CI for the mean, alpha=',alpha)) 
points(rep(1,2),CI.alpha,type='l',lwd=3)
points(sample.mean,pch=8,lwd=3,col='magenta')

# Does the confidence interval contain the real mean of the population?
abline(h=mu,lwd=2,col='red')


# Let's simulate the data many times to verify the theoretical confidence level
Nsim=1000
inside=rep(NA,Nsim) # Vector that will contain TRUE if the true mean is inside the CI, FALSE otherwise

# Plot
x11()
plot(1:Nsim,rep(mu,Nsim),ylim=c(145,155),lwd=2,col='red',type='l',xlab='Simulation number',ylab='CI',main=paste0('CI for the mean, alpha=',alpha))

for(i in 1:Nsim){
  data.sim=rnorm(n,mean=mu,sd=sigma)
  
  sample.mean=mean(data.sim)
  CI.alpha=c(sample.mean-z.alpha*sigma/sqrt(n),sample.mean+z.alpha*sigma/sqrt(n))
  
  points(rep(i,2), CI.alpha,type='l',lwd=3)
  points(i,sample.mean,cex=0.5,pch=8,col='magenta')
  
  inside[i]=(CI.alpha[1]<= mu)&(mu<=CI.alpha[2]) # TRUE if the true mean is inside the CI
}

# Proportion of CI that contain the true mean
sum(inside)/Nsim

# What happens if we change n, Nsim or alpha?

# we can perform a z-test with the following command:

library(BSDA)
z.test(data.sim, mu=150, sigma.x=3, alternative='two.sided', conf.level=0.95)

##############
# EXERCISE 2 #
##############

#### EXAMPLE WITH REAL DATA
# Consider again dataset 'record.txt', 
# that contains running records obtained from athletes from different countries 
# in various types of athletics events (sprints and middle-distance). 
# We have data about 55 countries (observations) and 6 records (variables):
# 100 metres, 200 metres, 400 metres, 800 metres, 1500 metres and 3000 metres

# Consider the 400 metres data and provide a confidence interval of level 99%
# for the mean of the population 

# Import data in R
record=read.table('record.txt', header=TRUE)

m400=record$m400

# Can we assume normality?

# qualitative plot. We compare the quantiles of a standard gaussian with the empirical 
# quantiles of our data 
x11()
qqnorm(m400,main='Q-Q plot record 400 metres',ylab='Empirical quantiles',xlab='Theoretical quantiles')
qqline(m400,col='red')

# Shapiro-Wilk test for normality
# H0: data comes from a normal distribution
# H1: data does not come from a normal distribution
shapiro.test(m400)
# High p-value -> We cannot reject the hypothesis of normality of the data


# Mean and variance are unknown --> t interval

# Compute the CI of level 99%
alpha=0.01
n=length(m400)
quantile=qt(1-alpha/2,n-1) #unknow variance but normality
sample.mean=mean(m400)
sample.sd=sd(m400)
CI.alpha=c(sample.mean-quantile*sample.sd/sqrt(n),sample.mean+quantile*sample.sd/sqrt(n))
CI.alpha


##############
# EXERCISE 3 #
##############

#### HYPOTHESIS TEST ON THE MEAN OF A NORMAL DISTRIBUTION WITH UNKNOWN VARIANCE
#### EXAMPLE WITH REAL DATA

# Consider the Temperature variable in file 'temperature.txt'. 
# 130 observations of 3 variables
# Temperature: body temperature (Fahrenheit degrees)
# Sex:         M=man, W=woman
# HeartBeats:  pulses for minute

# Is the real mean body temperature equal to 98.6 Fahrenheit?
# Answer the question using both a confidence interval and a test. 

# Import data in R
data=read.table('temperature.txt', header=TRUE,dec=',')
head(data)

attach(data)

# Point estimate of the mean of the variable Temperature
sample.mean=mean(Temperature)
sample.mean


# Evaluate the normality of the variable Temperature

# Histogram
x11()
hist(Temperature,main='Histogram Temperature',prob=TRUE) 

# Boxplot
x11()
boxplot(Temperature,ylab='Temperature',main='Boxplot Temperature')

# Q-Q plot
x11()
qqnorm(Temperature,main='Q-Q plot Temperature')
qqline(Temperature,lwd=2,col='red')

# Shapiro-Wilk test for normality
# H0: data comes from a normal distribution
shapiro.test(Temperature)

# We can assume the data as normally distributed

# Confidence interval for the mean of a normal distribution, with unknown variance
n=length(Temperature)
alpha=0.05
t.alpha=qt(1-alpha/2,n-1)
sample.sd=sd(Temperature)

CI.alpha=c(sample.mean-t.alpha*sample.sd/sqrt(n),sample.mean+t.alpha*sample.sd/sqrt(n))
CI.alpha

#mean for H0 is not inside CI.alpha

# Hypothesis test to verify
#       H_0: mu = 98.6 F     vs     H_1: mu != 98.6 F
# The critical region  (region of rejection) of a two-sided test with level alpha is
#       R_alpha = {abs(T_0) > t_(1-alpha/2)(n-1)}
#                 with T_0=(sample.mean - 98.6)/(sample.sd/sqrt(n))

mu.0=98.6

# Compute the test statistics
t.0=(sample.mean-mu.0)/(sample.sd/sqrt(n))
t.0

# Do we reject the null hypothesis?
abs(t.0)>t.alpha

# Compute the p-value of the test: 
# p-value=P(abs(T.0)>abs(t.0))=2*(1-P(T.0<abs(t.0)))
# with T.0 ~ t-Student(n-1)
p.value=2*(1-pt(abs(t.0),n-1))
p.value


# NOTE: the t-test (and the confidence interval) can be done automatically by R
t.test(Temperature,mu=98.6,alternative='two.sided',conf.level=0.95)

detach(data)


##############
# EXERCISE 4 #
##############

# Analysis of the data in the file 'spaghetti.txt'
# that contains the weight of 100 boxes of spaghetti of a famous pasta brand. 

# The company that produces the pasta wants to check if the mean boxes weight 
# is the nominal one (500 g) or if they need to inspect the packing machine

# 1) Check if the data can be assumed as normally distributed or not. 
# 2) Perform a suitable test to verify if the mean boxes weight is the nominal one, 
#    with significance level 0.05. Determine the p-value of the test. 
# 3) Compute a confidence interval with level 99% for the mean boxes weight. 

# A consumers' association decide to verify if the boxes weight is lower 
# than the nominal one. 
# 4) Perform a suitable test with level 0.05. 

# Import data in R
data=read.table('spaghetti.txt',header=T)
head(data)

mu.0=500
n=length(data$spaghetti)
shapiro.test(data$spaghetti) #ok normality
alpha=0.05
t.test(data,mu=mu.0,alternative = "two.sided", conf.level=(1-alpha)) 
#no rejection

# CI sym 99% 
alpha=0.01
c(mean(data$spaghetti)-sd(data$spaghetti)/sqrt(n)*qt(1-alpha,n-1),
  mean(data$spaghetti)+sd(data$spaghetti)/sqrt(n)*qt(1-alpha,n-1))

t.test(data,mu=mu.0,alternative = "less", conf.level=(1-alpha)) 


##############
# EXERCISE 5 #
##############

#### HYPOTHESIS TEST ON DIFFERENCE BETWEEN TWO MEANS 
#### IN PAIRED SAMPLES

# Consider the dataset 'anorexia.txt' (package MASS). 
# The dataset contains weight change for young female 
# anorexia patients. 
# 3 variables:
# Treat:  "Cont" (control), "CBT" (Cognitive Behavioural treatment) 
#         and "FT" (family treatment)
# Prewt:  Weight of patient before study period, in lbs
# Postwd: Weight of patient after study period, in lbs

# - Establish whether the patients receiving family therapy 
#   gained weight during the treatment period, at level 5%
# - Compute a two-sided confidence interval for the gained weight, 
#   with level 99%
# - The treatment has been a real success if the women gained, on average, 
#   more than 6 pounds. Can we state it, at 10% significance level?


# Import data in R
anorexia=read.table('anorexia.txt',header=TRUE)
head(anorexia)

# Extract data about family treatment
anorexia.FT=anorexia[anorexia$Treat=='FT',]
anorexia.FT

n=nrow(anorexia.FT)


attach(anorexia.FT)

# Paired samples --> construct the variable of the weight difference
diff=Postwt-Prewt

# Point estimate for the mean difference
sample.mean=mean(diff)
sample.mean


# Evaluate the normality of the difference

# Histogram
x11()
hist(diff,main='Histogram difference',prob=TRUE) 

# Boxplot
x11()
boxplot(diff,ylab='Weight',main='Boxplot diff')

# Q-Q plot
x11()
qqnorm(diff,main='Q-Q plot weight')
qqline(diff,lwd=2,col='red')

# Shapiro-Wilk test for normality
# H0: data comes from a normal distribution
shapiro.test(diff)

# We can assume the data as normally distributed


# Hypothesis test to verify
#       H_0: mu.diff <= 0     vs     H_1: mu.diff > 0
# The critical region  (region of rejection) of a one-sided test with level alpha is
#       R_alpha = {T_0 > t_(1-alpha)(n-1)}
#                 with T_0=(sample.mean - 0)/(sample.sd/sqrt(n))

delta.0=0

# Test with significance level 0.05
alpha=0.05
t.alpha=qt(1-alpha,n-1)

# Compute the test statistics
sample.sd=sd(diff)
t.0=sample.mean/(sample.sd/sqrt(n))

# Do we reject the null hypothesis?
t.0>t.alpha

# Compute the p-value of the test: 
# p-value=P(T.0>t.0)
p.value=1-pt(t.0,n-1)
p.value

# Automatic way
t.test(Postwt,Prewt,mu=delta.0,paired=TRUE,alternative='greater')


# Two-sided confidence interval with level 99%
alpha=0.01
t.alpha=qt(1-alpha/2,n-1)
CI=c(sample.mean-t.alpha*sample.sd/sqrt(n),sample.mean+t.alpha*sample.sd/sqrt(n))
CI


# Hypothesis test to verify
#       H_0: mu.diff <= 6     vs     H_1: mu.diff > 6
# The critical region  (region of rejection) of a one-sided test with level alpha is
#       R_alpha = {T_0 > t_(1-alpha)(n-1)}
#                 with T_0=(sample.mean - 6)/(sample.sd/sqrt(n))
t.test(Postwt,Prewt,mu=6,paired=TRUE,alternative='greater',conf.level=0.9)

detach(anorexia.FT)


##############
# EXERCISE 6#
##############

#### HYPOTHESIS TEST ON THE DIFFERENCE BETWEEN TWO MEANS 
#### HYPOTHESIS TEST ON THE EQUALITY OF VARIANCES
#### IN TWO INDEPENDENT GAUSSIAN SAMPLES

# Analysis of the data in file 'temperature.txt'. 
# 130 observations of 3 variables
# Temperature: body temperature (Fahrenheit degrees)
# Sex:         M=man, W=woman
# HeartBeats:  pulses for minute

# Are there any differences between the temperature in men and women?
# Is the mean temperature in women greater than the one in men?

# NOTE: decimal points are here indicated with a comma, so we must use the argument 'dec=',''
#       when we import the dataset


temp=read.table('temperature.txt',header=TRUE,dec=',')
head(temp)

attach(temp)

# Consider the two samples, divided by Sex
temp.m=Temperature[which(Sex=='M')]
temp.f=Temperature[which(Sex=='W')]
# sample sizes
n.m=length(temp.m)
n.f=length(temp.f)
n.m
n.f


# Descriptive statistics

# Point estimate for the means
sample.mean.m=mean(temp.m)
sample.mean.m
sample.mean.f=mean(temp.f)
sample.mean.f
sample.diff=sample.mean.f-sample.mean.m
sample.diff

# Histograms, divided in groups
x11()
par(mfrow=c(2,1))
hist(temp.m,prob=TRUE,xlab='Temperature',main='Histogram Males',
     col='lightblue',xlim=range(Temperature),ylim=c(0,0.6),breaks=seq(96,101,by=0.5))
hist(temp.f,prob=TRUE,xlab='Temperature',main='Histogram Females',
     col='pink',xlim=range(Temperature),ylim=c(0,0.6),breaks=seq(96,101,by=0.5))

# Boxplot, divided in groups
x11()
boxplot(temp.m,temp.f,col=c('lightblue','pink'),names=c('Males','Females'),
        main="Temperature - Males and females")
# Temperature is a bit higher in women then in men
# Both distributions are quite symmetric, even if in males we observe a fatter left tail


# Evaluate the normality of the two samples

# Q-Q plot
x11()
qqnorm(temp.m,main='Q-Q plot Temperature Males')
qqline(temp.m,lwd=2,col='red')

# Q-Q plot
x11()
qqnorm(temp.f,main='Q-Q plot Temperature Females')
qqline(temp.f,lwd=2,col='red')

# Shapiro-Wilk test   for normality
# H0: data comes from a normal distribution
shapiro.test(temp.m)
shapiro.test(temp.f)

# Assume the data as normally distributed 
# (we can't apply a transformation only to one of the two samples)


# Test the equality of variances (normality of population!)
#       H_0: sigma2_m=sigma2_f     vs     H_1: sigma2_m!=sigma2_f
var.test(temp.m,temp.f,ratio=1,alternative='two.sided')
# Assume that the variances are equal: sigma2_m=sigma2_f

# Pooled estimate of the variance
s2.pooled=((n.m-1)*sd(temp.m)^2+(n.f-1)*sd(temp.f)^2)/(n.f+n.m-2)
s2.pooled

# Test the difference between means of normal variables, 
# assuming equal variances
#       H_0: mu_m = mu_f     vs     H_1: mu_m != mu_f
#            mu_diff = 0                   mu_diff != 0
# The critical region (region of rejection) of a two-sided test with level alpha is
#       R_alpha = {abs(T_0) > t_(1-alpha/2,n.f+n.m-2))}
#                 with T_0=(sample.diff - 0)/(s.pooled*sqrt(1/n.f+1/n.m))
delta.0=0

# Test with significance level 0.05
alpha=0.05
t.alpha=qt(1-alpha/2,n.f+n.m-2)

# Compute the test statistics
t.0=sample.diff/sqrt(s2.pooled*(1/n.m+1/n.f))

# Do we reject the null hypothesis?
abs(t.0)>t.alpha

# Compute the p-value of the test: 
# p-value=2*P(T.0>abs(t.0))
p.value=2*(1-pt(t.0,n.f+n.m-2))
p.value


# Confidence interval for the difference between means
alpha=0.05
t.alpha=qt(1-alpha/2,n.m+n.f-2)
CI=c(sample.diff-t.alpha*sqrt(s2.pooled*(1/n.m+1/n.f)),sample.diff+t.alpha*sqrt(s2.pooled*(1/n.m+1/n.f)))
CI


# Automatic way
t.test(temp.f,temp.m,mu=delta.0,paired=FALSE,var.equal=TRUE,alternative='two.sided')

# There is difference between the mean temperature in males and females



# Test the difference between means of normal variables, 
# assuming equal variances
#       H_0: mu_m >= mu_f     vs     H_1: mu_m < mu_f
#            mu_diff <= 0                   mu_diff > 0
# The critical region (region of rejection) of a two-sided test with level alpha is
#       R_alpha = {T_0 > t_(1-alpha,n.f+n.m-2))}
#                 with T_0=(sample.diff - 0)/(s.pooled*sqrt(1/n.f+1/n.m))
delta.0=0

# Automatic way
t.test(temp.f,temp.m,mu=delta.0,paired=FALSE,var.equal=TRUE,alternative='greater')

# The mean temperature in women greater than the one in men

detach(temp)


##############
# EXERCISE 6 #
##############

#### HYPOTHESIS TEST FOR THE DIFFERENCE BETWEEN TWO PROPORTIONS

# Consider the data in the file 'referendum.txt', 
# that contains the answer to a survey done to understand whether the quorum 
# will be reached in next referendum. 
# The variables are Lombardia and Emilia, and represent the answer of 1000 people
# interviewed in Lombardia, and 1000 people in Emilia Romagna. 
# 1 means that the person will vote, 0 means that he won't vote. 

# - Do the data permit to say that the quorum will not be reached in Lombardia?
# - Can we conclude that the percentage of voters in Lombardia will be greater 
#   than the one in Emilia Romagna?
# - Compute a two-sided confidence interval of level 95% for the difference 
#   between voter proportions in the two regions. 


# Import data in R
data=read.table('referendum.txt', header=TRUE)
head(data)

n=nrow(data)

attach(data)


# Test the proportion of voters in Lombardia
#        H_0: p = 0.5     vs     H_1: p < 0.5
# The critical region (region of rejection) of a one-sided test with level alpha is
#       R_alpha = {Z_0 < -z_(1-alpha)}
#                 with Z.0=(sample.p - 0.5)/sqrt(0.5*(1 - 0.5)/n)

p.0=0.5

# Verify that we can use the normal approximation: 
n*p.0>5
n*(1-p.0)>5

# Point estimate for the proportion
sample.p=mean(Lombardia)
sample.p

# Compute the test statistics
z.0=(sample.p-p.0)/sqrt(p.0*(1-p.0)/n)

# Compute the p-value of the test: 
# p-value=P(Z.0<z.0)
p.value=pnorm(z.0)
p.value


# Test the difference between proportions of voters in Lombardia and Emilia Romagna
#        H_0: p.L = p.E     vs     H_1: p.L > p.E
# The critical region (region of rejection) of a one-sided test with level alpha is
#       R_alpha = {Z_0 > z_(alpha)}
#                 with Z.0=(sample.p.L - sample.p.E)/sqrt(sample.p*(1 - sample.p)*(1/n.L+1/n.E))
#                      sample.p=(sample.p.L*n.L+sample.p.E*n.E)/(n.L+n.E)

# Sample sizes
n.L=length(Lombardia)
n.E=length(Emilia)

# Point estimate for the proportions
sample.p.L=mean(Lombardia)
sample.p.L
sample.p.E=mean(Emilia)
sample.p.E
# we estimate p. Under H0, p1=p2. Thus the estimated is the total number of successes
# divided by the total sample size
sample.p=(sample.p.L*n.L+sample.p.E*n.E)/(n.L+n.E)

# Verify that we can use the normal approximation: 
n.L*sample.p.L>5
n.E*sample.p.E>5

# Compute the test statistics
z.0=(sample.p.L - sample.p.E)/sqrt(sample.p*(1 - sample.p)*(1/n.L+1/n.E))

# Compute the p-value of the test: 
# p-value=P(Z.0>z.0)=1-P(Z.0<z.0)
p.value=1-pnorm(z.0)
p.value

# Test with significance level 0.05
alpha=0.05
z.alpha=qnorm(1-alpha)

# Do we reject the null hypothesis?
z.0>z.alpha


# Two-sided confidence interval with level 95%
alpha=0.05
z.alpha=qnorm(1-alpha/2)
CI=c(sample.p.L-sample.p.E-z.alpha*sqrt(sample.p.L*(1-sample.p.L)/n.L+sample.p.E*(1-sample.p.E)/n.E), 
     sample.p.L-sample.p.E+z.alpha*sqrt(sample.p.L*(1-sample.p.L)/n.L+sample.p.E*(1-sample.p.E)/n.E))
CI

detach(data)





