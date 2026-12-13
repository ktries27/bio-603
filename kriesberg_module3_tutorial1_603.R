#module 3 tutorial 1
#katie riesberg
#BIOL 603
#dr. hannah m. carroll
#2026-12-06

library(ggplot2)
#install.packages("viridis")
library(viridis)
library(dplyr)
library(plotrix)
library(readxl)

#### central limit theorem demo####
#set.seed(1)
#setting seed will allow for reproducibility when using random functions
exbeta = data.frame(ex3= rbeta(5000,5,1))
#creates a data frame called exbeta, and creates a column called ex3 which generates values by taking 5000 individuals, with a mean of 5, and a standard deviation of 1

ggplot(exbeta,aes(x=ex3))+
  geom_histogram(fill="gray50",color="black")+
  theme_classic()+
  labs(x="Values", y="Density")
#creates a histogram of the exbeta dataframe with the ex3 values on the x axis and number of occurrences on the y. 

centrallim1<- vector()
#creates an empty logical vector
for (i in 1:5){
  centrallim1[i] = mean((sample(exbeta$ex3, size = 10, replace = TRUE)))
}
#creates for loop that will run 5 times (1:5), the i stands for iteration and will be ran through the code each time (1,2,3,4,5) from the 1:5 specification. each iteration is ran to take a sample of 10 observations from the exbeta dataset and ex3 column, with replacement. then the mean of this sample is calculated. This process will be repeated four more times

ggplot(mapping=aes(centrallim1))+
  geom_histogram(fill="gray50", color="black")+
  theme_classic()+
  labs(x="values",y="density")
#creates a histogram of the centrallim1 which is comprised of the means of the 5 samples created.

#this process can be reitereated increasing the number of samples of 10 observations until the respective histogram appears to follow a beta distribution

centrallim6<- vector()

for(i in 1:300){
  centrallim6[i]=mean((sample(exbeta$ex3, size=10, replace=TRUE)))
}

#creates for loop that will run 300 times (1:300), the i stands for iteration and will be ran through the code each time from the 1:300 specification. each iteration is ran to take a sample of 10 observations from the exbeta dataset and ex3 column, with replacement. then the mean of this sample is calculated. This process will be repeated until 300 samples have means calculated

ggplot(mapping = aes(centrallim6))+
  geom_histogram(fill="gray50",color="black")+
  theme_classic()+
  labs(x="values",y="density")
#creates a histogram of the centrallim6 which is comprised of the means of the 300 samples created.

shapiro.test(centrallim6)
#runs shapiro-wilk normality test to determine if the data is normally distributed or not

# Shapiro-Wilk normality test
# 
# data:  centrallim6
# W = 0.98855, p-value = 0.01821

#with a p-value of 0.018 we can reject the null hypothesis, this data is not normally distributed

#### exercise 1 ####

set.seed(19)
#setting the seed ensures reproducability when using random functions

rand_data<- data.frame(rand_samp = sample(23:756,size=127, replace=FALSE))
#created random data frame sampling between 23 and 756, the random data frame has 127 observations, and numbers were not replaced from the sample. these values were entered into rand_samp column in the data frame

iter1<- vector()
#create empty vector for this iteration of the for loop

for(i in 1:5){
  iter1[i]=mean((sample(rand_data$rand_samp,size=127,replace = TRUE)))
}
#creates for loop that will run 5 times (1:5), the i stands for iteration and will be ran through the code each time from the 1:5 specification. each iteration is ran to take a sample of 127 observations from the rand_data dataset and rand_samp column, with replacement. then the mean of this sample is calculated. This process will be repeated until 5 samples have means calculated

ggplot(mapping = aes(iter1))+
  geom_histogram(fill="orange")+
  labs(x="values",y="density")

#creates a histogram of the iter1 which is comprised of the means of the 5 samples created from the previous for loop

#this process will be repeated for 5 more iterations

#iteration 2
iter2<-vector()

for(i in 1:20){
  iter2[i]=mean((sample(rand_data$rand_samp, size=127, replace = TRUE)))
}

ggplot(mapping = aes(iter2))+
  geom_histogram(fill="orange")+
  labs(x="values",y="density")

#iteration 3
iter3<- vector()

for(i in 1:50){
  iter3[i]=mean((sample(rand_data$rand_samp, size =127, replace = TRUE)))
}

ggplot(mapping=aes(iter3))+
  geom_histogram(fill="orange")+
  labs(x="values", y="density")

#iteration 4
iter4<- vector()

for(i in 1:100){
  iter4[i]=mean((sample(rand_data$rand_samp, size = 127, replace = TRUE)))
}

ggplot(mapping=aes(iter4))+
  geom_histogram(fill="orange")+
  labs(x="values",y="density")

#iteration 5
iter5<- vector()

for(i in 1:200){
  iter5[i]=mean((sample(rand_data$rand_samp, size =127, replace = TRUE)))
}

ggplot(mapping=aes(iter5))+
  geom_histogram(fill="orange")+
  labs(x="values",y="density")

#iteration 6
iter6<- vector()

for(i in 1:300){
  iter6[i]=mean((sample(rand_data$rand_samp, size=127, replace = TRUE)))
}

ggplot(mapping=aes(iter6))+
  geom_histogram(fill="orange")+
  labs(x="valyes", y="density")

#At what iteration does the distribution of sample means become approximately normal based only on visual inspection?

#iteration 6 is when the distribution of the sample means appears to be normally distributed based off of visual inspection

#shapiro-wilk for iteration 6
shapiro.test(iter6)
#runs a shapiro-wilk normality test to see if the data is normally distributed

# Shapiro-Wilk normality test
# 
# data:  iter6
# W = 0.99525, p-value = 0.4895

#with a p-value greater than 0.05 we fail to reject the null hypothesis suggesting that data is normally distributed

#different sample size
iter7<- vector()

for(i in 1:300){
  iter7[i]=mean((sample(rand_data$rand_samp, size=350, replace = TRUE)))
}

ggplot(mapping=aes(iter7))+
  geom_histogram(fill="orange")+
  labs(x="values", y="density")

#yes, by changing the sample size you can affect how quickly the distribution of sample means becomes approximately normal. By increasing the sample size the distribution of a sample mean becomes normal more quickly

#### standard deviation ####
sd(iter1, na.rm=TRUE)
#[1] 16.24945

sd(iter2, na.rm=TRUE)
#[1] 17.84381

sd(iter3, na.rm=TRUE)
#[1] 19.57746
sd(iter4, na.rm=TRUE)
#[1] 20.25631
sd(iter5, na.rm=TRUE)
#[1] 19.61573
sd(iter6, na.rm=TRUE)
#[1] 19.20061
sd(iter7, na.rm=TRUE)
#[1] 11.57484

#calculate the standard deviation of the 7 iteration vectors created 

ggplot(mapping=aes(iter7))+
  geom_histogram(fill="orange")+
  labs(x="values", y="density")

ggplot(mapping=aes(iter7))+
  geom_density()+
  labs(x="values",y="density")+
  geom_vline(xintercept=c((mean(iter7)-(-11.57484)),mean(iter7)-(11.57484)),linetype=2)+
  geom_vline(xintercept=c((mean(iter7)-2*(-11.57484)),mean(iter7)-2*(11.57484)),linetype=2)+
  geom_vline(xintercept=c((mean(iter7)-3*(-11.57484)),mean(iter7)-3*(11.57484)),linetype=2)

#Do any of the values fall >3σ from the mean?

#no none of the values appear to fall >3σ from the mean

#### standard error ####
std.error(iter1)
std.error(iter2)
std.error(iter3)
std.error(iter4)
std.error(iter5)
std.error(iter6)
std.error(iter7)

# > std.error(iter1)
# [1] 7.266973
# > std.error(iter2)
# [1] 3.989997
# > std.error(iter3)
# [1] 2.76867
# > std.error(iter4)
# [1] 2.025631
# > std.error(iter5)
# [1] 1.387042
# > std.error(iter6)
# [1] 1.108548
# > std.error(iter7)
# [1] 0.6682739

#calculate standard error for the seven different iterations of sampling

ggplot(mapping=aes(iter7))+
  geom_histogram(fill="orange")+
  labs(x="values", y="density")

ggplot(mapping=aes(iter7))+
  geom_density()+
  labs(x="values",y="density")+
  geom_vline(xintercept=c((mean(iter7)-(-11.57484)),mean(iter7)-(11.57484)),linetype="dotted")+
  geom_vline(xintercept=c((mean(iter7)-2*(-11.57484)),mean(iter7)-2*(11.57484)),linetype="dotted")+
  geom_vline(xintercept=c((mean(iter7)-3*(-11.57484)),mean(iter7)-3*(11.57484)),linetype="dotted")+
  geom_vline(xintercept = c((1+std.error(mean(iter7))),(1-std.error(mean(iter7)))), linetype="dotdash")+
  annotate("text", x=360, y=0.2, label=paste("mean =",round(mean(iter7),3)))+
  annotate("text",x=360, y=0.175,label=paste("SE =", round(std.error(iter7),3)))

#this code is correct, however I am still getting a warning message: removed 2 rows containing missing values or values outside the scale range((`geom_vline()`)). we have discussed that this code should work but se is still being removed and not plotted 

#### variance ####
var(iter1)
var(iter2)
var(iter3)
var(iter4)
var(iter5)
var(iter6)
var(iter7)

# >var(iter1)
# [1] 264.0445
# > var(iter2)
# [1] 318.4016
# > var(iter3)
# [1] 383.2768
# > var(iter4)
# [1] 410.3181
# > var(iter5)
# [1] 384.777
# > var(iter6)
# [1] 368.6634
# > var(iter7)
# [1] 133.977

#calculating the variance of the different iteration vectors

ggplot(mapping=aes(iter7))+
  geom_histogram(fill="orange")+
  labs(x="values", y="density")

ggplot(mapping=aes(iter7))+
  geom_density()+
  labs(x="values",y="density")+
  geom_vline(xintercept=c(mean(iter7)),linetype="dotted")+
  geom_vline(xintercept=c((mean(iter7)-(-11.57484)),mean(iter7)-(11.57484)),linetype="dotted")+
  geom_vline(xintercept = c((-(var(mean(iter7)))),(var(mean(iter7)))),linetype="dotted")+
  annotate("text", x=385, y=0.02, label=paste("sd =", round((sd(mean(iter7))))))+
  annotate("text",x=385, y=0.0175,label=paste("var =", round((var(mean(iter7))))))

#similar issue to figure above removing variables, code plots mean, and standard deviation but has removed the variance. Was able to add annotations for sd and var but are returning NA values.

ggplot(mapping=aes(iter7))+
  geom_density()+
  labs(x="values",y="density")+
  geom_vline(xintercept = c((-(var(iter7))),(var(iter7))),linetype="dotted")+
  scale_x_continuous(limits = c(130, 800))

#similar issue getting same warning message "Removed 1 row containing missing values or values outside the scale range (`geom_vline()`)."

sd(iter7)
var(iter7)

# > sd(iter7)
# [1] 11.57484
# > var(iter7)
# [1] 133.977

#Based on the standard deviation and variance alone, are your data for this example approximately normally distributed

#based off of the standard deviation and variance alone my data does not approximately fit a normal distribution the variance of this is not equal or near equal to 1σ.

#### independence of observations ####
particlesize<-read_excel("EastRiverFloodplainParticleSize.xlsx")
#load in dataset

ggplot(particlesize,aes(x= `Sand %`, y=`Clay %`))+
  geom_point()
#does not appear to have a linear relationship

ggplot(particlesize,aes(x= `Silt %`, y=`Clay %`))+
  geom_point()
#does not appear to have a linear relationship

ggplot(particlesize,aes(x= `% wt. Gravel`, y=`Clay %`))+
  geom_point()
#does not appear to have a linear relationship

ggplot(particlesize,aes(x=`Distance from River Bank (m)`, y=`% wt. Gravel`))+
  geom_point()
#does not have a linear relationship

ggplot(particlesize,aes(x=`Distance from River Bank (m)`, y=`Geometric Mean`))+
  geom_point()
#does not have a linear relationship

ggplot(particlesize,aes(x=`Distance from River Bank (m)`, y=`Sand %`))+
  geom_point()
#does not have a linear relationship

ggplot(particlesize,aes(x=`Distance from River Bank (m)`, y=`Silt %`))+
  geom_point()
#does not have a linear relationship

ggplot(particlesize,aes(x=`Distance from River Bank (m)`, y=`Clay %`))+
  geom_point()
#does not have a linear relationship


ggplot(particlesize,aes(x= `% wt. Gravel`, y=`Sand %`))+
  geom_point()
#this could approximately have a linear relationship

ggplot(particlesize,aes(x= `% wt. Gravel`, y=`Silt %`))+
  geom_point()
#this could approximately have a linear relationship

chisq.test(particlesize$`% wt. Gravel`,particlesize$`Sand %`)
#data:  particlesize$`% wt. Gravel` and particlesize$`Sand %`
#X-squared = 1961, df = 1950, p-value = 0.426

chisq.test(particlesize$`% wt. Gravel`,particlesize$`Silt %`)
# data:  particlesize$`% wt. Gravel` and particlesize$`Silt %`
# X-squared = 1932.5, df = 1911, p-value = 0.3607

#Do you reject the null hypothesis of independence of observations based on this test?

#I fail to reject the null hypothesis of independence of observations

##### distributions ####
hist(particlesize$`% wt. Gravel`)
#very heavily right skewed data for the % weight gravel

hist(particlesize$`Sand %`)
#this histogram has a more normal distribution but still is right skewed

#### normality ####
# 1. Plot histograms of the pair of variables you identified as having an approximately linear relationship. Provide an interpretation of the histograms in a comment. Do the histograms give any visual indication of non-normality that may need to be fixed with a transformation?

hist(log(particlesize$`% wt. Gravel`))
# originally this histogram is heavily right-skewed this data will need to be log transformed. after log transforming the data it appears to more closely fit a normal distribution.

hist(log(particlesize$`Sand %`))
#originally this histogram is still right-skewed and will also need to be log transformed. After log transforming the data the bin size decreased but the data appears to be following a normal distributions

# 2. Which variable should be chosen as a predictor? If warranted, use the code examples above to transform the predictor variable and check for normality with a Shapiro-Wilk test. Plot a new histogram.

#the % sand should be the predictor. both the % weight of gravel and the % sand need to be log transformed.

#now I will run shapiro wilks test with the log transformed 

log_gravel<-log(particlesize$`% wt. Gravel`)

shapiro.test(log_gravel[is.finite(log_gravel)])
# data:  log_gravel[is.finite(log_gravel)]
# W = 0.96313, p-value = 0.214

#after log transforming the data, the null hypothesis of normal distribution fails to be rejected

shapiro.test(log(particlesize$`Sand %`))
#data:  log(particlesize$`Sand %`)
#W = 0.96415, p-value = 0.08425

#after log transforming the data, the null hypothesis of normal distribution fails to be rejected

#### building linear models and diagnostics ####

plot(log(particlesize$`Sand %`)~particlesize$`% wt. Gravel`)
#plot the now log transformed data, data still does not look like it follows a linear relationship but at this point we're just rolling with it, I'm pretty sure the code is correct i just know that there's definitely not a linear relationship going on :p .

lm1<-lm(log(particlesize$`Sand %`)~particlesize$`% wt. Gravel`,data=particlesize)
#creates linear model with the log transformed sand % as the predictor variable and % wt. gravel as the response. I dropped the log transformed & wt. gravel from the linear model formula because I got an error saying variable lengths differ

summary(lm1)
#creates summary with information like residuals, coefficients, residual standard errors, multiple r-squared, adjusted r-squared, f-statistics, and p-value
# Call:
#   lm(formula = log(particlesize$`Sand %`) ~ particlesize$`% wt. Gravel`, 
#      data = particlesize)
# 
# Residuals:
#   Min       1Q   Median       3Q      Max 
# -1.20085 -0.35412  0.01181  0.39312  0.99767 
# 
# Coefficients:
#                               Estimate Std. Error t value Pr(>|t|)    
# (Intercept)                   2.74238    0.08083  33.928  < 2e-16 ***
#   particlesize$`% wt. Gravel`  0.01672    0.00382   4.378 5.96e-05 ***
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# 
# Residual standard error: 0.5279 on 51 degrees of freedom
# (5 observations deleted due to missingness)
# Multiple R-squared:  0.2731,	Adjusted R-squared:  0.2589 
# F-statistic: 19.16 on 1 and 51 DF,  p-value: 5.963e-05

#from the p-value there appears to be a significant relationship between % sand and % wt. gravel with a p-value <0.05, however with a lower F-value it suggests there may be more similar variance within and between groups. The multiple r-squared value of 27% suggests that only 27% of the variance is explained by the model

plot(lm1)
#runs diagnostic plots for the linear model 

#residuals vs. fitted
#the scattering around plots is not around the 0.0 residuals mark suggesting that there is directionality of the residuals and that this model is not a good fit.

#Q-Q residuals 
#the residuals do not closely follow the 1:1 theoretical q-q residuals normality line suggesting that this model does not have a normal distribution

#scale-location
#the red line is not flat suggesting that the model has heteroscedasticity 

#residuals vs leverage
#while all of the points fall within Cook's distance there are 3 points that may have some leverage like points 8,38, and 53. 

# 4. Does a linear model fit your data well? Why or why not?

#no the linear model does not fit my data well because it displays a directionality of residuals, a non-normal distribution, heteroscedasticity, and some points are close to having leverage.  