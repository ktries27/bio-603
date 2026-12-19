#module 3 tutorial 3
#katie riesberg
#BIOL 603
#dr. hannah m. carroll
#2026-12-17

library(ggplot2)
#install.packages("ResourceSelection")
library(ResourceSelection)
library(MASS)

#### i have written this code as if i had the correct file to run the code. I was unsure of which of the NEON small mammal data we were using ####

mammals<- read.csv("")
#load in neon small mammal csv file

str(mammals)
#check data structure of the csv file 

sapply(mammals,function(x)all(is.na(x)))
#sapply applies the specified function to a specific list, vector, or data frame. x is a dummy variable, meaning the specified function will be applied to all columns. will use the is.na function which will return TRUE or FALSE in console to identify which columns are entirely made up of NA values.

mammals<-head( mammals[, colSums(is.na(mammals))<nrow(mammals)])
#takes the head of the mammals data frame and then subsets the function for the mammals data frame. colsums() combined with the is.na function will sum the total number of NAs per column, which is then compared to nrow which counts how many rows are present in the data frame. the colsums compares the number of NAs in the column to the number of rows and if the number of NAs is less than the number of rows then the column is kept because that means that at least one value within that column is not an NA value. 

unique(mammals$trapStatus)
#look at all the unique character strings for trap status

mammals$capture<- ifelse(mammals$trapStatus == "5 - capture", "Yes","No")
#creates a new column called capture, using ifelse function if trap status is listed as 5 - capture, count as yes and tally if it is not listed as 5 - capture, count as no and tally.

table(mammals$capture)
#prints the table just created using the ifelse function shows tally of no and yes

mammals$capture<- as.factor(mammals$capture)
#sets the capture column as a factor instead of a character value 

ggplot(data=mammals, aes(y=capture, fill=nlcdClass))+
  geom_bar()
#create a bar graph with capture on y axis with options of yes and no. fill is nlcdClass which will show which nlcd class make up the yes capture and no capture by count 

m1<- glm(capture~as.factor(plotID), data=mammals, family="binomial")
#runs a generalized linear model comparing the capture (yes or no) by the factored plot ids, with a binomial distribution

summary.glm(m1)
#provides summary of glm model including coefficients, estimate, standard error, z value, and p-value. information such as dispersion parameter, deviance, aic, and fisher scoring are also reported in the summary 

plot(m1)
#plot the model diagnostics of the glm, they are kind of unhelpful for logistic regressions

m1test<-hoslem.test(m1$y, fitted(m1),g=10)
#run hosmer-lemeshow goodness of fit test for logistic regressions instead, takes the y column of the model, fits the model, and g is the number of groups

m1test
#print results from the hosmer-lemeshow goodness of fit test

plot(residuals(m1, type="pearson"))
#plot the pearsons residuals as a way to see how accurate the prediction was, comparing the difference between observed and expected outcomes

hist(rstandard(m1, type="pearson"))
#standardize the pearsons residuals and then plot a histogram to see if the model is well-fitted or not a well-fitted model will have standardized pearsons residuals that fit a normal distribution

#### exercise 1 ####

with(mammals,{interaction.plot(x.factor=nlcdClass, trace.factor = trapStatus, response = weight)})
#run an interaction plot between the nlcd class and trapstatus on the response variable of weight of small mammal

#i would run several of these interaction plots until identified any interactions between potential predictors

mammals$capture<- ifelse(mammals$trapStatus == "2 - trap disturbed/door closed but empty", "Yes","No")
#creates new column called capture and runs ifelse statement. if trap status has statement "2 - trap disturbed/door closed but empty", it will be assigned yes, if it does not meet the statement it is assigned no. 


m2<- glm(capture~as.factor(nlcdClass), data=mammals, family="binomial")
#runs a logistic regression assessing nlcdclass as a predictor for capture, with a binomial distribution 

summary.glm(m2)
#creates summary of the glm m2 including coefficients, estimate, standard error, z value, and p-value. information such as dispersion parameter, deviance, aic, and fisher scoring are also reported in the summary

#check assumptions of the model such as no influential outliers with leverage, no multicollinearity, independece of observations, and continuous predictors. 

m2test<-hoslem.test(m2$y, fitted(m2),g=10)
##run hosmer-lemeshow goodness of fit test for logistic regressions instead, takes the y column of the model, fits the model, and g is the number of groups

m2test

plot(residuals(m2, type="pearson"))
#plot the pearsons residuals as a way to see how accurate the prediction was, comparing the difference between observed and expected outcomes

hist(rstandard(m2, type="pearson"))
#standardize the pearsons residuals and then plot a histogram to see if the model is well-fitted or not a well-fitted model will have standardized pearsons residuals that fit a normal distribution

#I would then interpret the results of the pearson's residuals and standardized pearsons residuals and how these residuals fit into the overall fit of the model 

#### exercise 2 ####

fullmod<- glm(capture ~ plotID + sex + taxonID + lifeStage + pregnancyStatus + nlcdClass + recapture, family="binomial", data=mammals) #the rest of the full model script was cut off in the pdf instructions

#this runs a glm for capture and plotID with all potential predictor variables and lurking variables

fullmod%>% stepAIC(trace=FALSE)
#stepAIC function will run through an evaluate each of the potential predictors in a stepwise order producing AICs that can then be compared between the different model predictors

reducemod<- glm(formula=capture~recapture, family = "binomial",data=mammals)
#create a reduced model to test if any potential factors affect the probability of capture.

summary.glm(reducedmod)
#generates summary of the reduced model including coefficients, estimate, standard error, z value, and p-value. information such as dispersion parameter, deviance, aic, and fisher scoring are also reported in the summary

fullmod2<- glm(capture ~ plotID + sex + taxonID + lifeStage + pregnancyStatus + nlcdClass + recapture + fate + trapType + nativeStatusCoded, family="binomial", data=mammals)
#this runs a glm for capture and plotID with all potential predictor variables and lurking variables

#check assumptions of the model such as no influential outliers with leverage, no multicollinearity, independece of observations, and continuous predictors.

fullmod2%>% stepAIC(trace=TRUE)
#stepAIC function will run through an evaluate each of the potential predictors in a stepwise order producing AICs that can then be compared between the different model predictors

reducemod2<- glm(formula=capture~fate, family = "binomial",data=mammals)
#create a reduced model to test if any potential factors affect the probability of capture.

summary.glm(reducemod2)
#generates summary of the reduced model including coefficients, estimate, standard error, z value, and p-value. information such as dispersion parameter, deviance, aic, and fisher scoring are also reported in the summary

reducemod2test<-hoslem.test(reducemod2$y, fitted(reducemod2),g=10)
##run hosmer-lemeshow goodness of fit test for logistic regressions instead, takes the y column of the model, fits the model, and g is the number of groups

reducemod2test

plot(residuals(reducemod2, type="pearson"))
#plot the pearsons residuals as a way to see how accurate the prediction was, comparing the difference between observed and expected outcomes

hist(rstandard(reducemod2, type="pearson"))
#standardize the pearsons residuals and then plot a histogram to see if the model is well-fitted or not a well-fitted model will have standardized pearsons residuals that fit a normal distribution

#I would then interpret the results of the pearson's residuals and standardized pearsons residuals and how these residuals fit into the overall fit of the model. I would use these stepwise AIC model to draw conclusions on the factors that might influence when a trap will be disturbed but fail to catch an animal. I would use these models to determine if this instances of a trap being disturbed but fail to catch a animal as a random occurrence that won't bias the data. 