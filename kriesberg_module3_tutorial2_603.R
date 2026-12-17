#module 3 tutorial 2
#katie riesberg
#BIOL 603
#dr. hannah m. carroll
#2026-12-13

library(readxl)
library(ggplot2)
#install.packages("ggpubr")
library(ggpubr)
#install.packages("performance")
library(performance)

#### exercise 1 ####

data(rock)

plot(rock)
#create scatterplot to examine any potential linear relationships between variables

#it looks like there is a linear relationship between area and peri

chisq.test(rock$area, rock$peri)
#run chi sq to assess the independence of observation 

# Pearson's Chi-squared test
# 
# data:  rock$area and rock$peri
# X-squared = 2208, df = 2116, p-value
# = 0.08009

#with a p-value of 0.08 i fail to reject the null hypothesis of independence of observations

#check distribution of variables
hist(rock$area)
#follows a normal distribution does not need to be transformed

hist(rock$peri)
#appears to have a bimodal distribution, to my understanding bimodal data cannot be transformed to better fit a normal distribution
#hist(log(rock$peri))

#while my p-value is greater than the 0.5 cut off, the p-value and relationship between area and peri appears to be most similar to a linear relationship

mod1<-lm(peri~area,data=rock)
#create linear model examining area and peri

mod1
# Call:
#   lm(formula = peri ~ area, data = rock)
# 
# Coefficients:
#(Intercept)         area  
# -471.4358       0.4388  

summary(mod1)
#run summary of model and analyze output values

# Call:
#   lm(formula = peri ~ area, data = rock)
# 
# Residuals:
#   Min      1Q  Median      3Q     Max 
# -2306.8  -502.3   122.5   564.5  1291.9 

#while the median is not close to 0, the 1Q and 3Q are approximately reciprocal, the min and max however are not
# 
# Coefficients:
#               Estimate Std. Error t value Pr(>|t|)    
# (Intercept) -471.43579  342.77487  -1.375    0.176    
# area           0.43875    0.04473   9.808 7.51e-13 ***
#   ---
#   Signif. codes:  
#   0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#the intercept standard error is pretty large suggesting that a linear model may not be the best fit for the data. 

#the t-value is negative suggesting there is a negative relationship between the predictor and response variable

#the p-value for the intercept is not significant, but the area had a significant p-value 

# 
# Residual standard error: 823.1 on 46 degrees of freedom

#the residual standard error is very high, suggesting that this model may not be a good fit

# Multiple R-squared:  0.6765,	Adjusted R-squared:  0.6695

#only 67% of the variance in the response is explained by the predictor

# F-statistic:  96.2 on 1 and 46 DF,  p-value: 7.506e-13

#the p-value is < 0.05 suggesting that the linear model is statistically significant 

#plot diagnostics for the models
plot(mod1)

#residuals vs fitted
#points are not randomly scattered around 0, and displays a directionality of residuals suggesting this model is not a good fit.

#q-q residuals
#points do not fall along the theoretical q-q normality line, providing evidence of a non-normal distribution

#scale-location
#the assumption of homoscedasticity of residuals is not being met in the scale-location plot as the points do not form a flat line indicating that there is evidence of heteroscedasticity in the residuals.

#residuals vs leverage 
#while there are no points that fall outside of cook's distance, points 48 and 36 have some leverage and could be influencing the model coefficients

#Evaluate the model against the assumptions of linear regression. Are all assumptions met?

#this model does not meet the necessary assumptions of a linear regression such as normality and homoscedasticity

#### foraminifera excercise 2 ####

forams<- read_excel("foramdata.xlsx")
#load in dataset 

str(forams)
#check structure of data 

#visualize data 
ggplot(data=forams, aes(x= Habitat, y= `Temp 10^6/TK^2`, fill=Ocean))+
  geom_boxplot()+
  scale_fill_viridis_d(option="mako", alpha = 0.7)+
  theme_bw()
#displays boxplots of the different habitats for the forams with the temperature, broken up by the different sampling locations

#test for interactions between variables
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Salinity, response = `Temp 10^6/TK^2`)})
#from the interaction plot it appears that there is an interaction between foraminifera habitat and salinity which impacts the response variable of temp

#depth, temp, ocean
ggplot(data=forams, aes(x= Depth, y= `Temp 10^6/TK^2`, fill=Ocean))+
  geom_boxplot()+
  scale_fill_viridis_d(option="mako", alpha = 0.7)+
  theme_bw()

with(forams,{interaction.plot(x.factor=Depth, trace.factor = Salinity, response = `Temp 10^6/TK^2`)})
#does not appear to have an interaction

#symbionts, temp, ocean
ggplot(data=forams, aes(x= Symbionts, y= `Temp 10^6/TK^2`, fill=Ocean))+
  geom_boxplot()+
  scale_fill_viridis_d(option="mako", alpha = 0.7)+
  theme_bw()

with(forams,{interaction.plot(x.factor=Symbionts, trace.factor = Salinity, response = `Temp 10^6/TK^2`)})
#there appears to be some sort of interaction between symbiont presence in foraminifera and salinity, which impacts the response variable of temp

#carbstat, temp, ocean
ggplot(data=forams, aes(x= Carbsat, y= `Temp 10^6/TK^2`, fill=Ocean))+
  geom_boxplot()+
  scale_fill_viridis_d(option="mako", alpha = 0.7)+
  theme_bw()

with(forams,{interaction.plot(x.factor=Carbsat, trace.factor = Salinity, response = `Temp 10^6/TK^2`)})
#does not appear to have an interaction

#d47, temp, ocean
ggplot(data=forams, aes(x= D47ICDES, y= `Temp 10^6/TK^2`, fill=Ocean))+
  geom_boxplot()+
  scale_fill_viridis_d(option="mako", alpha = 0.7)+
  theme_bw()

with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Salinity, response = `Temp 10^6/TK^2`)})
#does not appear to have an interaction

#symbionts, depth, temp
with(forams,{interaction.plot(x.factor=Symbionts, trace.factor = Depth, response = `Temp 10^6/TK^2`)})
#there appears to be an interaction between the presence or absence of symbionts and depth, on the response variable of temp

#carbsat, depth, temp
with(forams,{interaction.plot(x.factor=Carbsat, trace.factor = Depth, response = `Temp 10^6/TK^2`)})
#does not appear to have an interaction

#habitat, depth, temp
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Depth, response = `Temp 10^6/TK^2`)})
#there appears to be an interaction between the foraminifera habitat and depth on the temperature response variable

#d47, depth, temp
with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Depth, response = `Temp 10^6/TK^2`)})
#does not appear to have an interaction

#symbionts, carbsat, temp
with(forams,{interaction.plot(x.factor=Carbsat, trace.factor = Symbionts, response = `Temp 10^6/TK^2`)})
#there might be an interaction between the carbon sat and the presence of symbionts in foraminifera on temp

#habitat, symbionts, temp
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Symbionts, response = `Temp 10^6/TK^2`)})
#there is an interaction between the foraminifera habitat and precense of symbionts on temp.

#D47, symbionts. temp
with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Symbionts, response = `Temp 10^6/TK^2`)})
#there could be an interaction between D47ICDES and presence of symbionts of foraminifera on temp

#ocean, dataset, temp
with(forams,{interaction.plot(x.factor=Ocean, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there appears to be an interaction between ocean and dataset on the temp

#depth, dataset, temp
with(forams,{interaction.plot(x.factor=Depth, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there could be an interaction between depth and dataset on temp

#symbionts, dataset, temp
with(forams,{interaction.plot(x.factor=Symbionts, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there does not appear to be an interaction between dataset and symbionts on the temp

#salinity, dataset, temp
with(forams,{interaction.plot(x.factor=Salinity, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there could be an interaction between salinity and datset on temp

#carbsat, dataset, temp
with(forams,{interaction.plot(x.factor=Carbsat, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there could be an interaction between salinity and datset on temp

#habitat, dataset, temp
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there does not appear to be an interaction between foraminifera habitat and dataset on the temp

#d47, dataset, temp
with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Dataset, response = `Temp 10^6/TK^2`)})
#there could be an interaction between d47 and dataset on temp

#depth, ocean, temp
with(forams,{interaction.plot(x.factor=Depth, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there could be an interaction between ocean and depth on the temp

#symbionts, ocean, temp
with(forams,{interaction.plot(x.factor=Symbionts, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there appears to be an interaction between the presence of symbionts in foraminifera and ocean on the temp

#salinity, ocean, temp
with(forams,{interaction.plot(x.factor=Salinity, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there could be an interaction between the salinity and sampled ocean on the temp response variable

#carbsat, ocean, temp
with(forams,{interaction.plot(x.factor=Carbsat, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there could be an interaction between carbsat and ocean on temp

#habitat, ocean, temp
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there is an interaction between foraminifera habitat and ocean on the temp

#d47, ocean, temp
with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Ocean, response = `Temp 10^6/TK^2`)})
#there could be an interaction between d47 and ocean on the temp

#hab, carbsat, temp
with(forams,{interaction.plot(x.factor=Habitat, trace.factor = Carbsat, response = `Temp 10^6/TK^2`)})
#there is an interaction between foraminifera habitat and carbsat on temp

#d47,habitat, temp
with(forams,{interaction.plot(x.factor=D47ICDES, trace.factor = Habitat, response = `Temp 10^6/TK^2`)})
#there could be an interaction between d47 and habitat on the temp

ggplot(data=forams, aes(x=D47ICDES, y=`Temp 10^6/TK^2`))+
  geom_point(alpha=0.3)+
  geom_smooth(method="lm")+
  stat_cor(label.x=0.55, label.y=13.35)+
  stat_regline_equation(label.x=0.55, label.y=13.15)+
  theme_bw()

#### excercise 3 ####
addmod<-lm(`Temp 10^6/TK^2`~D47ICDES+ Dataset*Ocean + Dataset*Symbionts + Dataset*Salinity + Ocean*Symbionts + Ocean*Habitat + Depth*Symbionts + Depth*Habitat + Symbionts*Salinity + Symbionts*Carbsat + Symbionts*Habitat+ Salinity*Habitat + Habitat*Carbsat, data=forams)
#creates a multivariate additive model with all possible predictors included

plot(addmod)
#plot model diagnostics and interpret

#residuals vs fitted
#points appear to be scattered around zero, however the red line suggests that there may be some directionality of residuals

#q-q residuals
#points do not follow the theoretical q-q line of normality 1:1 suggesting that there may be a non-normal distribution

#scale-location
#scale location line is close to being flat, however the line is not completely flat suggesting that there may be evidence of some heteroscedasticity.

#residuals vs leverage 
#using cook's distance there are several points that fall outside cook's distance and therefore have leverage on the model coefficients

check_collinearity(addmod)
#check the collinearity of the additive model

# Low Correlation
# 
# Term      VIF           VIF 95% CI adj. VIF Tolerance Tolerance 95% CI
# D47ICDES 3.91 [    2.64,     3.80]     1.98      0.26     [0.26, 0.38]
# 
# Moderate Correlation
# 
# Term      VIF           VIF 95% CI adj. VIF Tolerance
# Dataset:Ocean 2.45e+11 [1.72e+11, 2.50e+11]     2.98  4.09e-12
# Dataset:Symbionts  9539.53 [ 6434.73,  9407.75]     3.14  1.05e-04
# Tolerance 95% CI
# [0.00, 0.00]
# [0.00, 0.00]
# 
# High Correlation
# 
# Term      VIF           VIF 95% CI adj. VIF Tolerance
# Dataset 1.33e+20 [     Inf,      Inf]   102.87  7.54e-21
# Ocean 5.28e+06 [3.58e+06, 5.23e+06]     4.70  1.89e-07
# Symbionts 11513.50 [ 7646.02, 11208.95]   107.30  8.69e-05
# Salinity   129.88 [   86.26,   126.45]    11.40  7.70e-03
# Habitat 18117.08 [12031.39, 17637.85]   134.60  5.52e-05
# Depth    15.17 [   10.09,    14.78]     3.90      0.07
# Carbsat    34.60 [   22.99,    33.70]     5.88      0.03
# Dataset:Salinity 1.73e+20 [     Inf,      Inf]   105.62  5.79e-21
# Ocean:Symbionts 91464.88 [61695.95, 90201.23]     4.17  1.09e-05
# Ocean:Habitat   544.33 [  363.39,   532.24]     4.83  1.84e-03
# Symbionts:Depth    37.01 [   24.59,    36.04]     6.08      0.03
# Habitat:Depth    45.18 [   30.02,    44.00]     6.72      0.02
# Symbionts:Salinity 12378.23 [ 8220.28, 12050.81]   111.26  8.08e-05
# Symbionts:Carbsat    52.30 [   34.74,    50.92]     7.23      0.02
# Salinity:Habitat 18555.63 [12322.63, 18064.80]   136.22  5.39e-05
# Habitat:Carbsat    72.84 [   48.39,    70.93]     8.53      0.01
# Tolerance 95% CI
# [0.00, 0.00]
# [0.00, 0.00]
# [0.00, 0.00]
# [0.01, 0.01]
# [0.00, 0.00]
# [0.07, 0.10]
# [0.03, 0.04]
# [0.00, 0.00]
# [0.00, 0.00]
# [0.00, 0.00]
# [0.03, 0.04]
# [0.02, 0.03]
# [0.00, 0.00]
# [0.02, 0.03]
# [0.00, 0.00]
# [0.01, 0.02]

#Which, if any, variables, show signs of medium or high collinearity?

#variables with medium collinearity include: dataset:ocean and dataset: symbionts

#variables with high collinearity include: dataset, ocean, symbionts, salinity, habitat, depth, carbsat, dataset:salinity, ocean:symbionts, ocean: habitat, symbionts:depth, habitat:depth, symbionts:salinity, symbionts:carbsat, salinity:habitat, and habitat:carbsat

addmod2<-lm(`Temp 10^6/TK^2`~D47ICDES+ Dataset*Ocean + Dataset*Symbionts, data=forams)
#run additive model removing high collinearity variables from the formula

plot(addmod2)
#run model diagnostics

#residuals vs fitted
#points are still clumping around zero, however the red line would suggest that there is still some evidence of directionality of residuals

#q-q residuals
#center points follow the theoretical q-q line however tails do not, meaning there is still evidence of non-normal distribution

#scale-location
#while position of points is dispersed the red line is not flat, suggesting that there is still some evidence of heteroscedasticity

#residuals vs leverage
#most points fall within cook's distance, however there are still two points that fall outside of cook's distance that have leverage over model coefficents and a couple other points that are close to having leverage.

#Have model diagnostics improved? Which diagnostics and what changed?

#model diagnostics do not appear to have visually improved. in the residual vs fitted plot the first additive model was closer to having a flat residual line than the new additive model that removed high collinearity variables. In the q-q residuals the first additive model had more points that followed the 1:1 theoretical q-q residuals line of normality, although this plot also had more sharp tails than the additive model with the high collinearity variables removed. the scale-location plot in the first additive model was closer to being flat than the new additive model with the high collinearity variables removed. the residuals vs leverage plots are similar between the two models but the first additive model had four observations with leverge and the new model without the high collinearity variables only had two observations with leverage. 

#### excercise 4 ####
fullmod<- lm(`Temp 10^6/TK^2`~D47ICDES + Habitat*Carbsat + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Carbsat + Symbionts*Depth + Habitat*Depth, data=forams)

plot(fullmod)
#plot model diagnostics

rm1<-lm(`Temp 10^6/TK^2`~D47ICDES + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Carbsat + Symbionts*Depth + Habitat*Depth, data=forams)

plot(rm1)
#plot model diagnostics 

#residuals vs fitted plots look quite similar between the full model and the new model with habitat*carbsat removed. the q-q residual plots also look quite similar with both very closely following the 1:1 theoretical q-q line of normality. scale-location plots also loo similar between the full model and the new model with habitat*carbsat removed. Both residuals vs leverage plots have points that fall within cook's distance and both have points that could have leverage. What differs between the two models is which points might have leverage in the full model 118, 221, and 259 are points that could have leverage. in rm1 118,259, and 132 are the points that could have leverage.

anova(fullmod,rm1)
#run an anova to compare the two models 

# Analysis of Variance Table
# 
# Model 1: `Temp 10^6/TK^2` ~ D47ICDES + Habitat * Carbsat + Dataset * Depth + 
#   Dataset * Symbionts + Dataset * Salinity + Habitat * Salinity + 
#   Symbionts * Carbsat + Symbionts * Depth + Habitat * Depth
# Model 2: `Temp 10^6/TK^2` ~ D47ICDES + Dataset * Depth + Dataset * Symbionts + 
#   Dataset * Salinity + Habitat * Salinity + Symbionts * Carbsat + 
#   Symbionts * Depth + Habitat * Depth
# Res.Df    RSS Df  Sum of Sq     F Pr(>F)
# 1    229 17.775                           
# 2    230 17.781 -1 -0.0055106 0.071 0.7901

#based on the p-value > 0.05 these models are not statistically different

rm2<-lm(`Temp 10^6/TK^2`~D47ICDES + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Depth + Habitat*Depth, data=forams)
#removing symbionts*carbsat 

plot(rm2)
#run model diagnostics

#the residuals vs fitted plot for rm2 appears to be a much better fit than the full model and rm1. Points are scattered randomly around 0 and this plot appear to have less directionality of residuals than the previous models. q-q residuals plot appears to be similar to prvious q-q plots however points appear to be more condensed on the q-q line in this model. scale-location plots for rm2 appear to have an increase in heteroscedasticity compared to the full model and rm1. the residuals vs leverage output is similar to rm1 with the same points being identified as potentially having leverage 118,259, and 132.

anova(rm1,rm2)
#comparing rm1 and rm2 to see if there is a significant difference in model

# Analysis of Variance Table
# 
# Model 1: `Temp 10^6/TK^2` ~ D47ICDES + Dataset * Depth + Dataset * Symbionts + 
#   Dataset * Salinity + Habitat * Salinity + Symbionts * Carbsat + 
#   Symbionts * Depth + Habitat * Depth
# Model 2: `Temp 10^6/TK^2` ~ D47ICDES + Dataset * Depth + Dataset * Symbionts + 
#   Dataset * Salinity + Habitat * Salinity + Symbionts * Depth + 
#   Habitat * Depth
# Res.Df    RSS Df Sum of Sq    F   Pr(>F)   
# 1    230 17.781                              
# 2    232 18.520 -2  -0.73907 4.78 0.009248 **
#   ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#from the p-value produced by the anova table there is a significant difference between rm1 and rm2.

rm3<- lm(`Temp 10^6/TK^2`~D47ICDES + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Depth + Habitat*Depth, data=forams)

rm4<- lm(`Temp 10^6/TK^2`~D47ICDES + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Habitat*Depth, data=forams)

anova(rm3, rm4)
# Analysis of Variance Table
# 
# Model 1: `Temp 10^6/TK^2` ~ D47ICDES + Dataset * Depth + Dataset * Symbionts + 
#   Dataset * Salinity + Habitat * Salinity + Symbionts * Depth + 
#   Habitat * Depth
# Model 2: `Temp 10^6/TK^2` ~ D47ICDES + Dataset * Depth + Dataset * Symbionts + 
#   Dataset * Salinity + Habitat * Salinity + Habitat * Depth
# Res.Df    RSS Df Sum of Sq      F Pr(>F)  
# 1    232 18.520                             
# 2    233 18.798 -1  -0.27775 3.4793 0.0634 .
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#there is not a significant difference  between rm3 and rm4

plot(rm4)

hist(rm4$residuals)
shapiro.test(rm4$residuals)
# Shapiro-Wilk normality test
# 
# data:  rm4$residuals
# W = 0.97647, p-value = 0.0002675

fullmod2<- lm(`Temp 10^6/TK^2`~D47ICDES + Habitat*Carbsat + Dataset*Depth + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Carbsat + Symbionts*Depth + Habitat*Depth, data=forams)

fm2step<-step(fullmod2)
# start:  AIC=-635.54
# `Temp 10^6/TK^2` ~ D47ICDES + Habitat * Carbsat + Dataset * Depth + 
#   Dataset * Symbionts + Dataset * Salinity + Habitat * Salinity + 
#   Symbionts * Carbsat + Symbionts * Depth + Habitat * Depth
# 
# Df Sum of Sq    RSS     AIC
# - Habitat:Carbsat    1    0.0055 17.781 -637.46
# - Carbsat:Symbionts  1    0.1034 17.879 -636.04
# <none>                           17.775 -635.54
# - Dataset:Salinity   5    0.7423 18.518 -634.91
# - Dataset:Depth      5    0.9669 18.742 -631.77
# - Depth:Symbionts    1    0.4576 18.233 -630.94
# - Dataset:Symbionts  4    1.2066 18.982 -626.47
# - Habitat:Salinity   1    0.8505 18.626 -625.39
# - Habitat:Depth      1    1.8076 19.583 -612.36
# - D47ICDES           1    9.1074 26.883 -529.99
# 
# Step:  AIC=-637.46
# `Temp 10^6/TK^2` ~ D47ICDES + Habitat + Carbsat + Dataset + Depth + 
#   Symbionts + Salinity + Dataset:Depth + Dataset:Symbionts + 
#   Dataset:Salinity + Habitat:Salinity + Carbsat:Symbionts + 
#   Depth:Symbionts + Habitat:Depth
# 
# Df Sum of Sq    RSS     AIC
# - Carbsat:Symbionts  1    0.1202 17.901 -637.71
# <none>                           17.781 -637.46
# - Dataset:Salinity   5    0.8461 18.627 -635.38
# - Dataset:Depth      5    0.9789 18.760 -633.53
# - Depth:Symbionts    1    0.4748 18.256 -632.61
# - Dataset:Symbionts  4    1.2086 18.989 -628.37
# - Habitat:Salinity   1    0.8469 18.628 -627.37
# - Habitat:Depth      1    2.7054 20.486 -602.64
# - D47ICDES           1    9.1555 26.936 -531.47
# 
# Step:  AIC=-637.71
# `Temp 10^6/TK^2` ~ D47ICDES + Habitat + Carbsat + Dataset + Depth + 
#   Symbionts + Salinity + Dataset:Depth + Dataset:Symbionts + 
#   Dataset:Salinity + Habitat:Salinity + Depth:Symbionts + Habitat:Depth
# 
# Df Sum of Sq    RSS     AIC
# <none>                           17.901 -637.71
# - Dataset:Salinity   5    0.8452 18.746 -635.72
# - Depth:Symbionts    1    0.3546 18.256 -634.61
# - Dataset:Depth      5    1.0496 18.951 -632.90
# - Carbsat            1    0.6189 18.520 -630.88
# - Dataset:Symbionts  4    1.2491 19.150 -628.18
# - Habitat:Salinity   1    1.0380 18.939 -625.06
# - Habitat:Depth      1    2.6405 20.542 -603.94
# - D47ICDES           1    9.0368 26.938 -533.46

fm2step$anova
#                 Step Df    Deviance Resid. Df Resid. Dev       AIC
# 1                     NA          NA       229   17.77543 -635.5448
# 2   - Habitat:Carbsat  1 0.005510635       230   17.78094 -637.4642
# 3 - Carbsat:Symbionts  1 0.120213929       231   17.90115 -637.7123

check_collinearity(rm4)
#checking collinearity of rm4

# Low Correlation
# 
# Term  VIF           VIF 95% CI adj. VIF Tolerance Tolerance 95% CI
# D47ICDES 2.73 [    2.08,     2.90]     1.65      0.37     [0.34, 0.48]
# 
# Moderate Correlation
# 
# Term      VIF           VIF 95% CI adj. VIF Tolerance Tolerance 95% CI
# Dataset:Depth 67640.13 [51292.89, 73525.62]     3.04  1.48e-05     [0.00, 0.00]
# Dataset:Symbionts   850.31 [  641.84,   920.74]     2.32  1.18e-03     [0.00, 0.00]
# 
# High Correlation
# 
# Term      VIF           VIF 95% CI adj. VIF Tolerance Tolerance 95% CI
# Dataset 1.45e+18 [     Inf,      Inf]    65.47  6.91e-19     [0.00, 0.00]
# Depth    50.11 [   37.31,    53.64]     7.08      0.02     [0.02, 0.03]
# Symbionts    31.69 [   23.60,    33.92]     5.63      0.03     [0.03, 0.04]
# Salinity    51.94 [   38.67,    55.59]     7.21      0.02     [0.02, 0.03]
# Habitat  7378.12 [ 5491.73,  7896.36]    85.90  1.36e-04     [0.00, 0.00]
# Dataset:Salinity 1.62e+18 [     Inf,      Inf]    66.20  6.18e-19     [0.00, 0.00]
# Salinity:Habitat  7287.81 [ 5424.50,  7799.70]    85.37  1.37e-04     [0.00, 0.00]
# Depth:Habitat    10.82 [    8.07,    11.58]     3.29      0.09     [0.09, 0.12]

rm5<- lm(`Temp 10^6/TK^2`~D47ICDES + Dataset*Depth + Dataset*Symbionts + Habitat*Salinity + Habitat*Depth, data=forams)

check_collinearity(rm5)
#check collinearity of new model rm5

# Low Correlation
# 
# Term    VIF          VIF 95% CI adj. VIF
# D47ICDES   2.67 [   2.08,     2.89]     1.63
# Salinity   4.36 [   3.36,     4.75]     2.09
# Dataset:Symbionts 376.09 [ 290.47,   415.12]     2.10
# Tolerance Tolerance 95% CI
# 0.37     [0.35, 0.48]
# 0.23     [0.21, 0.30]
# 2.66e-03     [0.00, 0.00]
# 
# Moderate Correlation
# 
# Term      VIF          VIF 95% CI adj. VIF
# Dataset  9568.13 [7423.27, 10601.15]     2.50
# Dataset:Depth 10261.54 [7961.24, 11369.41]     2.52
# Depth:Habitat     9.43 [   7.21,    10.30]     3.07
# Tolerance Tolerance 95% CI
# 1.05e-04     [0.00, 0.00]
# 9.75e-05     [0.00, 0.00]
# 0.11     [0.10, 0.14]
# 
# High Correlation
# 
# Term     VIF          VIF 95% CI adj. VIF
# Depth   26.26 [  20.02,    28.66]     5.12
# Symbionts   16.54 [  12.62,    18.06]     4.07
# Habitat 2861.86 [2180.24,  3122.89]    53.50
# Habitat:Salinity 2824.86 [2152.05,  3082.50]    53.15
# Tolerance Tolerance 95% CI
# 0.04     [0.03, 0.05]
# 0.06     [0.06, 0.08]
# 3.49e-04     [0.00, 0.00]
# 3.54e-04     [0.00, 0.00]

AIC(rm4)
#[1] 110.8425
AIC(rm5)
#[1] 112.9783

#check aic of models and compared. based off of aic rm4 is still the better model

#### exercise 5 ####
check_collinearity(rm4)

#which interaction term should be eliminated next, based on the VIF?

#the dataset interactive term should be removed next for having the second highest VIF

rm6<- lm(`Temp 10^6/TK^2`~D47ICDES + Habitat*Carbsat + Habitat*Salinity + Symbionts*Carbsat + Symbionts*Depth + Habitat*Depth, data=forams)
#removing all interactive variables with dataset as part of the interaction

AIC(rm4)
#110.8425

AIC(rm6)
#143.9532

#AIC for rm6 is higher than AIC of rm4 suggesting that rm4 is still the better fitting model

check_collinearity(rm4)

rm7<- lm(`Temp 10^6/TK^2`~D47ICDES + Habitat*Carbsat  + Dataset*Symbionts + Dataset*Salinity + Habitat*Salinity + Symbionts*Carbsat + Symbionts*Depth + Habitat*Depth, data=forams)

check_collinearity(rm7)

AIC(rm4)
#110.8425

AIC(rm7)
#108.0751

plot(rm4)
plot(rm7)
#model diagnostics

#residuals are scattered around zero, red residual line appears similar between rm4 and rm7, it appears that rm4 may have the more flat red line for the residuals vs fitted plot showing that there is still some directionality to the residuals. q-q residuals appear similar between rm7 and rm4, with rm7 q-q residuals following the 1:1 theoretical q-q line of normality more than rm4, there is still some non-normal data in this model. scale-location still shows that there is some heteroscedasticity in the data. the residuals vs leverage plots differ the most between rm7 and rm4. in rm4 there were some points that were incredibly close to cook's distance and some that were still identified as potentially having leverage like 259,118, and 132 in rm7 residuals vs leverage there are not any points that are close to cook's distance but points identified that may have leverage include 118 still, 221, and 245.

#i know that there are still several variables that have a high collinearity in this model, but the AIC is lower than rm4 and at this point i'm just going for completion over perfection. thanks!