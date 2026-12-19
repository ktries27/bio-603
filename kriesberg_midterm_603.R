#midterm
#katie riesberg
#BIOL 603
#dr. hannah m. carroll
#2026-12-17

library(ggplot2)
library(dplyr)
library(ResourceSelection)


tick<-read.csv("Midterm_data.csv")
#load in data set 

str(tick)
#checking data structure

# 'data.frame':	169 obs. of  29 variables:
#   $ uid                    : chr  "06427e55-27a1-45b6-b03f-59da16ac7d3c" "0a177773-2631-4689-b878-fb5cb1d9db4f" "0a6b23bd-c532-49f9-80cd-bb82f7063c1b" "19c7732f-1f83-4815-a686-2f8bceb63a97" ...
# $ namedLocation          : chr  "LENO_042.tickPlot.tck" "LENO_003.tickPlot.tck" "LENO_023.tickPlot.tck" "LENO_004.tickPlot.tck" ...
# $ domainID               : chr  "D08" "D08" "D08" "D08" ...
# $ siteID                 : chr  "LENO" "LENO" "LENO" "LENO" ...
# $ plotID                 : chr  "LENO_042" "LENO_003" "LENO_023" "LENO_004" ...
# $ plotType               : chr  "distributed" "distributed" "distributed" "distributed" ...
# $ nlcdClass              : chr  "woodyWetlands" "decdiuousForest" "decdiuousForest" "woodyWetlands" ...
# $ decimalLatitude        : num  31.8 31.8 31.8 31.8 31.8 ...
# $ decimalLongitude       : num  -88.2 -88.2 -88.2 -88.2 -88.2 ...
# $ geodeticDatum          : chr  "WGS84" "WGS84" "WGS84" "WGS84" ...
# $ coordinateUncertainty  : num  20.2 20.2 20.1 20.2 20.2 20.2 20.2 20.2 20.2 20.2 ...
# $ elevation              : num  15 13.2 11.3 12.6 15 12.6 12.6 13.2 15 15 ...
# $ elevationUncertainty   : num  0.3 0.3 0.2 0.2 0.3 0.2 0.2 0.3 0.3 0.3 ...
# $ samplingImpractical    : logi  NA NA NA NA NA NA ...
# $ biophysicalCriteria    : logi  NA NA NA NA NA NA ...
# $ collectDate            : chr  "2016-11-01T21:29Z" "2018-08-06T15:47Z" "2016-05-31T18:49Z" "2018-10-01T17:12Z" ...
# $ eventID                : chr  "LENO.2016.44" "LENO.2018.32" "LENO.2016.22" "LENO.2018.40" ...
# $ sampleID               : chr  "" "" "" "" ...
# $ sampleCode             : chr  "" "" "" "" ...
# $ samplingMethod         : chr  "drag and flag" "drag" "drag" "drag and flag" ...
# $ totalSampledArea       : int  160 154 155 80 115 120 80 155 135 95 ...
# $ targetTaxaPresent      : chr  "N" "N" "N" "N" ...
# $ adultCount             : int  0 0 0 0 0 0 NA NA 0 0 ...
# $ nymphCount             : int  0 0 0 0 0 0 NA NA 0 0 ...
# $ larvaCount             : int  0 0 0 0 0 0 NA NA 0 0 ...
# $ sampleCondition        : chr  "No known compromise" "" "No known compromise" "" ...
# $ samplingProtocolVersion: chr  "NEON.DOC.014045vG" "NEON.DOC.014045vJ" "NEON.DOC.014045vG" "NEON.DOC.014045vJ" ...
# $ measuredBy             : chr  "rvalentine@field-ops.org" "rvalentine@battelleecology.org" "BGibson@field-ops.org" "hwhatley@battelleecology.org" ...
# $ remarks                : chr  "" "" "" "Area excluded due to moisture" ...

#some of these columns can be removed, as they crowd up the dataframe

unique(tick$plotType)
#only one plot type "distributed"

unique(tick$nlcdClass)
# [1] "woodyWetlands"    "decdiuousForest"  "woodywetlands"    "deciduousForest" 
# [5] "Woody Wetlands"   "decidousForest"   "Deciduous orest"  "Decdiuous Forest"

#spelling varies in data entry needed to combine the nlcd class so that there is only woody wetlands and deciduous forest 

grepl(pattern="woo", x=tick$nlcdClass, ignore.case=TRUE)
#runs a pattern matching function going through nlcd class column for any character strings that may closely match "woo" character string, ignoring case and returns TRUE or FALSE as output in the console

grepl(pattern="dec", x=tick$nlcdClass, ignore.case=TRUE)
#runs a pattern matching function going through nlcd class column for any character strings that may closely match "dec" character string, ignoring case and returns TRUE or FALSE as output in the console

pattern_woody<- grepl(pattern = "woo",x=tick$nlcdClass, ignore.case=TRUE)
#creates a logical values table for character strings that are not similar to woo to be FALSE and character string similar to woo to be recorded as TRUE

pattern_decid<- grepl(pattern = "dec",x=tick$nlcdClass, ignore.case=TRUE)
#creates a logical values table for character strings that are not similar to dec to be FALSE and character string similar to dec to be recorded as TRUE

ifelse(pattern_woody == TRUE, "woodywetlands", NA)
#takes the logical values table containing TRUE and FALSE values, TRUE values become ETH-1 and FALSE values become NA.

ifelse(pattern_decid == TRUE, "deciduousforest", NA)
#takes the logical values table containing TRUE and FALSE values, TRUE values become deciduousforest and FALSE values become NA.

ifelse(pattern_woody, "woodywetlands",
       ifelse(pattern_decid,"deciduousforest",NA))
#if pattern_woody returns true value it will be come woodywetlands, if it returns false it is ran through pattern_decid, if pattern_decid returns true it becomes deciduousforet, if it returns false it becomes na.

tick$new_name<-tick$nlcdClass
#create new column in tick data frame that is identical to nlcd class column

tick<-tick%>%
  mutate(
    new_name = if_else(
      pattern_woody == TRUE, "woodywetlands",
      if_else(pattern_decid == TRUE, "deciduousforest",NA)
    )
  )

#takes tick data and selects nlcd column, then mutate creates new name column, where if the logical value in pattern_woody is TRUE it is assigned woodywetland in the new_name column, if the logical value in pattern_decid is FALSE it is assigned an NA value

unique(tick$new_name)
#checking that there should only be two unique character strings

#[1] "woodywetlands"   "deciduousforest"


unique(tick$targetTaxaPresent)
#[1] "N"   "n"   "No"  "no"  "Y"   "y"   "Yes" "yes"

#need to combine these so they all are either N or Y and can be logical structure

pattern_n<- grepl(pattern = "n",x=tick$targetTaxaPresent, ignore.case=TRUE)
#creates a logical values table for character strings that are not similar to n to be FALSE and character string similar to n to be recorded as TRUE, this will be repeated for pattern_y

pattern_y<- grepl(pattern = "y",x=tick$targetTaxaPresent, ignore.case=TRUE)
#creates a logical values table for character strings that are not similar to y to be FALSE and character string similar to y to be recorded as TRUE

tick$new_targettaxapres<-tick$targetTaxaPresent
#create new column for the transformed N/Y target taxa present column

tick<-tick%>%
  mutate(
    new_targettaxapres = if_else(
      pattern_n == TRUE, "n",
      if_else(pattern_y == TRUE, "y",NA)
    )
  )
##takes tick data and selects target taxa present column, then mutate creates new_targettaxapres column, where if the logical value in pattern_n is TRUE it is assigned n in the new_targettaxapres column, if the logical value in pattern_y is FALSE it is assigned an NA value

#exploratory data visualization 
hist(tick$elevation, breaks=100)
#looks like there might be some outlier elevation numbers that may need to be removed. increased number of bins and once outliers are removed elevation could have a normal distribution

hist(tick$totalSampledArea)
#non-normal distribution of total sampled ares, favoring larger sampled areas. heavy left-skew meaning that transforming this data may be challenging.

hist(tick$adultCount)
#adult ticks were not found frequently based on count data, non-normal distribution most likely bi-modal distribution

hist(tick$nymphCount,breaks=100)
#some outliers in nymph count data greater than 50, most counts were below 10. increased number of bins and data could have a normal distribution however the data is heavily right skewed. with a right-skew it does make it easier to transform the data 

hist(tick$larvaCount)
#some outliers in larva count, most larva counts were below 100. non-normal data distribution with a heavy right skew

#### summary statistics ####
tick%>%
  summarize(
    Mean_elev = mean(elevation),
    Median_elev = median(elevation),
    Min_elev = min(elevation),
    Max_elev = max(elevation),
    N_Obs = n()
  )

# Mean_elev Median_elev Min_elev Max_elev N_Obs
# 1   15.3568        13.2     11.3      126   169

#looks like there are some outlier elevation entries based off of histogram and max elevation for summarize table

tick%>%
  summarize(
    Mean_area = mean(totalSampledArea),
    Median_area = median(totalSampledArea),
    Min_area = min(totalSampledArea),
    Max_area = max(totalSampledArea),
    N_Obs = n()
  )

# Mean_area Median_area Min_area Max_area N_Obs
# 1  149.4615         160       80      165   169

tick%>%
  summarize(
    Mean = mean(adultCount, na.rm=TRUE),
    Median = median(adultCount, na.rm=TRUE),
    Min= min(adultCount, na.rm=TRUE),
    Max = max(adultCount, na.rm=TRUE),
    N_Obs = n()
  )

# Mean Median Min Max N_Obs
# 1 0.0794702      0   0   1   169

tick%>%
  summarize(
    Mean = mean(nymphCount, na.rm=TRUE),
    Median = median(nymphCount, na.rm=TRUE),
    Min= min(nymphCount, na.rm=TRUE),
    Max = max(nymphCount, na.rm=TRUE),
    N_Obs = n()
  )

# Mean Median Min Max N_Obs
# 1 1.437086      0   0  51   169

tick%>%
  summarize(
    Mean = mean(larvaCount, na.rm=TRUE),
    Median = median(larvaCount, na.rm=TRUE),
    Min= min(larvaCount, na.rm=TRUE),
    Max = max(larvaCount, na.rm=TRUE),
    N_Obs = n()
  )

# Mean Median Min Max N_Obs
# 1 17.35762      0   0 679   169

tick<-tick%>%
  select(-c(uid, domainID, siteID,nlcdClass,samplingImpractical,biophysicalCriteria,targetTaxaPresent,sampleCondition,samplingProtocolVersion,measuredBy))
#removes unnecessary columns that do not help with analysis 

tick<-tick%>%
  select(-c(remarks,sampleCode,eventID,plotType))
#removes more unnecessary columns

tick$collectDate<-as.POSIXct(tick$collectDate)
#converts collection date to posix format

tick$samplingMethod<-as.factor(tick$samplingMethod)
tick$new_name<-as.factor(tick$new_name)
tick$new_targettaxapres<-as.factor(tick$new_targettaxapres)
#convert these to factors

#more data visualization
ggplot(data=tick %>%
         filter(new_name == "woodywetlands"),
       aes(x=adultCount))+
  geom_histogram()

#woodywetlands saw very little counts of adult ticks

ggplot(data=tick %>%
         filter(new_name == "woodywetlands"),
       aes(x=nymphCount))+
  geom_histogram()

#most of the tick nymphs in woodywetlands counted at research plots were less than 10

ggplot(data=tick %>%
         filter(new_name == "woodywetlands"),
       aes(x=larvaCount))+
  geom_histogram()

#while more infrequent, when larvae was counted it was in larger quantities, otherwise counts of tick larvae were low

ggplot(data=tick %>%
         filter(new_name == "woodywetlands"),
       aes(x=totalSampledArea))+
  geom_histogram()
#woody wetlands tended to have larger areas

ggplot(data=tick %>%
         filter(new_name == "woodywetlands"),
       aes(x=elevation))+
  geom_histogram()
#there appears to be outliers in elevation, perhaps it was mis-entered

tick%>%
  filter(elevation>25 & new_name=="woodywetlands")

# namedLocation   plotID decimalLatitude decimalLongitude geodeticDatum
# 1 LENO_004.tickPlot.tck LENO_004        31.82238        -88.18196         WGS84
# 2 LENO_015.tickPlot.tck   LENO 5        31.81730        -88.19149         WGS84
# coordinateUncertainty elevation elevationUncertainty collectDate          sampleID
# 1                  20.2       126                  0.2  2016-09-20 LENO_004.20160920
# 2                  20.3       121                  0.6  2018-08-06 LENO_015.20180806
# samplingMethod totalSampledArea adultCount nymphCount larvaCount      new_name
# 1           drag              160          0          1          0 woodywetlands
# 2           drag              160          0          1          0 woodywetlands
# new_targettaxapres
# 1                  y
# 2                  y

#sampled ids LENO_004.20160920 and LENO_015.20180806 have elevations greater than 100 will remove these outliers

ggplot(data=tick %>%
         filter(new_name == "deciduousforest"),
       aes(x=adultCount))+
  geom_histogram()
#similar to woody wetlands the deciduous forest saw very little prescence of adult ticks 

hist(tick$collectDate,breaks="months")
#a seasonal distribution of when data is being collected, most likely following seasons and sampling when ticks are present and most active as opposed to perhaps colder months where ticks may die off or lie dormant

hist(tick$collectDate, breaks="years")
#right skewed data and does not appear to follow a normal distribution

#i would run chi-squared tests to see if there is an independence of observations and begin to work through common assumptions of normal data. this process would be repeated for all combination of variables

chisq.test(x=tick$new_name, y=tick$larvaCount)
#	Pearson's Chi-squared test

# data:  tick$new_name and tick$larvaCount
# X-squared = 18.468, df = 18, p-value = 0.4253

#i would also try log transforming some of the variables first to see if the data could fit into a normal distirbution. if the data does not fit into a normal distribution I would utilize non-normal and non-parametric statistical analysis and modeling

#i would check the assumptions of linear models to see if the dataframe meets any of the assumptions
#1. linear relationship
#2. independence
#3. homoscedasticity
#4. normality

#if assumptions were met i would run a linear model 

tick_lm<-lm(tick$new_name~tick$larvaCount,data=tick)

summary(tick_lm)
#i would generate summary of tick linear model. interpreting residuals, coefficients like estimate, standard error, t-value, p-value. as well as examining r-squared and f-statistic values

plot(tick_lm)
#run model diagnostics and interpreting residuals vs fitted, q-q residuals, scale-location, and residuals vs leverage to try and determine if a linear model is the best fit for this data set 

#i can also assess the strength of my model by plotting residuals and running a shapiro-wilk normality test

plot(tick_lm$residuals)

shapiro.test(tick_lm$residuals)

#based off of the dataset there are a couple of multivariate factors in the tick dataset that could possible lead to interactions between predictors in determining whether or not the target taxa is present or not.

#i would use interation.plot to see if there are any interactions between predictors. whether or not the target taxa is present would be the response but interaction plots can only have numeric response variables so I would convert the N/Y data to binary 0/1.

with(tick,{interaction.plot(x.factor = new_name, trace.factor = samplingMethod, response= new_targettaxapres)})

#i would examine if there are interaction between any predictor variables, i would visualize these interactions and then figure out which independent variables should be included in my final model

#i would create an additive model with any potential predictor and then check for multicollinearity 

addmod_tick<-lm(new_targettaxapres~totalSampledArea+samplingMethod+new_name, data=tick)

check_collinearity(addmod_tick)

#if necessary I would then run a stepwise function to determine the best fitting model. if my data did not fit the assumptions for a linear model with a normal distirbution i would run a generalized linear model to fit the appropriate distribution

tick_glm<- glm(new_targettaxapres~as.factor(new_name) data=tick, family="binomial")

summary.glm(tick_glm)
#create summary of glm with coefficents like estimate, standard error, z-value, p-value, dispersion parameters, deviance, aic, and number of fisher scoring and interpret these outputs and how well this model represents the data

#for model diagnoistics i would run a hosmer-lemeshow test

tick_test<-hoslem.test(tick_glm$y,fitted(tick_glm),g=10)

#following the hosmer-lemeshow test i would plot Pearson's residuals and calculate standardized pearsons residuals and interpret the difference between observed and expected outcomes

plot(residuals(tick_glm, type="pearson"))

hist(rstandard(tick_glm,type="pearson"))

#from this process i should be able to understand the predictive variables that impact the presence of target taxa of ticks within NEON sampling sites


#once again, i am so sorry. i know this isn't my best work but at this point i am just going for completion not perfection. i really appreciate your understanding and i truly have learned a lot from this class. thanks!
