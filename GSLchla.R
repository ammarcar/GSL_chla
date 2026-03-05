#GSL stats for eutrophication MS
#Marcarelli
#16Mar2025

library(tidyverse)
library(nlme)
library(emmeans)

#set wd to source file location

#pull in data, look at it
GSL <- read_csv("GSLchla.csv")
head(GSL)

#make a chl a histogram
hist(GSL$Chla_ugL, right = FALSE, las = 1, xlab = "Chl a", main = "")

#plot chl a data to see if it is normal
qqnorm(GSL$Chla_ugL, datax = TRUE)
qqline(GSL$Chla_ugL, datax = TRUE)

#it's not, shapiro wilk significant - data not normally distributed
#try log10 transformation
GSL$logChla <- log(GSL$Chla_ugL)
head(GSL)

#plot transformed data - better
qqnorm(GSL$logChla, datax = TRUE)
qqline(GSL$logChla, datax = TRUE)


#run chla a for log chl a vs bay
chlaAnova <- lm(logChla ~ Bay, data = GSL)
anova(chlaAnova)


#pairwise comparison with Tukey correction
ChlaPairs <- emmeans(chlaAnova, "Bay")
ChlaPairs_Tukey <- contrast(ChlaPairs, method = "pairwise", adjust = "tukey")
ChlaPairs_Tukey



