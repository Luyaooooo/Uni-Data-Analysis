# Q1
# 1-a
34*5
# 1-b
8+24+22-5
# 1-c
533226/543
# 1-d
sqrt(63)
# 1-e
factorial(5)
# 1-f
log(8)

# Q2 SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.
# 2-1:
ME <- read.csv("MiddleEast.csv")
# 2-2: From the Environment panel, we see that the dataset consists of 13 observations of 9 variables.
# 2-3: 
names (ME)
## 2-3 con'd: Country, Area, Population, Density, Capital, GDP, Currency, HDI and Religion
# 2-4: 
head(ME,5)
## 2-4 con'd: the fourth country is Bahrain with the total area of 665 area units.
# 2-5:
mean(ME$Population)
