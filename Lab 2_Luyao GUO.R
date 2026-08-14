# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.
# Lab Activities
star <- read.csv("STAR.csv")
head(star)
star$small <- ifelse(star$classtype == 'small', 1, 0)
star$reading [star$small ==1]
head(star[star$small == 1, ], n = 3) # Extract top 3 rows satisfying condition.
star [ ,names(star) == 'reading'] # Extract the column reading.
# Average treatment effect for having small classes in student's math performance (in points), under random assignment.
mean(star$math[star$small == 1]) - mean(star$math[star$small == 0])
# Average treatment effect for having small classes in student's HS graduation rates (in PERCENTAGE POINTS), under random assignment.
mean(star$graduated[star$small == 1]) - mean(star$graduated[star$small == 0])

# Exercises
# 1-1:
india <- read.csv("india.csv")
# 1-2:
head(india)
# 1-3:
typeof(india$village)
# "character"
typeof(india$female)
# "integer" - more specifically, binary since it only takes 0 or 1
typeof(india$water)
# "integer" - numeric
typeof(india$irrigation)
# "integer" - numeric
# 1-4:
nrow(india) # 322 villages in total
# 1-5:
mean(india$female) # Percentage of villages being assigned female politicans, 33.5% in this case.
# 1-6:
mean(india$water) # Average number of new drinking water facilities in the village under random assignment, ~18 in this case.
# 1-7: treatment variable is 'female' and outcome variable is 'water'
# 1-8:
mean(india$water[india$female == 1]) 
## Average number of new drinking water facilities for villages w/ female politicans is 24.
# 1-9:
mean(india$water[india$female == 0]) 
## Average number of new drinking water facilities for villages w/ male politicans is 15.
# 1-10:
mean(india$water[india$female == 1]) - mean(india$water[india$female == 0]) 
## Estimated average casual effect of having a female politican on the number of new drinking water facilities is 9, under random assignment.

# 2-1:
voting <- read.csv('voting.csv')
# 2-2:
head(voting)
nrow(voting) # 229444 obs in total
# 2-3:
## a): Outcome variable is 'voted' and it is a numeric-binary variable at individual level.
## b): 
voting$pressure <- ifelse(voting$message == 'yes',1,0)
head(voting)
# 2-4:
mean(voting$voted[voting$pressure == 1])
## ## Average probability of voting among participants who received the social pressure messages is 37.79%, under random assignment.
mean(voting$voted[voting$pressure == 0])
## ## Average probability of voting among participants who did not receive the social pressure messages is 29.66%, under random assignment.
# 2-5:
mean(voting$voted[voting$pressure == 1]) - mean(voting$voted[voting$pressure == 0])
## Estimated average casual effect of giving social pressure messages on the probability of voting is 8.13 percentage point (positive), under random assignment.
