# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercises
india <- read.csv("india.csv")
# 1-1:
hist(india$water, main='Village Water Facilities Histogram')
## The histogram looks RIGHT-SKEWED instead of normally distributed. Nearly no villages in this experiment had about 250 new (or repaired) drinking water facilities since the randomization of politicians.
# 1-2:
plot(india$water, india$irrigation)
## The two variables look positively related but not strongly linear - plots look scattered.
# 1-3:
cor(india$water, india$irrigation)
## I am not surprised by the sign and magnitude of correlation. With a value of around 0.41, the calculation implies a weak-to-moderate level of positive linear relationship, which is consistent with my previous observation.
# 1-4: REPRESENTATIVE
# 1-5: RANDOM SAMPLING (listing villages and choosing through whatever mechanism that ensures every village has the same chance of being selected.)

# 2-1:
anes <- read.csv("ANES.csv")
# 2-2:
head(anes)
# 2-3: Each observation in this dataset represents a federal election (presidential or midterm) in the U.S.
# 2-4: 
View(anes) 
## This datasets covers federal elections from 1980 to 2004 inclusive.
# 2-5:
dim(anes) 
## This datasets has 13 observations.
# 2-6:
anes$VEP_turnout <- (anes$votes/anes$VEP)*100
# 2-7:
head(anes)
## The first value of VEP_turnout is what one would expect, given the first values of votes and VEP.
## The unit of measurement of VEP_turnout is percentage points (% of VEP who voted).
# 2-8: 
mean(anes$VEP_turnout) # VEP turnout rates average to 47.98%.
mean(anes$ANES_turnout) # ANES turnout rates average to 64.85%.
# 2-9: Yes, because the average ANES (self-reported) turnout rate was significantly (~17 persentage points) higher than the official statistics, but they are supposed to be at a similar level if ppl were honest.
# 2-10:
anes$turnout_bias <- anes$ANES_turnout - anes$VEP_turnout
# 2-11:
head(anes)
## The first value of turnout_bias is what one would expect, given the first values of ANES_turnout and VEP_turnout.
## The unit of measurement of turnout_bias is percentage points (difference in percentage points).
# 2-12:
hist(anes$turnout_bias, main='ANES Turnout Bias Histogram')
## Yes, all values of turnout-bias are positive. And it does look normally distributed, with a center at around 17%.
# 2-13:
## a:
mean(anes$ANES_turnout) # ANES turnout rates average to 64.85%.
mean(anes$VEP_turnout) # VEP turnout rates average to 47.98%.
mean(anes$turnout_bias) # Turnout bias average to 16.87%.
## b:
mean(anes$ANES_turnout[anes$midterm == 1]) # ANES turnout rates among midterm elections average to 55%.
mean(anes$VEP_turnout[anes$midterm == 1]) # VEP turnout rates among midterm elections average to 39.57%.
mean(anes$turnout_bias[anes$midterm == 1]) # Turnout bias among midterm elections average to 15.43%.
## c: 
### The averages of ANES and VEP turnout rates among midterm elections are much lower (8-9 percentage points) than the averages among all elections.
### This can be interpreted as people perceiving midterm elections as less important than presidential elections, therefore less likely to physically vote or report that they've voted.
### The average turnout bias among midterm elections is also a bit lower than the average among all elections.
### This is possibly also due to lower perceived significance of midterm elections, which results in a reduced social desirability toward voting and less incentive to lie about voting status.

