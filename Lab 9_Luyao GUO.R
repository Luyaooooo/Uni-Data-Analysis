# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercise I
vote <- read.csv("vote.csv")

# 1: Main issues with the data are sometimes missing values and rediculous reporting (negative age, education experience, etc.) that do not make sense in real life.
summary(vote)

# 2: The dimensionof cleaned_vote df is 1500 obs of 7 variables.
vote$vote <- ifelse(vote$vote < 0 | vote$vote > 1, NA, vote$vote)
vote$age <- ifelse(vote$age < 18 | vote$age > 85, NA, vote$age)
vote$income <- ifelse(vote$income < 4 | vote$income > 17, NA, vote$income)
vote$education <- ifelse(vote$education < 1 | vote$education > 4, NA, vote$education)
vote$female <- ifelse(vote$female < 0 | vote$female > 1, NA, vote$female)
cleaned_vote <- na.omit(vote)
dim(cleaned_vote)

# 3: There were 1283 people voted, contributing to a turnout rate of 85.53%.
sum(cleaned_vote$vote)
mean(cleaned_vote$vote)

# 4: Only two states are recorded. The state variable is a character variable.
state_list <- unique(cleaned_vote$state)
length(state_list)
class(cleaned_vote$state)

# 5: State SC had a higher turnout rate in 2000.
for (i in 1:length(state_list)){
     cat (state_list[i], ":" , mean(cleaned_vote$vote[cleaned_vote$state == state_list[i]]), "\n")
  } # cat () suggested by AI, to add state name with their turnout.

# 6: The age of the youngest people for both states is 18.
cleaned_vote <- cleaned_vote[order(cleaned_vote$state, cleaned_vote$age), ]
min.ar <- min(cleaned_vote$age[cleaned_vote$state == "AR"])
min.sc  <- min(cleaned_vote$age[cleaned_vote$state == "SC"])

# 7: The median income level of the youngest voters in Arkansas is 15. There are 2 women among the youngest voters in South Carolina.
median(cleaned_vote$income[cleaned_vote$state == "AR" & cleaned_vote$age == min.ar])
sum(cleaned_vote$female[cleaned_vote$state == "SC" & cleaned_vote$age == min.sc])

# 8: 676 people in the dataset are low income.
cleaned_vote$low_inc <- ifelse(cleaned_vote$income < median(cleaned_vote$income), 1, 0)
sum(cleaned_vote$low_inc)

# 9: The overall education level is much higher among high-income group compared to the low-income people.
par(mfrow = c(1,3))
hist(cleaned_vote$education, xlab = 'Education Level', main = "All Individuals"); hist(cleaned_vote$education[cleaned_vote$low_inc==1], xlab = 'Education Level', main = "Low-Income Individuals"); hist(cleaned_vote$education[cleaned_vote$low_inc==0], xlab = 'Education Level', main = "High-Income Individuals") 

# 10: Out of my sample of 100 individuals, 91 voted.
sum(sample(cleaned_vote$vote, 100, replace = FALSE))

# 11: In most of the times, the sample average is clustered around the overall average, so the blue line almost always lies in the bin with the highest frequency.
par(mfrow = c(1,1))
library(tidyverse)
results <- rep(NA, 10)
for (i in 1:10){
  results[i] <- mean(sample(cleaned_vote$vote, 100, replace = FALSE))
}
hist(results, xlab = 'Sample Turnout Rate', main = "Sample Distribution")
abline(v = mean(cleaned_vote$vote), col = "blue")

# 12: The sample average is nearly normally distributed with the mean almost equal to the population mean.
results1 <- rep(NA, 1000)
for (i in 1:1000){
  results1[i] <- mean(sample(cleaned_vote$vote, 100, replace = FALSE))
}
hist(results1, xlab = 'Sample Turnout Rate', main = "Sample Distribution")
abline(v = mean(cleaned_vote$vote), col = "blue")

# EXERCISE II:
# 1: 
numbers <- seq(from = 0, to = 100, by = 1)
random_samples <- sample(numbers, size = 100, replace = TRUE)
mymatrix <- matrix(random_samples, nrow = 10, ncol = 10)
print(mymatrix)

# 2: 
sum(mymatrix[, 1])
sum(mymatrix[, 2])
sum(mymatrix[, 3])

# 3: The first 3 elements of the results2 vector are equal to the 3 colsums calculated in the previous question.
results2 <- rep(NA, 10)
for (i in 1:10){
  results2[i] <- sum(mymatrix[, i])
}
results2

# 4: 
# apply learned.
col_sums <- apply(X = mymatrix, MARGIN = 2, FUN = sum)
col_sums
col_means <- apply(X = mymatrix, MARGIN = 2, FUN = mean)
col_means
col_medians <- apply(X = mymatrix, MARGIN = 2, FUN = median)
col_medians

