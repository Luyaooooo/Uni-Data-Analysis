# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercises
leaders <- read.csv("leaders.csv")
head (leaders)
# 1-1:
nrow(leaders) # 250 attempts are recorded.
# 1-2:
sum(leaders$died == 1) # 54 attempts were successful among a total of 250.
# 1-3:
sum(leaders$died == 1)/nrow(leaders) # 21.6% of attempts ended up successful.
# 1-4:
hist(leaders$politybefore[leaders$died == 1], freq = FALSE, main='Level of Democracy Before Successful Assassination Histogram', breaks=10, ylim=c(0,0.12))
hist(leaders$politybefore[leaders$died == 0], freq = FALSE, main='Level of Democracy Before Unsuccessful Assassination Histogram', breaks=10, ylim=c(0,0.12))
## In general, the densities of negative levels of democracy are higher than positive levels of democracy before assassination attempts.
## But histrograms don't look identical to each other - the density (and proportion) of extreme authoritarian policies(democracy level <-5) before assassination is much higher than more democratic policy groups (democracy level -5 to 10) among unsuccessful attempts. 
## In contrast, the policy before successful assassination looks less polarized, where there is a higher proportion of moderately authoritarian policies(0 >democracy level >-5) than extreme authoritarian policies.
## Also, the proportion of democratic policies (democracy level >5) is higher among successful assassination group (~26%) than in the unsuccessful assassination group (~20%).
# 1-5:
mean(leaders$politybefore[leaders$died == 1])
## Mean polity scores of the country where the successful assassination attempt took place before the assassination attempt is -0.71.
mean(leaders$politybefore[leaders$died == 0])
## Mean polity scores of the country where the unsuccessful assassination attempt took place before the assassination attempt is -1.74.
## Before the assassination attempt, countries where the assassination attempt ended up being successful, on average, slightly more democratic as compared to countries where the assassination attempt ended up not being successful.
# 1-6:
plot(leaders$politybefore, leaders$polityafter)
## Yes, the relationship looks linear.
# 1-7: 
cor(leaders$politybefore, leaders$polityafter)
## With a correlation of 0.83, there is a strong positive linear association between policybefore and policyafter.

gay <- read.csv("gay.csv")
head(gay, n=4) 
dim(gay)
ccap <- read.csv("CCAP.csv") 
head(ccap, n=4) 
dim(ccap) 
# 2-1:
hist(ccap$feel, freq = FALSE, main='Density Histogram of feel in ccap Dataset', breaks=10)
hist(gay$feel1, freq = FALSE, main='Density Histogram of feel1 in gay Dataset', breaks=10)
## Yes, the two distributions almost look identical to each other.
# 2-2:
mean(ccap$feel) # 58.09
median(ccap$feel) # 52
sd(ccap$feel) # 28.40
mean(gay$feel1) # 58.63
median(gay$feel1) # 52
sd(gay$feel1) # 28.56
## Again, the two distribution have very similar descriptive statistics, the gaps of mean, median and sd between two distributions are less than 1 unit.
# 2-3: Personally I do expect that the two distributions of feelings towards gay men and lesbian women were similar to each other, as the gay dataset highly resembles the ccap dataset.
# 2-4:
plot(gay$feel1[gay$treatment == 'No Contact'],gay$feel2[gay$treatment == 'No Contact'], abline(0,1, col = 'red'))
plot(gay$feel1[gay$treatment == 'No Contact'],gay$feel3[gay$treatment == 'No Contact'], abline(0,1, col = 'red'))
plot(gay$feel1[gay$treatment == 'No Contact'],gay$feel4[gay$treatment == 'No Contact'], abline(0,1, col = 'red'))
## It does look that the respondents in the gay marriage experiment dataset have relatively stable feelings over the whole period of time as most observation lies on the 45 degree line.
# 2-5:
cor(gay$feel1[gay$treatment == 'No Contact'],gay$feel2[gay$treatment == 'No Contact'], use = "complete.obs") # 0.97
cor(gay$feel1[gay$treatment == 'No Contact'],gay$feel3[gay$treatment == 'No Contact'], use = "complete.obs") # 0.96
cor(gay$feel1[gay$treatment == 'No Contact'],gay$feel4[gay$treatment == 'No Contact'], use = "complete.obs") # 0.97
## Yes, feel1 is highly correlated with feel2,3,and 4.
# 2-6: It is likely that the gay marriage experiment data was fabricated and not collected as described in the article, because:
## a: People's feelings tend to change overtime, but they looked extremely stable in the dataset, which is suspicious.
## b: The gay dataset highly resembles the existing ccap dataset (in terms of data distribution and descriptive statistics), which is not collected by LaCour and Green - and it is impossible that they use the exact sample as the U.S official (even if they do, ppl can change overtime).

