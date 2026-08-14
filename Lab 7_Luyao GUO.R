# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercises
leaders <- read.csv("leaders.csv")

# 1-a: the outcome variable Y should be polityafter, it is non-binary.
# 1-b:'died' variable should be the treatment variable X, it is binary.

# 2: The difference-in-means estimator evaluates to 0.09271857.
mean(leaders$polityafter[leaders$died == 1]) - mean(leaders$polityafter[leaders$died == 0]) 

# 3: Intercept estimator = -1.895, Slope estimator = 1.132
reg1 <- lm(leaders$polityafter ~ leaders$died)
reg1

# 4: The fitted line has an intercept estimator = -1.895 and a slope estimator = 1.132.
## Which implies that, (estimated) leaders$polityafter = -1.895 + 1.132leaders$died

# 5: The estimated slope coefficient equals to the value of the difference-in-means estimator in this case, 
## Because both imply the polityafter variable between two groups (leaders died or survived).

# 6: On average, assinassinations that have killed the leaders are predicted to have 1.132 points more change (toward democracy) in their polity scores before and after assinassination,
## as compared to assinassinations that did not kill the leader.

# 7: Assume that the assassination attempts where the leader ended up dying are comparable to the assassination attempts where the leader ended up surviving, on average.
## Reasoning for assumption:  whether the assassination attempt is successful or not is the result of small elements of randomness, such as the timing and path of the weapon. So, the death a leader is close to random after an assassination attempt.
## Having the leader dying in the assassination causes the country's polity score after assassination become 1.132 points higher than assassinations with leaders survived, on average.

# 8-a:
hist(leaders$politybefore[leaders$died == 1], freq = FALSE, main='Level of Democracy Before Successful Assassination Histogram', breaks=10, ylim=c(0,0.12))
hist(leaders$politybefore[leaders$died == 0], freq = FALSE, main='Level of Democracy Before Unsuccessful Assassination Histogram', breaks=10, ylim=c(0,0.12))
## The density histogram of politybefore for successful assassination attempts and the density histogram of politybefore for unsuccessful assassination attempts look different.
mean(leaders$politybefore[leaders$died == 1])
mean(leaders$politybefore[leaders$died == 0])
## The mean of politybefore among successful assassinations is different from the mean of politybefore for unsuccessful assassination attempts.
## Given the difference in grouped means and the distribution of politybefore among two groups, I do not think the death of a leader after an assassination attempt is close to random.

# 8-b:
plot(leaders$politybefore, leaders$polityafter)
cor(leaders$politybefore, leaders$polityafter)
## Given what I learned from a linear trend of the politybefore-polityafter scatter plot and a correlation of 0.8283237,
## combined with my finding in part 8-a, I think politybefore is a confounder because it is strongly associated with polityafter
## and politybefore can affect not just the occurance of assassination, but also the chances of assassination success, since it maybe harder to mobalize alliances and gather tools (guns, missiles, etc.) under dictatorship,
## hence, democracy may provide a better environment for planning and executing assassination, therefore increase the chance of successful assassinations.
## since politybefore is affecting both the treatment and outcome variables, it is a confounder in the model and should be controlled when trying to tease out the sole effect of leader death on polity score after assassination.

# 9: Estimates of the model coefficients: intercept = 0.4346, slope estimator for leaders$died = 0.2616,  slope estimator for leaders$politybefore = 0.8375
reg2 <- lm(leaders$polityafter ~ leaders$died + leaders$politybefore)
reg2

# 10: On average, 1 point increase in the polity score before assassination is predicted to increase the polity score after assassination by 0.8375 points.

# 11: Assume that the politybefore is the only confounding variable present.
## Reasoning for assumption: politybefore does not just measures the absolute degree of democracy, but it also incorporates important aspects that contribute to the establishment of democracy (institutional capacity, economic conditions, etc.)
## Holding polity score before assassination constant, having the leader dying in the assassination causes the country's polity score (after assassination) to become 0.2616 points higher than assassinations with leaders survived, on average.

# 12: The size of the average treatment effect reduced significantly as a result of controlling for the confounder politybefore,
## this is because the model removes selection bias caused by the fact that politybefore are highly positively correlated with polityafter score, so by removing its effect, the sole effect of leader's death becomes smaller.

