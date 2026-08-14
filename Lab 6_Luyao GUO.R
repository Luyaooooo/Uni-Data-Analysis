# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercises
eduvote <- read.csv("eduvote.csv")
head(eduvote)

# 1-1:
eduvote <- eduvote[eduvote$state != "District of Columbia", ]
reg1 <- lm(eduvote$clinton_vshare ~ eduvote$adv_1990)
reg1
## The slope estimate of  1.425 statistically means that 1 unit increase in the variable adv_1990 is associated with 1.425 units increment in variable clinton_vshare on average.
## 1 percentage point increase in the percentage of population having a graduate or professional degree in 1990 is associated with 1.425 percentage point increase in the vote share for Bill Clinton in 1992 on average.
plot(eduvote$adv_1990, eduvote$clinton_vshare, abline(reg1,col = 'red'))

# 1-2:
## a)
beta_0 <- coef(reg1)[1]
beta_1 <- coef(reg1)[2]
eduvote$predicted_vshare1 <- round(beta_0 + beta_1 * eduvote$adv_2014, 2)
## b)
eduvote$predicted_vshare2 <-round(predict(reg1, newdata = data.frame(adv_1990 = eduvote$adv_2014)), 2)
## c)
### Predictions are similar, with single-digit percentage point gaps for all observations, not exactly equal.

# 1-3:
plot(eduvote$predicted_vshare1, eduvote$clinton_2016, abline(a = 0, b = 1, col = 'red'), main = "Prediction 1 Fit")
plot(eduvote$predicted_vshare2, eduvote$clinton_2016, abline(a = 0, b = 1, col = 'red'), main = "Prediction 2 Fit")
## Both predictions are not as accurate.Generally speaking, prediction errors are smaller in places with higher predicted voteshare.
## The prediction formed by the prediction() function is generally closer to the reality.
eduvote$state[which.min(abs(eduvote$predicted_vshare1 - eduvote$clinton_2016))]
eduvote$state[which.max(abs(eduvote$predicted_vshare1 - eduvote$clinton_2016))]
## Prediction made using coef() function predicted California (2.85pp gap) most accurately and predicted Wyoming the worst (32.83 pp gap).
eduvote$state[which.min(abs(eduvote$predicted_vshare2 - eduvote$clinton_2016))]
eduvote$state[which.max(abs(eduvote$predicted_vshare2 - eduvote$clinton_2016))]
## Prediction made using coef() function predicted Delaware most accurately (0.06 pp gap) and predicted Wyoming the worst (28.55 pp gap).
## Reasons for inaccuracy: 1) percentage of population having a graduate or professional degree isn't the only determinant of vote share (other factors includes those can (like income) and cannot(like psychology) be measured), and/or 
### 2) the relationship may not be perfectly linear, and/or
### 3) there can be some unexpected drama close to the election day, which can also cause turbulence.

# 1-4:
## a) 
reg2 <- lm(scale(eduvote$clinton_vshare) ~ scale(eduvote$adv_1990))
reg2
## 1 percent increase in the percentage of population having a graduate or professional degree in 1990 is associated with a predicted 3.839e-01 percent increase in the vote share for Bill Clinton in 1992, on average.
## b)
cor(eduvote$adv_1990, eduvote$clinton_vshare)
### It is the same as the slope estimate for the log-log lm in the previous question! 
## c): Beta_1_hat = Cov (X,Y) / V(X); Cor(X,Y) = Cov(X,Y)/sqrt(V(X)V(Y)) 
### When X and Y are both standardized, V(X) = V(Y) = 1, Beta_1_hat = Cov (X,Y) = Cor(X,Y)!


safrica <- read.csv("safrica.csv")
head(safrica)
# 2-1:
reg3 <- lm(safrica$wage ~ safrica$female)
reg3
## On average, females' average hourly earnings (measured in 1994 RZA) are 0.4122 RZAs lower than men.
## This alone provides evidence for the gender income gap in the dataset, but it doesn't provide evidence of discrimination since it is possible that females in this dataset are poorly educated and/or with a lack of experiences.

# 2-2:
reg4 <- lm(safrica$wage ~ safrica$female + safrica$educ)
reg4
## The intercept of the model shows that a man with no education experience earns an average hourly wage of 2.1040 SZAs.
## On average, one more year of education is associated with 0.8003 RZA increment in average hourly wage, holding gender constant.
## On average, females' average hourly earnings (measured in 1994 RZA) are 1.4275 RZAs lower than men, holding education level constant. It is higher than in the previous model because females are more educated than men in the sample, with a positive effect of education, the pure effect of gender gets neutralized when we don't control education in the previous model. 
## This provides evidence for the gender income gap and some degree of discrimation in the dataset (due to the negative slope estimate on gender, showing that being female is associated w/ lower predicted income, whether or not u control education), but cannot infer discrimination since it is possible that females in this dataset lack experiences.

# 2-3:
reg5 <- lm(safrica$wage ~ safrica$age)
reg5
reg6 <- lm(safrica$wage ~ safrica$age + safrica$exper)
reg6
## The coefficient on age changed from 0.04246 in reg 5 to 0.9162 in reg 6, which implies a negative impact of experience on income.
## Given exper = age − education − 7, its negative effect makes sense to me because holding age constant, a person with more experience is mathematically forced to be a person with less formal schooling, and the model is penalizing the lack of education.
## To put it another way around, holding experience constant, the age increases with education. So the boost in the slope estimate is a measurement of return on education.

# 2-4:
reg7 <- lm(safrica$wage ~ safrica$age + safrica$educ + safrica$exper)
reg7
## There is no slope estimate (NA) for the experience variable since it is directly calculated from another two (perfect multicollinearity).
## Hence, it is impossible to isolate the Ceteris Paribus effect by changing experience holding age and education constant.
## Therefore, finding slope estimator for the impact of experience along.