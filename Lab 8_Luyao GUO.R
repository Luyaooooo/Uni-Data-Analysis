# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercise I
districts <- read.csv("districts.csv")

# 1-a: the 7th observation indicates that the 2006 election district #6 in state AL had:
## 10.682076% voting-age population being black, no black candidate running at the district-level election, and 28.32708% of black voting age population voted.
## the 8th observation indicates that the 2006 election district #7 in state AL had:
## 61.952636% voting-age population being black, a black candidate running at the district-level election, and 32.90645% of black voting age population voted.

# 1-b: the outcome variable Y should be black_turnout, it is non-binary (measured in percentages).

# 1-c: the treatment variable X should be black_candidate, it is binary.

# 2-a:
mean(districts$black_turnout[districts$black_candidate == 1])
## The average black turnout in district elections with a black candidate running is 45.54975%.

# 2-b:
mean(districts$black_turnout[districts$black_candidate == 0])
## The average black turnout in district elections with no black candidates running is 39.38574%.

# 2-c: difference-in-means estimator yields a gap of 6.164014 percentage points!
mean(districts$black_turnout[districts$black_candidate == 1]) - mean(districts$black_turnout[districts$black_candidate == 0])

# 2-d: the fitted line Y-hat = α-hat + β-hatX is districts$black_turnout(estimated) = 39.386 + 6.164districts$black_candidate
reg1 <- lm(districts$black_turnout ~ districts$black_candidate)
reg1
  
# 2-e: yes, the estimated slope coefficient is equivalent to the value of the difference-in-means estimator in this case.

# 2-f: if the data came from a randomized experiment, I would conclude: 
## a positive 6.164 percentage points estimated average causal effect of having a black candidate running on black turnout.

# 3-a: with a correlation coefficient of 0.7281678, proportion_black and black_candidate are highly correlated. But  proportion_black and black_turnout do not seem to be highly correlated.
cor(districts$proportion_black, districts$black_candidate)
cor(districts$proportion_black, districts$black_turnout)

# 3-b: the fitted line Y-hat = α-hat + β1-hatX1 + β2-hatX2 is districts$black_turnout(estimated) = 37.5275 - 0.7364districts$black_candidate + 0.2074districts$proportion_black
reg2 <- lm(districts$black_turnout ~ districts$black_candidate + districts$proportion_black)
reg2 
## There is a negative 0.7364 percentage points estimated average causal effect of having a black candidate running on black turnout, holding proportion_black constant.

# 3-c: Based on only the previous analysis (3-b), I would conclude that having a black candidate running slightly decreases black turnout.
## However, further investigation is needed as 1) the estimated effect is very marginal (a small negative), the conclusion of a negative impact can be easily turned positive if any other confounders are teased out.
## and 2) proportion_black isn't necessarily a confounder as suggested by a low correlation coefficient of ~0.17 between it and the outcome variable black_turnout.


# Exercise II
library(foreign)
peace <- read_dta("peace.dta")

# 1: The treatment for the study is UN.
## Because we want to investigate the effect of peacekeeping operations carried out by the UN after civil wars, and the variable UN was coded exactly to record whether or not the UN intervened.

# 2: The outcome for the study is dur.
## Because we want to investigate whether UN intervention build sustainable peace after a civil war ends, and the variable dur was coded exactly to record the duration of the post-war peace in months.

# 3-a: lwdeaths (log of cumulative battle deaths from the last war) can be a confounder because:
## The more bloody the previous war is, the more fearful (to wars) the civilians can be - hence, they may cherish peace and want to keep it longer. 
## The more bloody the previous war is, the more concerns the UN might have - UN peacekeepers can have greater concerns toward countries with bloody war histories to repeat a large-scale masscure, therefore more likely to intervene.

# 3-b: type of conflict termination (treaty vs. decisive war victory) can be another confounder (if we have to record it, code it as a dummy) because:
## The UN typically deploys peacekeepers only when there is a formal ceasefire or a signed peace agreement to monitor. They rarely intervene if one side completely destroys the other militarily.  
## Treaties and negotiated settlements are unstable as both sides fear the other will cheat, so peace following a treaty is naturally shorter and more prone to collapse than peace established by a decisive military victory

# 4: difference-in-means estimator yields a gap of 40.80263 months of peace!
mean(peace$dur[peace$UN == 1]) - mean(peace$dur[peace$UN == 0])

# 5: the fitted line Y-hat = α-hat + β-hatX is peace$dur(estimated) = 51.25 + 40.80peace$UN
reg3 <- lm(peace$dur ~ peace$UN)
reg3
## the slope estimate, β-hat, is 40.80, which is the same as the difference-in-means estimator.

# 6: lwdeaths (since it is in log scale, a difference of 2.33 is significant), lwdurat and ethfrac are showing relatively large differences between the control and treatment groups.
library(tidyverse)
pot_confounders <- c("lwdeaths", "lwdurat", "ethfrac", "pop", "milper", "bwgdp", "bwplty2")
treated_group <- peace[peace$UN == 1, pot_confounders]
control_group <- peace[peace$UN == 0, pot_confounders]
treated_means <- round(colMeans(treated_group), 2)
control_means <- round(colMeans(control_group), 2)
difference <- round(treated_means - control_means, 2)

balance_table <- data.frame(
  Treatment_Average    = treated_means,
  Control_Average   = control_means,
  Difference = difference
)
print(balance_table)

# 7: distribution differs between control and treatment groups especially for ethfrac, lwdurat, lwdeaths.
par(mfrow = c(1,2))
hist(peace$lwdeaths[peace$UN == 1], freq=FALSE, xlab = 'Log Last War Deaths', main = "Treatment Group lwdeaths Density Dist."); hist(peace$lwdeaths[peace$UN == 0], freq=FALSE, xlab = 'Log Last War Deaths', main = "Control Group lwdeaths Density Dist.")
hist(peace$lwdurat[peace$UN == 1], freq=FALSE, xlab = 'Log Last War Duration', main = "Treatment Group lwdurt Density Dist."); hist(peace$lwdurat[peace$UN == 0], freq=FALSE, xlab = 'Log Last War Duration', main = "Control Group lwdurt Density Dist.")
hist(peace$ethfrac[peace$UN == 1], freq=FALSE, xlab = 'Ethnic Fraction', main = "Treatment Group ethfrac Density Dist."); hist(peace$ethfrac[peace$UN == 0], freq=FALSE, xlab = 'Ethnic Fraction', main = "Control Group ethfrac Density Dist.")
hist(peace$pop[peace$UN == 1], freq=FALSE, xlab = 'Population', main = "Treatment Group pop Density Dist."); hist(peace$pop[peace$UN == 0], freq=FALSE, xlab = 'Population', main = "Control Group pop Density Dist.")
hist(peace$milper[peace$UN == 1], freq=FALSE, xlab = 'Log Government Army Size', main = "Treatment Group milper Density Dist."); hist(peace$milper[peace$UN == 0], freq=FALSE, xlab = 'Log Government Army Size', main = "Control Group milper Density Dist.")
hist(peace$bwgdp[peace$UN == 1], freq=FALSE, xlab = 'Pre-war GDP', main = "Treatment Group bwgdp Density Dist."); hist(peace$bwgdp[peace$UN == 0], freq=FALSE, xlab = 'Pre-war GDP', main = "Control Group bwgdp Density Dist.")
hist(peace$bwplty2[peace$UN == 1], freq=FALSE, xlab = 'Pre-war Democracy Index', main = "Treatment Group bwplty2 Density Dist."); hist(peace$bwplty2[peace$UN == 0], freq=FALSE,, xlab = 'Pre-war Democracy Index', main = "Control Group bwplty2 Density Dist.")

# 8-a:
reg4 <- lm(peace$dur ~ peace$UN + peace$lwdeaths + peace$lwdurat + peace$ethfrac + peace$pop + peace$milper + peace$bwgdp + peace$bwplty2)
reg4
## The estimate of the slope coefficient on the treatment variable is 32.09986 months.

# 8-b: Countries with UN interventions after civil wars are predicted to maintain post-war peace for ~32 months longer than countries w/o UN interventions after civil wars, on average.

# 8-c: Under randomization assumptions (UN interventions happen randomly, each country has the same chance of having UN intervention),
## The slope coefficient of the treatment variable implies an positive 32.09986 months estimated average causal effect of having UN interventions after civil wars on the maintainance of post-war peace.

# 9:
reg5 <- lm(peace$UN ~ peace$lwdeaths + peace$lwdurat + peace$ethfrac + peace$pop + peace$milper + peace$bwgdp + peace$bwplty2)
reg5
## This predicts which characteristics of a civil war make UN intervention more or less likely.
## Each coefficient represents the predicted marginal effect of its corresponding confounder on the likelihood of a UN intervention, holding all other variables constant. 
## I can infer the predicted direction and magnitude of the impacts of each confounder on the probability of UN intervention.
