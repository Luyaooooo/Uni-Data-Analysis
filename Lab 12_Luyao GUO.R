# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercise I
resumes <- read.csv("resumes.csv")
# 1a: the outcome variable should be call
hist(resumes$call, main = 'Frequency Dist. of the Call Variable') 
## The proportion of candidates who were called back for a job interview was really small relative to the population.
# 1b: 
resumes$black <- ifelse(resumes$race == 'black', 1, 0)
hist(resumes$black, main = 'Frequency Dist. of the Black Variable') 
## The proportions of black and white candidates are approximately the same.
# 1c:
fit <- lm(resumes$call~resumes$black)
fit
# 1d:
plot(resumes$black, resumes$call, main = 'Race and Interview Call')
abline(fit, col = 'red')
# 1e: the beta_1 estimate (estimated slope) is -0.03203.
# 1f: the estimated average effect of being black on the rate of interview call is -0.03203 percentage points.
## Assume that the only difference between different groups of candidates is race (education, age, experience, etc. are the same among teo groups)
## This assumption is valid because the candidates are fictitious and researchers can control for socioeconomic factors while only randomly assigning the race.

# 2a-c:
## H0: The estimated average effect of being black on the rate of interview call is 0.
## H1: the estimated average effect of being black on the rate of interview call differs from 0.
summary(fit) # Alternatively, calculating using the formula se = sqrt(var(resumes$black[resumes$black ==1]) / length(resumes$black[resumes$black ==1]) + var(resumes$black[resumes$black ==0]) / length(resumes$black[resumes$black ==0]))

## The t value for resume$black = -4.115, t-value for the intercept was 17.532
## The t value for resume$black = 3.94e-05, t-value for the intercept was < 2e-16
# 2d: The effect of race on interview callback rate is statistically significant at the 5% level, as it is extremely unlikely to get the observed outcome if the null (no difference) is true.

# 3: Yes, we can infer the effect casual.
## The internal validity is high as the researchers set up the fictitious candidates and therefore able to control for labor market charateristics other than race. Additionally, race is randomly assigned. 
## And the researchers accurately measured the average causal effect on this sample due to a extremely low (3.94e-05) probability that this result happens by coincidence.

# 4: The external validity (wide generalizability) is relatively limited since the casual effect only exist in the first-stage screening, not the eventual recruitment or earning outcomes.
## Additionally, the casual effect may be different under different culture, job type and recruitment procedure, this research just identified a narrow subset of the entire labor market.

# Exercise II
grades <- read.csv("grades.csv") 
# 1:
fit_final <- lm(final~midterm, data=grades)
fit_final # grades$final (predicted) = -6.0059 + 0.9704*grades$midterm
plot(grades$midterm, grades$final, main = 'Midterm Scores and Final Scores')
abline(fit_final, col = 'red')

fit_overall <- lm(overall~midterm, data=grades)
fit_overall # grades$overall (predicted) = 29.9834 + 0.6565*grades$midterm
plot(grades$midterm, grades$overall, main = 'Midterm Scores and Overall Scores')
abline(fit_overall, col = 'red')

fit_gradeA <- lm(gradeA~midterm, data=grades)
fit_gradeA # # grades$gradeA (predicted) = -1.34305 + 0.02122*grades$midterm
plot(grades$midterm, grades$gradeA, main = 'Midterm Scores and Grade A')
abline(fit_gradeA, col = 'red')

# 2a: 
-6.0059 + 0.9704*80 # Given a midterm grade of 80, the predicted final score: 72.0 (71.6261); which is measured in points out of 100
29.9834 + 0.6565*80 # Given a midterm grade of 80, the predicted overall score: 82.5 (82.5034); which is masured in points out of 100
-1.34305 + 0.02122*80 # Given a midterm grade of 80, the predicted prob. for getting grade A- and above: 0.35455; which is a 35.36 percent chance.
# 2b:
ci_final <- predict(fit_final, newdata = data.frame(midterm = 80), interval = "confidence", level = 0.95)
ci_final # Given a midterm grade of 80, it is predicted that the interval 68 - 75 will contain the final score 95% of the time; measured in points out of 100
ci_overall <- predict(fit_overall, newdata = data.frame(midterm = 80), interval = "confidence", level = 0.95)
ci_overall  # Given a midterm grade of 80, it is predicted that the interval 81 - 84 will contain the overall score 95% of the time; measured in points out of 100
ci_gradeA  <- predict(fit_gradeA,  newdata = data.frame(midterm = 80), interval = "confidence", level = 0.95)
ci_gradeA # Given a midterm grade of 80, it is predicted that the interval 26.9% - 44% will contain the prob. of gaining a grade at least as good as A- 95% of the time





