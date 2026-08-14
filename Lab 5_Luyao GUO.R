# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercises
grades <- read.csv("grades.csv")
head (grades)
# 1-1:
## a) In this dataset, each observation represents a student.
## b) The X variable should be student's midterm score (variable midterm), which is a non-binary numeric variable.
## b) The Y variable should be student's final exam score (variable final), which is also a non-binary numeric variable.
## d) 
cor(grades$midterm, grades$final)
## With a correlation of 0.72, there is a strong positive linear association between midterm and final scores.

# 1-2:
## a)
fit <- lm(grades$final ~ grades$midterm)
fit
## b) (predicted) grades$final = -6.0059 + 0.9704*grades$midterm
## c) 
plot(grades$midterm,grades$final, abline(fit,col = 'red'))

# 1-3:
## a) (predicted) grades$final = -6.0059 + 0.9704*grades$midterm 
-6.0059 + 0.9704*80
### If I earn 80 points in the midterm. My best guess of my predicted final exam score based on your performance in the midterm would be 72 points out of 100.
## b) (predicted) grades$final = -6.0059 + 0.9704*grades$midterm 
-6.0059 + 0.9704*90
### If I earn 90 points in the midterm. My best guess of my predicted final exam score based on your performance in the midterm would be 81 points out of 100.
## c) changes in (predicted) grades$final = 0.9704* changes in grades$midterm, since the slope estimator tells how much final grade would change given 1 point change in midterm grades.
0.9704*10
### The predicted change in final exam scores associated with an increase in midterm scores of 10 points is 9.704 points.
## d) R-squared in this case is 0.5127023
(cor(grades$midterm, grades$final))^2
### Despite the strong correlation, about only 51.27% of total variance in the final grade can be explained by the variation in miderm grades.


intrade <- read.csv("intrade.csv") 
head(intrade) 
# 2-1:
## a) 
intrade$expected_margin <- intrade$D_expected - intrade$R_expected 
## b)
intrade$real_margin <- intrade$D_real - intrade$R_real
## c)
head(intrade) 
### The unit of measurement for both expected_margin and real_margin is percentage points.
## d)
hist(intrade$real_margin - intrade$expected_margin, main='Density Histogram of Betting Market Accuracy')
### The betting markets did not do a good job in predicting the real democratic margin, as witnessed by high frequency of significant surprises (abs(difference) > 50) in the histrogram. So the betting market was wrong most of the times.
## e) 
cor(intrade$real_margin, intrade$expected_margin)
## With a correlation of 0.85, there is a strong positive linear association between expected and real margins, and we can use linear regression.

# 2-2:
## a)
fit1 <- lm(intrade$real_margin ~ intrade$expected_margin) #I named it fit 1 to avoid confusion w/ the previous linear regression fit.
fit1
## b) (predicted) intrade$real_margin = 1.3027 + 0.2291*intrade$expected_margin
## c) 
plot(intrade$expected_margin,intrade$real_margin, abline(fit1,col = 'red'))

# 2-3:
## a) (predicted) intrade$real_margin = 1.3027 + 0.2291*intrade$expected_margin
1.3027 + 0.2291*20
### The market has priced in Democratic victory with a margin of 5.8847 percentage points.
## b) changes in (predicted) intrade$real_margin = 0.2291* changes in intrade$expected_margin, since the slope estimator tells how much real_margin would change given 1 percentage point change in expected_margin.
0.2291*10
### The predicted change in real margin associated with an increase in the expected democratic margin of 10 percentage points is 2.291 (percentage points).
## c) R-squared in this case is 0.7290092
(cor(intrade$expected_margin,intrade$real_margin))^2
### Aabout 72.90% of total variance in the real election margin of the Democratic party can be explained by the variation in the expected margin of Democrats.
