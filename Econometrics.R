# SETUP
setwd('/Users/coco/Downloads/Quantitative Economics Final') 
# Please change the above code to the location of files in your own device.
raw_data <- read.csv("GSSdata2018_cleaned.csv")
summary(raw_data)

# DATA CLEANING (variable selection & recoding)
library(tidyverse)
# Variable Selection:
new_df <- raw_data[, c("SATJOB1", "RACE", "RINCOME", "EDUC", "SEX", "HAPPY","WRKSLF")]

# Recoding SEX variable in standard dummy format:
new_df <- new_df %>%
  mutate(
    SEX = ifelse(SEX == 1, 1, 0), # Men have SEX = 1 and women have SEX = 0.
  )
summary(new_df)

# Sub dfs from new_df:
women_df <- new_df %>% filter(SEX == 0)
men_df <- new_df %>% filter(SEX == 1)
ppl_w_jobsat_df <- new_df %>% filter(SATJOB1 != 0)
wrkppl_df <- new_df %>% filter(WRKSLF != 0)
wrkppl_df <- wrkppl_df %>%
  mutate(
    WRKSLF = ifelse(WRKSLF == 2, 0, 1),
  )


# CONTEXT VISUALIZATIONS
# Correlation between explanatory variables
library(corrplot)
corrplot(cor(new_df[,-1]),method = 'number')
# Sample composition bar chart:  share of each income/gender/racial/education/happiness/self-employment status group.
library(tidyverse)
## Income
ggplot(
  new_df,
  aes(
    x = factor(
      RINCOME,
      levels = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
      labels = c(
        "Not applicable",
        "< $1,000",
        "$1,000–2,999",
        "$3,000–3,999",
        "$4,000–4,999",
        "$5,000–5,999",
        "$6,000–6,999",
        "$7,000–7,999",
        "$8,000–9,999",
        "$10,000–14,999",
        "$15,000–19,999",
        "$20,000–24,999",
        "$25,000 or more"
      )
    )
  )
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Annual Income Category",
    y = "Share of Sample",
    title = "Sample Composition by Income (GSS 2018)"
  ) 
## Gender
ggplot(
  new_df,
  aes(x = factor(SEX, levels = c(0, 1), labels = c("Female", "Male")))
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Gender",
    y = "Share of Sample",
    title = "Sample Composition by Gender (GSS 2018)"
  ) 
## Race
ggplot(
  new_df,
  aes(
    x = factor(
      RACE,
      levels = c(1, 2, 3),
      labels = c("White", "Black", "Other")
    )
  )
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Race",
    y = "Share of Sample",
    title = "Sample Composition by Race (GSS 2018)"
  )
## Education
ggplot(
  new_df,
  aes(
    x = cut(
      EDUC,
      breaks = c(0, 11, 12, 15, Inf),
      labels = c(
        "Less than HS",
        "High School",
        "Some College",
        "College or Higher"
      )
    )
  )
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Education Level",
    y = "Share of Sample",
    title = "Sample Composition by Education (GSS 2018)"
  )
## Happiness
ggplot(
  new_df,
  aes(
    x = factor(
      HAPPY,
      levels = c(1, 2, 3),
      labels = c("Very happy", "Pretty happy", "Not too happy")
    )
  )
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Happiness",
    y = "Share of Sample",
    title = "Sample Composition by Happiness (GSS 2018)"
  )
## Self-employment
ggplot(
  new_df,
  aes(
    x = factor(
      WRKSLF,
      levels = c(0, 1, 2),
      labels = c("Not applicable", "Self-employed", "Someone else")
    )
  )
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Employment Status",
    y = "Share of Sample",
    title = "Sample Composition by Self-Employment Status (GSS 2018)"
  )

# Box-and-wisker plots of RINCOME by SATJOB1 categories
ggplot(
  subset(new_df, RINCOME != 0 & !is.na(SATJOB1)),
  aes(
    x = factor(
      SATJOB1,
      levels = c(1, 2, 3, 4),
      labels = c(
        "Very satisfied",
        "Moderately satisfied",
        "A little dissatisfied",
        "Very dissatisfied"
      )
    ),
    y = RINCOME
  )
) +
  geom_boxplot() +
  scale_y_continuous(
    breaks = 1:12,
    labels = c(
      "< $1,000",
      "$1,000–2,999",
      "$3,000–3,999",
      "$4,000–4,999",
      "$5,000–5,999",
      "$6,000–6,999",
      "$7,000–7,999",
      "$8,000–9,999",
      "$10,000–14,999",
      "$15,000–19,999",
      "$20,000–24,999",
      "$25,000 or more"
    )
  ) +
  labs(
    x = "Job Satisfaction",
    y = "Annual Income Category",
    title = "Income Distribution by Job Satisfaction Level"
  )

# REGRESSION ANALYSIS
# Simple regressions for RINCOME vs. SATJOB1
satjob_simple_reg<- lm(SATJOB1 ~ RINCOME, data = new_df)
summary(satjob_simple_reg)
# Multiple regression for men and women, RINCOME vs. CHILDS
satjob_multiple_reg <- lm(SATJOB1 ~ RINCOME + RACE + EDUC + SEX + HAPPY + WRKSLF, data = new_df)
summary(satjob_multiple_reg)


# OTHER VISUALIZATIONS
# Scatter plots with OLS for simple regression，RINCOME vs. SATJOB1.
ggplot(ppl_w_jobsat_df, aes(x = RINCOME, y = SATJOB1)) + geom_point() + 
  geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs(
    title = "Income and Job Satisfication OLS",
    x = "Income Bracket",
    y = "Job Satisfication Bracket (the lower, the more satisfied)")

# Coefficient Plot for estimated coefficients for each DV from regression, with 95% CI.
coef_est <- coef(satjob_multiple_reg)
ci <- confint(satjob_multiple_reg, level = 0.95)
coef_df <- data.frame(
  term = names(coef_est),
  estimate = coef_est,
  conf.low = ci[, 1],
  conf.high = ci[, 2]
)
ggplot(coef_df, aes(x = estimate, y = term)) +
  geom_point(size = 2) +
  geom_errorbarh(
    aes(xmin = conf.low, xmax = conf.high),
    height = 0.2
  ) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  labs(
    x = "Estimated coefficient",
    y = "",
    title = "Regression Coefficients with 95% CI"
  )

# Standardized Effect Size Bar Plot - Standardize all independent variables, plot absolute value of coefficients, order from largest to smallest
## AI assistance used in coding this.
satjob_std_reg <- lm(
  scale(SATJOB1) ~ 
    scale(RINCOME) +
    scale(RACE) +
    scale(EDUC) +
    scale(SEX) +
    scale(HAPPY) +
    scale(WRKSLF),
  data = new_df
)
coef_est <- coef(satjob_std_reg)

coef_df <- data.frame(
  term = names(coef_est)[-1],          # drop intercept
  estimate = abs(coef_est[-1])         # absolute standardized effects
)
ggplot(
  coef_df,
  aes(
    x = reorder(term, estimate),
    y = estimate
  )
) +
  geom_col() +
  coord_flip() +
  scale_x_discrete(labels = c(
    "scale(RINCOME)" = "Income",
    "scale(RACE)"    = "Race",
    "scale(EDUC)"    = "Education",
    "scale(SEX)"     = "Gender",
    "scale(HAPPY)"   = "Happiness",
    "scale(WRKSLF)"  = "Self-employment status"
  )) +
  labs(
    x = "Independent Variable",
    y = "Absolute Standardized Coefficient",
    title = "Standardized Effect Sizes on Job Satisfaction"
  )
# Nested Model Bar Chart: how much explanatory power income adds.
model_base <- lm(
  SATJOB1 ~ SEX + RACE + EDUC + HAPPY + WRKSLF,
  data = new_df
)
r2_base <- summary(model_base)$r.squared
r2_actual <- summary(satjob_multiple_reg)$r.squared
r2_df <- data.frame(
  Model = c("Controls only", "Controls + Income"),
  R2 = c(r2_base, r2_actual)
)
ggplot(r2_df, aes(x = Model, y = R2)) +
  geom_col(width = 0.6) +
  ylim(0, max(r2_df$R2) * 1.15) +
  labs(
    x = "",
    y = expression(R^2),
    title = "Incremental Explanatory Power of Income"
  )

# Predicted SATJOB1 from regression: hold controls at their means, vary only RINCOME
pred <- predict(
  satjob_multiple_reg,
  newdata = data.frame(
    RINCOME = seq(
      min(new_df$RINCOME, na.rm = TRUE),
      max(new_df$RINCOME, na.rm = TRUE),
      length.out = 100
    ),
    RACE = mean(new_df$RACE, na.rm = TRUE),
    EDUC = mean(new_df$EDUC, na.rm = TRUE),
    SEX = mean(new_df$SEX, na.rm = TRUE),
    HAPPY = mean(new_df$HAPPY, na.rm = TRUE),
    WRKSLF = mean(new_df$WRKSLF, na.rm = TRUE)
  ),
  interval = "confidence"
)

pred_df <- data.frame(
  RINCOME = seq(
    min(new_df$RINCOME, na.rm = TRUE),
    max(new_df$RINCOME, na.rm = TRUE),
    length.out = 100
  ),
  fit = pred[,1],
  lwr = pred[,2],
  upr = pred[,3]
)

ggplot(pred_df, aes(x = RINCOME, y = fit)) +
  geom_line() +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2) +
  labs(
    x = "Income (RINCOME)",
    y = "Predicted Job Satisfaction (SATJOB1)",
    title = "Predicted Job Satisfaction Across Income Levels"
  )
