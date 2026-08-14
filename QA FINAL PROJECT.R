# SETUP
setwd('/Users/coco/Downloads/Quantitative Economics Final') 
# Please change the above code to the location of files in your own device.
raw_data <- read.csv("GSSdata2018_cleaned.csv")

# DATA CLEANING (variable selection & recoding)
library(tidyverse)
# Variable Selection:
new_df <- raw_data[, c("SEX", "CHILDS", "RINCOME", "EDUC", "YEARSJOB", "SPWRKSTA")]

# Recoding SEX, CHILDS and SPWRKSTA variables in standard dummy format:
new_df <- new_df %>%
  mutate(
    SEX = ifelse(SEX == 1, 1, 0), # Men have SEX = 1 and women have SEX = 0.
    CHILDS = ifelse(CHILDS > 0, 1, 0) 
  )
summary(new_df)

# Sub dfs from new_df:
women_df <- new_df %>% filter(SEX == 0)
men_df <- new_df %>% filter(SEX == 1)
ppl_w_spouse_df <- new_df %>% filter(SPWRKSTA != 0)
ppl_w_spouse_df <- ppl_w_spouse_df %>%
  mutate(
    SPWRKSTA = ifelse(SPWRKSTA > 2, 0, 1),
  )

# CONTEXT VISUALIZATIONS
# Correlation between explanatory variables
library(corrplot)
corrplot(cor(new_df[, c(1, 2, 4, 5, 6)]),method = 'number')
# Sample composition bar chart:  share of each income/gender/racial/education/happiness/self-employment status group.
ggplot(
  new_df,
  aes(
    x = factor(
      RINCOME,
      levels = c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
      labels = c(
        "NA",
        "< $1k",
        "$1k–2,999",
        "$3k–3,999",
        "$4k–4,999",
        "$5k–5,999",
        "$6k–6,999",
        "$7k–7,999",
        "$8k–9,999",
        "$10k–14,999",
        "$15k–19,999",
        "$20k–24,999",
        "> $25k"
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
## Parenthood Status
ggplot(
  new_df,
  aes(x = factor(CHILDS, levels = c(0, 1), labels = c("Non-Parents", "Parents")))
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Parenthood Status",
    y = "Share of Sample",
    title = "Sample Composition by Parenthood Status (GSS 2018)"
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
## Experience Level
ggplot(new_df[new_df$YEARSJOB >= 0, ], # RAW DISTRIBUTION
       aes(x = YEARSJOB, y = after_stat(count / sum(count)))) +
  geom_histogram() +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Years at current job",
    y = "Share of sample",
    title = "Distribution of Job Tenure (Proportion)"
  )

ggplot(                         # CATEGORIAL DISTRIBUTION
  new_df[new_df$YEARSJOB >= 0, ],
  aes(
    x = cut(
      YEARSJOB,
      breaks = c(0, 1, 5, 15, Inf),
      labels = c("<1 year", "1–5 years", "6–15 years", "15+ years")
    )
  )
) +
  geom_bar(aes(y = after_stat(prop), group = 1)) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Years at current job",
    y = "Share of sample",
    title = "Sample Composition by Job Tenure"
  )
## Spouse Work Status
ggplot(
  ppl_w_spouse_df,
  aes(x = factor(SPWRKSTA, levels = c(0, 1), labels = c("Spouse Not Working", "Working Spouse")))
) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Spouse Working Status",
    y = "Share of Sample",
    title = "Sample Composition by Spouse Working Status (GSS 2018)"
  ) 

# Sample composition bar chart: share of parents vs non-parents by sex.
ggplot(new_df, aes(x = factor(SEX), fill = factor(CHILDS))) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(labels = c("Women", "Men")) +
  scale_fill_manual(
    values = c("gray70", "steelblue"),
    labels = c("No children", "Has children")
  ) +
  labs(
    x = "Sex",
    y = "Share of respondents",
    fill = "Parenthood status",
    title = "Share of Parents vs Non-Parents by Sex"
  ) 
# Box-and-wisker plots of income, for men/women with/without kids
ggplot(new_df, aes(
  x = interaction(SEX, CHILDS),
  y = RINCOME
)) +
  geom_boxplot() +
  scale_x_discrete(
    labels = c(
      "Women, No Children",
      "Mothers",
      "Men, No Children",
      "Fathers"
    )
  ) +
  labs(
    x = "Sex and Parenthood Status",
    y = "Individual Income",
    title = "Income Distribution by Sex and Parenthood"
  )
# Box-and-wisker plots of income, for men/women with/without a working spouse
ggplot(ppl_w_spouse_df,
  aes(
    x = interaction(SEX, SPWRKSTA),
    y = RINCOME,
  )
) +
  geom_boxplot() +
  scale_x_discrete(
    labels = c(
      "Women, working Spouse",
      "Women, non-working Spouses",
      "Men, working Spouse",
      "Men, non-working Spouse"
    )
  ) +
  labs(
    x = "Spouse Employment Status",
    y = "Individual Income",
    title = "Income by Spouse Employment Status and Sex"
  )
# Income distribution plot by group: Mothers vs childless women; Fathers vs childless men
ggplot(
  new_df[new_df$SEX == 0 & new_df$RINCOME > 0, ],
  aes(x = factor(RINCOME), fill = factor(CHILDS))
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("gray70", "steelblue"),
    labels = c("Childless women", "Mothers")
  ) +
  labs(
    x = "Income category",
    y = "Share of women",
    fill = "",
    title = "Income Distribution: Mothers vs Childless Women"
  )
ggplot(
  new_df[new_df$SEX == 1 & new_df$RINCOME > 0, ],
  aes(x = factor(RINCOME), fill = factor(CHILDS))
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("gray70", "steelblue"),
    labels = c("Childless men", "Fathers")
  ) +
  labs(
    x = "Income category",
    y = "Share of men",
    fill = "",
    title = "Income Distribution: Fathers vs Childless Men"
  )
# Income distribution plot by group: Women / Men with / without a working spouse
ggplot(
  ppl_w_spouse_df[ppl_w_spouse_df$SEX == 0 & ppl_w_spouse_df$RINCOME > 0, ],
  aes(
    x = factor(RINCOME),
    fill = factor(SPWRKSTA)
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("gray70", "steelblue"),
    labels = c("No working spouse", "Working spouse")
  ) +
  labs(
    x = "Income category",
    y = "Share of women",
    fill = "",
    title = "Income Distribution: Women by Spouse Employment Status"
  )
ggplot(
  ppl_w_spouse_df[ppl_w_spouse_df$SEX == 1 & ppl_w_spouse_df$RINCOME > 0, ],
  aes(
    x = factor(RINCOME),
    fill = factor(SPWRKSTA)
  )
) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c("gray70", "steelblue"),
    labels = c("No working spouse", "Working spouse")
  ) +
  labs(
    x = "Income category",
    y = "Share of men",
    fill = "",
    title = "Income Distribution: Men by Spouse Employment Status"
  )


# REGRESSION ANALYSIS
# Simple regressions for men and women, RINCOME vs. CHILDS
rincome_simple_reg_women <- lm(RINCOME ~ CHILDS, data = women_df)
summary(rincome_simple_reg_women)
rincome_simple_reg_men <- lm(RINCOME ~ CHILDS, data = men_df)
summary(rincome_simple_reg_men)
# Multiple regression for men and women, RINCOME vs. CHILDS
rincome_reg <- lm(RINCOME ~ SEX + CHILDS + SEX*CHILDS + EDUC + YEARSJOB + SPWRKSTA, data = new_df)
summary(rincome_reg)


# OTHER VISUALIZATIONS
# Scatter plots with OLS for two simple regressions, RINCOME vs. CHILDS.
ggplot(women_df, aes(x = CHILDS, y = RINCOME)) + geom_point() + 
  geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs(
    title = "Income and Motherhood",
    x = "Motherhood Status (1 = mother; 0 = non-mother)",
    y = "Income Bracket")
ggplot(men_df, aes(x = CHILDS, y = RINCOME)) + geom_point() + 
  geom_smooth(method = "lm", se = FALSE, color = "red")+
  labs(
    title = "Income and Fatherhood",
    x = "Fatherhood Status (1 = father; 0 = non-father)",
    y = "Income Bracket")

# Coefficient Plot for estimated coefficients for each DV from regression, with 95% CI.
coef_est <- coef(rincome_reg)
ci <- confint(rincome_reg, level = 0.95)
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

# Predicted RINCOME from regression: holding other controls constant at their average, vary only SEX and CHILDS
pred <- predict(
  rincome_reg,
  newdata = data.frame(
    SEX = c(0, 0, 1, 1),
    CHILDS = c(0, 1, 0, 1),
    EDUC = mean(new_df$EDUC, na.rm = TRUE),
    YEARSJOB = mean(new_df$YEARSJOB, na.rm = TRUE),
    SPWRKSTA = mean(new_df$SPWRKSTA, na.rm = TRUE)
  ),
  interval = "confidence"
)
ggplot(
  data.frame(
    group = c(
      "Women, no kids",
      "Women, kids",
      "Men, no kids",
      "Men, kids"
    ),
    fit = pred[,1],
    lwr = pred[,2],
    upr = pred[,3]
  ),
  aes(x = group, y = fit)
) +
  geom_point() +
  geom_errorbar(aes(ymin = lwr, ymax = upr), width = 0.2) +
  labs(
    x = "",
    y = "Predicted RINCOME",
    title = "Predicted Income by Sex and Parenthood"
  )

# Predicted RINCOME from regression: holding other controls constant at their average, vary only SPWRKSTA
## For Women:
pred_women <- predict(
  rincome_reg,
  newdata = data.frame(
    SEX = 0,
    CHILDS = c(0, 0, 1, 1),
    SPWRKSTA = c(0, 1, 0, 1),
    EDUC = mean(ppl_w_spouse_df$EDUC, na.rm = TRUE),
    YEARSJOB = mean(ppl_w_spouse_df$YEARSJOB, na.rm = TRUE)
  ),
  interval = "confidence"
)
ggplot(
  data.frame(
    kids = c("No kids", "No kids", "Kids", "Kids"),
    spouse = c("No working spouse", "Working spouse",
               "No working spouse", "Working spouse"),
    fit = pred_women[,1],
    lwr = pred_women[,2],
    upr = pred_women[,3]
  ),
  aes(x = kids, y = fit, color = spouse)
) +
  geom_point(position = position_dodge(width = 0.3), size = 2) +
  geom_errorbar(
    aes(ymin = lwr, ymax = upr),
    position = position_dodge(width = 0.3),
    width = 0.2
  ) +
  labs(
    x = "",
    y = "Predicted RINCOME",
    color = "",
    title = "Predicted Income of Women by Parenthood and Spouse Employment"
  )
## For Men:
pred_men <- predict(
  rincome_reg,
  newdata = data.frame(
    SEX = 1,
    CHILDS = c(0, 0, 1, 1),
    SPWRKSTA = c(0, 1, 0, 1),
    EDUC = mean(ppl_w_spouse_df$EDUC, na.rm = TRUE),
    YEARSJOB = mean(ppl_w_spouse_df$YEARSJOB, na.rm = TRUE)
  ),
  interval = "confidence"
)
ggplot(
  data.frame(
    kids = c("No kids", "No kids", "Kids", "Kids"),
    spouse = c("No working spouse", "Working spouse",
               "No working spouse", "Working spouse"),
    fit = pred_men[,1],
    lwr = pred_men[,2],
    upr = pred_men[,3]
  ),
  aes(x = kids, y = fit, color = spouse)
) +
  geom_point(position = position_dodge(width = 0.3), size = 2) +
  geom_errorbar(
    aes(ymin = lwr, ymax = upr),
    position = position_dodge(width = 0.3),
    width = 0.2
  ) +
  labs(
    x = "",
    y = "Predicted RINCOME",
    color = "",
    title = "Predicted Income of Men by Parenthood and Spouse Employment"
  ) 

