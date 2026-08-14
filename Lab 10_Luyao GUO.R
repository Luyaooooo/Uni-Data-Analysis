# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercise I
senators <- read.csv("senators.csv")
# 1: The distribution does not look normal, as evidenced by the right-skewed histrogram and the fact that the mean is much more than the median (they should be around the same if normal).
hist(senators$Raised, xlab = 'Funding Amounts', main = "Funding Distribution")

# 2:
dens_rep <- density(senators$Raised[senators$Party == 'R'])
dens_dem <- density(senators$Raised[senators$Party == 'D'])
plot (dens_rep,
      col = "red", 
      lwd = 2, 
      main = "Density of Funds Raised by Party", 
      xlab = "Funding Amounts (Dollars)", 
      ylab = "Density")
lines(dens_dem, col = "blue", lwd = 2)
legend("topright", 
       legend = c("Republican", "Democrat"), 
       col = c("red", "blue"), 
       lwd = 2)

# 3: 
Q1 <- quantile(senators$Raised, 0.25)
Q3 <- quantile(senators$Raised, 0.75)
IQR_val <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_val
upper_bound <- Q3 + 1.5 * IQR_val
outliers <- senators$Senator[senators$Raised < lower_bound | senators$Raised > upper_bound]
outliers # "John Kerry (D-Mass)"; "Rick Santorum (R-Pa)*"; "Charles E. Schumer (D-NY) "; "Hillary Rodham Clinton (D-NY)*"

senators_clean <- senators[!senators$Senator %in% outliers, ]
mean(senators_clean$Raised)
median(senators_clean$Raised)
sd(senators_clean$Raised)

dens_rep1 <- density(senators_clean$Raised[senators_clean$Party == 'R'])
dens_dem1 <- density(senators_clean$Raised[senators_clean$Party == 'D'])
plot (dens_rep1,
      col = "red", 
      lwd = 2, 
      main = "Density of Funds Raised by Party (Outliers Excluded)", 
      xlab = "Funding Amounts (Dollars)", 
      ylab = "Density")
lines(dens_dem1, col = "blue", lwd = 2)
abline(v = mean(senators$Raised), lty = 2, lwd = 2, col = "green")
abline(v = median(senators$Raised), lty = 2, lwd = 2, col = "yellow") 
abline(v = mean(senators_clean$Raised), lty = 4, lwd = 2, col ="darkgreen") 
abline(v = median(senators_clean$Raised), lty = 4, lwd = 2, col = "orange")

legend("topright", 
       legend = c("Republican", "Democrat", "Old Mean", "Old Median", "New Mean", "New Median"), 
       col = c("red", "blue","green","yellow","darkgreen","orange"), 
       lwd = 2)
## Findings: 1) There are nearly no change in the general shape of the funding distribution as they are still right-skewed.
## 2) The changes in mean is larger than the changes in median before and after the removal of outliers.
## 3) Implications: the median can be a better measure of central tendency in the cases of non-normal distributions, as it is more robust to the presence to outliers.

# 4:
senators$Experiment_Group <- sample(c(1, 0), size = nrow(senators), replace = TRUE)
joint_counts <- table(senators$Party, senators$Experiment_Group)
joint_prob_table <- prop.table(joint_counts)
joint_prob_table 
cond_prob <- joint_prob_table["D", "1"] / (sum(joint_prob_table[, "1"])) # P (Democrat ｜ Treated) = Joint Prob (Democrat, Treated) / Marginal Prob (Treated)
cond_prob # The conditional probability that a treated senator is a Democrat is 44.44% for my trial.

# Exercise II
Vdem <- read.csv("VDemRed.csv")
# 1:
Vdem$Regime <- ifelse (Vdem$polyarchy > 0.6, "democracy",
                       ifelse(Vdem$polyarchy >= 0.4 & Vdem$polyarchy <= 0.6, "hybrid", 
                              "authoritarian"))

# 2: 
plot(Vdem$polyarchy, Vdem$gdp_pc, 
     col = ifelse(Vdem$Regime == "democracy", "blue",
                  ifelse(Vdem$Regime == "hybrid", "orange", "red")),
     pch = ifelse(Vdem$Regime == "democracy", 17,
                  ifelse(Vdem$Regime == "hybrid", 15, 16)),
     main = "Relationship Between GDP per Capita and Polyarchy Index", 
     xlab = "Polyarchy Index", 
     ylab = "GDP per Capita (USD)")
legend("topright", 
       legend = c("Democracy (> 0.6)", "Hybrid (0.4 - 0.6)", "Authoritarian (< 0.4)"),
       col = c("blue", "orange", "red"), 
       pch = c(17, 15, 16))

# 3: The implication from the box plots is that democracies tend to have higher gdp per-capita compared to authoritarian and hybrid regimes. 
## But since there are many GDP outliers in the authoritarian regimes, the relationship between gdp_pc and regime type isn't necessarily linear. 
mean(Vdem$gdp_pc [Vdem$Regime == "democracy"])
mean(Vdem$gdp_pc [Vdem$Regime == "authoritarian"])
mean(Vdem$gdp_pc [Vdem$Regime == "hybrid"])
boxplot(Vdem$gdp_pc ~ Vdem$Regime, 
        main = "Distribution of GDP per Capita by Regime Type",
        xlab = "Regime Type",
        ylab = "GDP per Capita (USD)",
        col = c("red", "blue", "orange"))

# 4: The fact that the mean is greater than the median shows that the distribution of GDP per capita is right-skewed.
plot(density(Vdem$gdp_pc), 
     main = "Density Distribution of GDP per Capita", 
     xlab = "GDP per Capita (USD)", 
     ylab = "Density",
     lwd = 3)
abline(v = mean(Vdem$gdp_pc),   col = "red",  lty = 2, lwd = 2)
abline(v = median(Vdem$gdp_pc), col = "blue", lty = 4, lwd = 2)
legend("topright", 
       legend = c(paste0("Mean: $", round(mean(Vdem$gdp_pc), 2)), 
                  paste0("Median: $", round(median(Vdem$gdp_pc), 2))), 
       col = c("red", "blue"), 
       lty = c(2, 4),
       lwd = 2)

# 5:
plot(density(Vdem$polyarchy[Vdem$unequal==0]), 
     main = "Density Distribution of Polyarchy Index", 
     xlab = "Polyarchy Index", 
     ylab = "Density",
     col = 'red',
     lwd = 3)
lines(density(Vdem$polyarchy[Vdem$unequal==1]), col = "blue", lwd = 2)
legend("topleft", 
       legend = c("Equal Regimes", "Unequal Regimes"), 
       col = c("red", "blue"), 
       lwd = 2)

joint_counts1 <- table(Vdem$Regime, Vdem$unequal)
joint_prob_table1 <- prop.table(joint_counts1)
joint_prob_table1 <- round(joint_prob_table1, 2)
cond_prob1 <- joint_prob_table1["democracy", "1"] / (sum(joint_prob_table1[, "1"])) # P (Democracy ｜ Unequal) = Joint Prob (Democracy, Unequal) / Marginal Prob (Unequal)
cond_prob1 # The conditional probability that an unequal regime is a democracy is 33.3%.
      
# Exercise III
# 1:
aftertax <- function(x) {
  after_tax_price <- x*1.08
  round(after_tax_price,digits=0)
}
aftertax(100)

# 2:
norm_median <- function(n, m, s) {
  random_draws <- rnorm(n = n, mean = m, sd = s)
  return(median(random_draws))
}
norm_median(n = 1000, m = 50, s = 10)

# 3:
birthday <- function(n) {
  if (n > 365) return(1)
  numerator <- prod(365:(365 - n + 1))
  denominator <- 365^n
  prob <- 1 - (numerator / denominator)
  return(prob)
}
m <- 1
while(birthday(m) <= 0.8) {
  m <- m + 1
}
m # The smallest class size where the probability exceeds .8 is 35.