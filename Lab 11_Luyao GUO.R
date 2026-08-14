# SETUP
setwd('/Users/coco/Downloads/Stats') # Change the code to the location of files in your own device.

# Exercise I
income <- read.csv("incomes.csv")
# 1:
addition_estimator <- function(x) {
  mu_hat_add <- mean(x) + 500/(length(x))
  return (mu_hat_add)
}
addition_estimator(c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15))

# 2:
first_ten_estimator <- function(x) {
  mu_hat_ten <- mean(x[1:10])
  return (mu_hat_ten)
}
first_ten_estimator(c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15))

# 3a: 
M <- 10000
result <- c()
for (i in 1:M){
  sim_sample <- sample(income$income, size = 20, replace = TRUE)
  result[i] <- addition_estimator(sim_sample)
}
# 3b:
plot(density(result), 
     main = "Sampling Distribution of mu_hat_add Estimator", 
     xlab = "mu_hat_add", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Population Mean", "Sample Mean (n = 20)"), 
       col = c("red", "orange"), 
       lwd = 2)
(mean(income$income) - mean(result))/mean(income$income) # Since income involves large figures, bias as a percentage of population mean should be a better interpretation of unbiasedness
## The estimator can be seemed as biased since we should always expect sampling bias with the addition term, so the expected value of estimator is not the estimand.
# 3c:
N <- c(15, 50, 100, 1000)
results <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample1 <- sample(income$income, size = N[j], replace = TRUE) # MY REVISION TO MAKE RESULT APPEND TO THE MATRIX: use income$income (a column, a vector) as the first argument, instead of using income directly (which is a df).
    results[i,j] <- addition_estimator(sim_sample1)
  }
}
plot(density(results[,1]), col = cols[1], lwd = 2,
     xlim = c(4000, 12000),
     ylim = c(0,0.003),
     main = "Sampling Distributions",
     ylab = "Sampling Density", xlab = "mu_hat_add")
abline(v = mean(results[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results)){
  lines(density(results[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("Sampling Mean (n = 15)","Sampling Mean (n = 50)","Sampling Mean (n = 100)","Sampling Mean (n = 1000)","Population Mean")
legend("topright", legend = labs, col=cols, lty = 2)
## As the sample size gets larger, the estimator converges to the population mean. That is to say, the estimator is consistent.

# 4: 
result1 <- c()
for (i in 1:M){
  sim_sample2 <- sample(income$income, size = 20, replace = TRUE)
  result1[i] <- first_ten_estimator(sim_sample2)
}

plot(density(result1), 
     main = "Sampling Distribution of mu_hat_ten Estimator", 
     xlab = "mu_hat_ten", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result1), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Population Mean", "Sample Mean (n = 20)"), 
       col = c("red", "orange"), 
       lwd = 2)
(mean(income$income) - mean(result1))/mean(income$income) # Since income involves large figures, bias as a percentage of population mean should be a better interpretation of unbiasedness
## The estimator can be seemed as unbiased since the sampling bias is small relative to the population mean.

results1 <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample3 <- sample(income$income, size = N[j], replace = TRUE)
    results1[i,j] <- first_ten_estimator(sim_sample3)
  }
}
plot(density(results1[,1]), col = cols[1], lwd = 2,
     xlim = c(4000, 12000),
     ylim = c(0,0.0005),
     main = "Sampling Distributions",
     ylab = "Sampling Density", xlab = "mu_hat_ten")
abline(v = mean(results1[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results1)){
  lines(density(results1[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results1[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("Sampling Mean (n = 15)","Sampling Mean (n = 50)","Sampling Mean (n = 100)","Sampling Mean (n = 1000)","Population Mean")
legend("topright", legend = labs, col=cols, lty = 2)
## The estimator does not seem to change with the sample size. That is to say, the estimator is inconsistent.

# 5 - MEAN: 
result_mean <- c()
for (i in 1:M){
  sim_sample4 <- sample(income$income, size = 20, replace = TRUE)
  result_mean[i] <- mean(sim_sample4)
}

plot(density(result_mean), 
     main = "Sampling Distribution of Sample Mean Estimator", 
     xlab = "Sample Mean", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result_mean), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Population Mean", "Sample Mean (n = 20)"), 
       col = c("red", "orange"), 
       lwd = 2)
(mean(income$income) - mean(result_mean))/mean(income$income) # Since income involves large figures, bias as a percentage of population mean should be a better interpretation of unbiasedness
## The estimator can be seemed as unbiased since the sampling bias is small relative to the population mean.

results_mean <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample5 <- sample(income$income, size = N[j], replace = TRUE)
    results_mean[i,j] <- mean(sim_sample5)
  }
}
plot(density(results_mean[,1]), col = cols[1], lwd = 2,
     xlim = c(5000, 10000),
     ylim = c(0,0.003),
     main = "Sampling Distributions",
     ylab = "Sampling Density", xlab = "Sample Mean")
abline(v = mean(results_mean[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results_mean)){
  lines(density(results_mean[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results_mean[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("Sampling Mean (n = 15)","Sampling Mean (n = 50)","Sampling Mean (n = 100)","Sampling Mean (n = 1000)","Population Mean")
legend("topright", legend = labs, col=cols, lty = 2)
## The estimator converges to the population mean as the sample size increases. That is to say, the estimator is inconsistent.

# 5 - MEDIAN: 
result_median <- c()
for (i in 1:M){
  sim_sample6 <- sample(income$income, size = 20, replace = TRUE)
  result_median[i] <- median(sim_sample6)
}

plot(density(result_median), 
     main = "Sampling Distribution of Sample Median Estimator", 
     xlab = "Sample Median", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result_median), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Population Mean", "Sample Mean (n = 20)"), 
       col = c("red", "orange"), 
       lwd = 2)
(mean(income$income) - mean(result_median))/mean(income$income) # Since income involves large figures, bias as a percentage of population mean should be a better interpretation of unbiasedness
## The estimator cannot be seemed as unbiased since the sampling bias isn't small relative to the population mean (~10% deviation)

results_median <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample7 <- sample(income$income, size = N[j], replace = TRUE)
    results_median[i,j] <- median(sim_sample7)
  }
}
plot(density(results_median[,1]), col = cols[1], lwd = 2,
     xlim = c(5000, 10000),
     ylim = c(0,0.006),
     main = "Sampling Distributions",
     ylab = "Sampling Density", xlab = "Sample Mean")
abline(v = mean(results_median[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results_median)){
  lines(density(results_median[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results_median[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("Sampling Mean (n = 15)","Sampling Mean (n = 50)","Sampling Mean (n = 100)","Sampling Mean (n = 1000)","Population Mean")
legend("topright", legend = labs, col=cols, lty = 2)
## The estimator does not seem to change with the sample size. That is to say, the estimator is inconsistent.

# 5-FINAL AGGREGRATION 1: Unbiasedness
par(mfrow = c(2, 2))
## Addition Estimator
result <- c()
for (i in 1:M){
  sim_sample <- sample(income$income, size = 20, replace = TRUE)
  result[i] <- addition_estimator(sim_sample)
}
plot(density(result), 
     main = "Sampling Dist. of (mu_hat_add)", 
     xlab = "mu_hat_add", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Pop. Mean", "Sample Mean"), 
       col = c("red", "orange"), 
       lwd = 2)

## First Ten Estimator:
result1 <- c()
for (i in 1:M){
  sim_sample2 <- sample(income$income, size = 20, replace = TRUE)
  result1[i] <- first_ten_estimator(sim_sample2)
}

plot(density(result1), 
     main = "Sampling Dist.(mu_hat_ten) ", 
     xlab = "mu_hat_ten", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result1), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Pop. Mean", "Sample Mean"), 
       col = c("red", "orange"), 
       lwd = 2)

## Mean Estimator
result_mean <- c()
for (i in 1:M){
  sim_sample4 <- sample(income$income, size = 20, replace = TRUE)
  result_mean[i] <- mean(sim_sample4)
}

plot(density(result_mean), 
     main = "Sampling Dist.(Sample Mean)", 
     xlab = "Sample Mean", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result_mean), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Pop. Mean", "Sample Mean"), 
       col = c("red", "orange"), 
       lwd = 2)

## Median Estimator
result_median <- c()
for (i in 1:M){
  sim_sample6 <- sample(income$income, size = 20, replace = TRUE)
  result_median[i] <- median(sim_sample6)
}

plot(density(result_median), 
     main = "Sampling Dist (Sample Median)", 
     xlim = c(3500, 16650),
     xlab = "Sample Median", 
     ylab = "Density",
     col = 'black',
     lwd = 3)
abline(v=mean(income$income), lwd = 2, col = 'red')
abline(v=mean(result_median), lwd = 2, col = 'orange')

legend("topright", 
       legend = c("Pop. Mean", "Sample Mean"), 
       col = c("red", "orange"), 
       lwd = 2)

# 5-FINAL AGGREGRATION 2: Consistency
par(mfrow = c(2, 2))
## Addition Estimator
results <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample1 <- sample(income$income, size = N[j], replace = TRUE) # MY REVISION TO MAKE RESULT APPEND TO THE MATRIX: use income$income (a column, a vector) as the first argument, instead of using income directly (which is a df).
    results[i,j] <- addition_estimator(sim_sample1)
  }
}
plot(density(results[,1]), col = cols[1], lwd = 2,
     xlim = c(4000, 12000),
     ylim = c(0,0.003),
     main = "Sampling Dist. (Addition)",
     ylab = "Sampling Density", xlab = "mu_hat_add")
abline(v = mean(results[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results)){
  lines(density(results[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("n = 15","n = 50","n = 100","n = 1000","Pop. Mean")
legend("topright", legend = labs, col=cols, lty = 2)

## First Ten Estimator:
results1 <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample3 <- sample(income$income, size = N[j], replace = TRUE)
    results1[i,j] <- first_ten_estimator(sim_sample3)
  }
}
plot(density(results1[,1]), col = cols[1], lwd = 2,
     xlim = c(4000, 12000),
     ylim = c(0,0.0005),
     main = "Sampling Dist. (First ten)",
     ylab = "Sampling Density", xlab = "mu_hat_ten")
abline(v = mean(results1[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results1)){
  lines(density(results1[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results1[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("n = 15","n = 50","n = 100","n = 1000","Pop. Mean")
legend("topright", legend = labs, col=cols, lty = 2)

## Mean Estimator
results_mean <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample5 <- sample(income$income, size = N[j], replace = TRUE)
    results_mean[i,j] <- mean(sim_sample5)
  }
}
plot(density(results_mean[,1]), col = cols[1], lwd = 2,
     xlim = c(5000, 10000),
     ylim = c(0,0.003),
     main = "Sampling Dist.(Mean)",
     ylab = "Sampling Density", xlab = "Sample Mean")
abline(v = mean(results_mean[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results_mean)){
  lines(density(results_mean[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results_mean[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("n = 15","n = 50","n = 100","n = 1000","Pop. Mean")
legend("topright", legend = labs, col=cols, lty = 2)

## Median Estimator
results_median <- matrix(NA,nrow = M, ncol = length(N))
for(j in 1:length(N)){
  for(i in 1:M){
    sim_sample7 <- sample(income$income, size = N[j], replace = TRUE)
    results_median[i,j] <- median(sim_sample7)
  }
}
plot(density(results_median[,1]), col = cols[1], lwd = 2,
     xlim = c(5000, 10000),
     ylim = c(0,0.006),
     main = "Sampling Dist. (Median)",
     ylab = "Sampling Density", xlab = "Sample Mean")
abline(v = mean(results_median[,1]), col = cols[1], lty = "dashed")

for(i in 2:ncol(results_median)){
  lines(density(results_median[,i]), col = cols[i], lwd = 2)
  abline(v = mean(results_median[,i]), col = cols[i], lty = "dashed")
}
abline(v=mean(income$income), lwd = 2, col = 'red')

labs <- c("n = 15","n = 50","n = 100","n = 1000","Pop. Mean")
legend("topright", legend = labs, col=cols, lty = 2)

# 5-FINAL VERDICT:
## Which estimator is unbiased? First_ten and Mean
## Which estimator is consistent? Addition and Mean
## Which estimator is more efficient than others? Addition and Mean
var(result) # variance of addition estimator
var(result1)  # variance of first ten estimator
var(result_mean)  # variance of mean estimator
var(result_median) # variance of median estimator
## Given the above, which estimator would you most prefer to use? Mean



