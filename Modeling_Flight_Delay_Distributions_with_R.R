##### R Project Central Limit Theorem with Flight Status Data
##### Name: Akshada Dharrao

##### TITLE: Central Limit Theorem Verification: Modeling Flight Delay Distributions with R

##### SUMMARY: This project investigates the Central Limit Theorem using real-world flight 
# delay data (a highly skewed population). It involves calculating descriptive statistics, 
# confirming non-normality via a Shapiro-Wilk test, and then simulating sampling distributions 
# of sample means in R for small and large sample sizes. The results confirm that the sampling 
# distribution approaches normality as n increases, validating the CLT.

##### LEARNING OUTCOMES:
# 1. Central Limit Theorem Validation
# 2. Statistical Normality Testing
# 3. Descriptive Statistics & R Programming 
# 4. Inferential Statistics Application 



## Table of state
	# Code 
	table(state)

	# Results here
# 	State
#  AK  CA  CO  DC  FL  GA  HI  IL  LA  MI  MN 
#  29 102  35  21  88  21  26  27  27  38  20 
#  MO  NC  NY  OH  PA  TN  TX  VA  WA  WI 
#  27  35  50  35  29  24  96  24  21  28 

	# What state appears most in the population? 
	# California appears to be the most in the population with a frequency count of 102

	# What state appears least in the population?
	# MN appears to be the least in the population with a frequency count of only 20.


## Find estimates for the Mean, Variance, Standard Deviation Estimates for delayed using Built-In R Functions

	# Mean Code 
	mean(delayed)

	# Mean results here
	[1] 112.0199

	# Variance Code
	var(delayed)
	
	# Variance results here
	[1] 67685.55

	# Standard Deviation Code
	sd(delayed)
	
	# Standard deviation results here
	[1] 260.1645
	
	
## Histogram of delayed timings
	breaks_vec <- seq(0, 4000, by = 500)
	hist(
		x = delayed,
   		breaks = breaks_vec,
   		right = FALSE,       # Left-closed, right-open intervals
   		ylim = c(0, 800),     # y-axis from 0 to 800
   		main = "Histogram of Delayed Times",
   		xlab = "Delay Time",
   		ylab = "Frequency"
	)

	# Description of histogram:
	# The histogram is skewed right. It is not symmetrix, bell-shaped or uniform. Most of the data appears to be in the lower 
	# delay intervals with the frequency dropping off as delay time increases.

	
# Shapiro-Wilk test on delayed
	# Code:
	shapiro.test(delayed)

	# Results here:
		Shapiro-Wilk normality test

	data:  delayed
	W = 0.42001, p-value < 2.2e-16

	# Do you think that your population is normally distributed (based on the p-value)? Reason: 
	# The p-value is 2.2e-16. Based on the p-value, we can conclude that the population is not normally distributed since the 
	# p-value is smaller than 0.05 and the null hypothesis can be rejected. 


# A function that designed to simulate sampling distributions of sample means and evaluate their normality using 
# the Shapiro-Wilk test: 
sampling_jp <- function(dataset, seed_value, num_samples, sizejp){
samples1 <- matrix(NA, nrow = num_samples, ncol = sizejp)
set.seed(seed_value)
for(i in 1:num_samples){
samples1[i,] <- sample(dataset, size = sizejp, replace = TRUE)
}
rowmeans1 <- rowMeans(samples1)
graph <- hist(rowmeans1, right = FALSE, xlab = "Sample Means",
main = "Histogram",
sub = paste("Size = ", sizejp))
sw <- shapiro.test(rowmeans1)
result <- list(SampleMeans = rowmeans1, Shapiro = sw, Histogram = graph)
return(result)
}  


# Brief description of num_samples if the value for it is 23:
	# Number of Samples (more information than "number of samples" is needed):
	# Setting the num_samples to 23 means we will be simulating 23 independent samples from the population of the sizejp. This helps analyze the behavior of the sample means.


# Description of what each individual part of the code does:
	# sample() does:
	# takes a sample of the specified size from the elements of x using either with or without replacement

	# dataset does:
	# provides the data that will be used to take a specific sample

	# size = sizejp does (also include what sizejp means):
	# size is a variable of the number of elements that it takes from s to create a sample. sizejp is number.

	# replace = TRUE does:
	# replace is boolean argument that decides whether sampling should be done with replacement or not.


# Build of sampling distribution of samples of delayed:
	run1 <- sampling_jp(
		dataset = delayed,
		seed_value = 708
		num_samples = 174, 
		sizejp = 13
	)
	
	# Shapiro-Wilk test results here
	$Shapiro

	Shapiro-Wilk normality
	test

	data:  rowmeans1
	W = 0.86777, p-value =
	3.148e-11


# Does it appear normally distributed?  Why or why not?
# Normally Distributed (Yes or No): No

# Reason using histogram:
# The histogram shows a noticeable right skew which means the data does not appear to be symmetrically distributed 
# suggesting that the data is not normally distributed.

# Reason using the Shapiro-Wilk Test:
# The p-value is far below the typical alpha level of 0.05 which indicates that the data significantly 
# deviates from a normal distribution.


# Build sampling distribution of samples of delayed
	run2 <- sampling_jp(dataset = delayed, seed_value = 708, num_samples = 174, sizejp = 790)

	#Shapiro-Wilk test results here
	$Shapiro

	Shapiro-Wilk normality
	test

	data:  rowmeans1
	W = 0.99732, p-value = 0.9911


# Does it appear normally distributed?  Why or why not?
	# Normally Distributed (Yes or No): Yes

	# Reason using histogram:
	# The histogram appears to have a bell-shaped symmetric distribution which suggests the data is normally distributed.

	# Reason using the Shapiro-Wilk Test:
	# The data appears to be normally distributed because the p-value is much greater than 0.05 which means we fail to 
	# reject the null hypothesis. 


# (Q13) CLT?
	# Do your results for (C9) contradict the CLT?:
	# Reason: No it does not becuase the CLT states that the sampling distribution of the sample mean will approach a 
	# normal distribution as the sample size increases. 


	# Do your results for (C11) contradict the CLT?:
	# Reason: The results of C11 don't contradict the CLT becuse the data is already normally distributed so it actually 
	# aligns well with the CLT. 


# (Q14) Expected Value of the Sample Mean using CLT formulas

	# Write down the explicit formula for E(Xbar): E(Xbar) = E(X)

	# Code for first sample size:
	> sample1 <- sample(delayed, size = 13, replace= FALSE)
	> mean(sample1)

	# Copy and paste results here
	[1] 63.38462

	# Code for second sample size:
	> sample2 <- sample(delayed, size=790, replace=FALSE)
	> mean(sample2)

	# Copy and paste results here
	[1] 110.6228
	
	
# (Q15) Standard Deviation of the Sample Mean using CLT formulas

	# Write down the explicit formula for SD(Xbar): SD(XBar) = [(SD(X)) / (sqrt(n))]

	# Code for first sample size:
	sd(sample1)

	# Copy and paste results here
	[1] 87.30744

	# Code for second sample size:
	sd(sample2)

	# Copy and paste results here
	[1] 257.319

	
# (C16) Average of the Sample Means from C9 and C11

	# Code for average of sample means from C9
	mean(run1$SampleMeans)

	# Copy and paste results here
	[1] 115.229

	# Code for average of sample means from C11
	mean(run2$SampleMeans)

	# Copy and paste results here
	[1] 112.6238
	
	
# (C17) Standard Deviation of the Sample Means from C9 and C11

	# Code for standard deviation of sample means from C9
	sd(run1$SampleMeans)

	# Copy and paste results here
	[1] 82.49538

	# Code for standard deviation of sample means from C11
	sd(run2$SampleMeans)

	# Copy and paste results here
	[1] 8.642337
	

# (Q18) Does the CLT approximation appear to get better as the sample size increased? Why or why not?

	# Does it get better? Yes the CLT approx appears to get better as the sample size increases

	# Reason: The CLT states that as the sample size increases, the sampling dist of the sample mean approaches a normal dist 
	# regardless of the original shape. 


# (Q19)
# What was the main sample statistic used? Sample mean

# When we found the sample statistic value, did we find it from the same population each time? Yes it was found from the same 
# population each time (delayed)
