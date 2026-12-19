# Load required package
library(coda)

# Import dataset
export_data <- read.csv("MonthlyDataInBn.csv")

# Convert Month to Date format
export_data$Month <- as.Date(
  export_data$Month,
  format = "%m/%d/%Y"
)

# Sort chronologically before calculating growth
export_data <- export_data[order(export_data$Month), ]

head(export_data)
str(export_data)
summary(export_data)

#Calculate monthly export growth
export_data$Growth <- c(
  NA,
  diff(export_data$FOB_Bn) /
    head(export_data$FOB_Bn, -1) * 100
)

# Remove the first observation
export_data <- export_data[-1, ]

# Create binary outcome
export_data$Y <- ifelse(
  export_data$Growth > 0, 1L, 0L
)

head(export_data)
table(export_data$Y)
###
export_data$Month <- as.Date(export_data$Month)

# Verify the data type
class(export_data$Month)

# Check the date range
range(export_data$Month)

###

#Split the dataset

# Sort chronologically
export_data <- export_data[order(export_data$Month), ]

# Split the dataset
train <- subset(
  export_data,
  Month < as.Date("2024-10-01")
)

test <- subset(
  export_data,
  Month >= as.Date("2024-10-01")
)

# Calculate training statistics
n <- nrow(train)
K <- sum(train$Y)

# Calculate testing statistics
n_test <- nrow(test)
K_test <- sum(test$Y)

cat("Training observations:", n, "\n")
cat("Training growth months:", K, "\n")

cat("Testing observations:", n_test, "\n")
cat("Testing growth months:", K_test, "\n")

#Visualise the training and testing split

plot(
  export_data$Month,
  export_data$FOB_Bn,
  type = "n",
  main = "Knitted Apparel Export FOB",
  xlab = "Month",
  ylab = "Export FOB (Rs. Billion)"
)

lines(
  train$Month,
  train$FOB_Bn,
  col = "blue",
  lwd = 2
)

lines(
  test$Month,
  test$FOB_Bn,
  col = "darkgreen",
  lwd = 2
)

abline(
  v = as.Date("2024-10-01"),
  col = "red",
  lty = 2,
  lwd = 2
)

legend(
  "topleft",
  legend = c("Training", "Testing"),
  col = c("blue", "darkgreen"),
  lwd = 2
)

#Define the Bayesian model

# Prior parameters
a <- 1
b <- 1

# Log-posterior function
log_posterior <- function(theta, K, n, a, b) {
  
  if (theta <= 0 || theta >= 1) {
    return(-Inf)
  }
  
  log_likelihood <- dbinom(
    K, size = n, prob = theta, log = TRUE
  )
  
  log_prior <- dbeta(
    theta, shape1 = a, shape2 = b, log = TRUE
  )
  
  return(log_likelihood + log_prior)
}

#Implement the Metropolis algorithm

metropolis <- function(
    K, n, a = 1, b = 1,
    iterations = 20000,
    initial = 0.5,
    proposal_sd = 0.05) {
  
  samples <- numeric(iterations)
  current <- initial
  accepted <- 0
  
  samples[1] <- current
  
  for (i in 2:iterations) {
    
    # Propose a new parameter value
    candidate <- rnorm(1, current, proposal_sd)
    
    # Calculate log-posterior ratio
    log_ratio <-
      log_posterior(candidate, K, n, a, b) -
      log_posterior(current, K, n, a, b)
    
    # Calculate acceptance probability
    alpha <- exp(min(0, log_ratio))
    
    # Accept or reject candidate
    if (runif(1) < alpha) {
      current <- candidate
      accepted <- accepted + 1
    }
    
    # Store current parameter
    samples[i] <- current
  }
  
  return(list(
    samples = samples,
    acceptance_rate = accepted / (iterations - 1)
  ))
}

#Run the MCMC algorithm
set.seed(604)

result <- metropolis(
  K = K,
  n = n,
  a = 1,
  b = 1,
  iterations = 20000,
  initial = 0.5,
  proposal_sd = 0.05
)

# Acceptance rate
print(result$acceptance_rate)

# Remove first 2000 iterations (burn-in)
posterior_samples <- result$samples[-(1:2000)]

#Obtain posterior estimates

# Posterior mean
mean(posterior_samples)

# Posterior median
median(posterior_samples)

# Posterior standard deviation
sd(posterior_samples)

# 95% credible interval
quantile(posterior_samples, c(0.025, 0.975))

# Probability that growth is more likely than no growth
mean(posterior_samples > 0.5)

#MCMC convergence diagnostics
#Run multiple chains

set.seed(604)

initial_values <- c(0.2, 0.4, 0.6, 0.8)

chains <- lapply(
  initial_values,
  function(initial) {
    metropolis(
      K = K,
      n = n,
      a = 1,
      b = 1,
      iterations = 20000,
      initial = initial,
      proposal_sd = 0.05
    )
  }
)

# Acceptance rates
sapply(chains, function(x) x$acceptance_rate)

# Remove burn-in
burn_in <- 2000

retained_chains <- lapply(
  chains,
  function(x) x$samples[-(1:burn_in)]
)

#Convert samples to MCMC objects

mcmc_chains <- do.call(
  coda::mcmc.list,
  lapply(retained_chains, coda::mcmc)
)

#plots

traceplot(mcmc_chains)
densplot(mcmc_chains)
autocorr.plot(mcmc_chains)
#effectiveSize(mcmc_chains)
#Calculate Gelman–Rubin convergence statistic
gelman.diag(
  mcmc_chains,
  autoburnin = FALSE,
  multivariate = FALSE
)
#Combine posterior samples after checking convergence
posterior_samples <- unlist(retained_chains)

length(posterior_samples)

# Disable interactive plot prompts
par(ask = FALSE)

# Effective sample size
print(effectiveSize(mcmc_chains))

# Gelman-Rubin diagnostic
gelman.diag(
  mcmc_chains,
  autoburnin = FALSE,
  multivariate = FALSE
)

#Posterior results
# Posterior summary statistics

posterior_mean <- mean(posterior_samples)

posterior_median <- median(posterior_samples)

posterior_sd <- sd(posterior_samples)

credible_interval <- quantile(
  posterior_samples,
  c(0.025, 0.975)
)

prob_above_50 <- mean(
  posterior_samples > 0.5
)

posterior_results <- data.frame(
  Posterior_Mean = posterior_mean,
  Posterior_Median = posterior_median,
  Posterior_SD = posterior_sd,
  Lower_95 = credible_interval[1],
  Upper_95 = credible_interval[2],
  Probability_Above_50 = prob_above_50
)

print(round(posterior_results, 4))

#Visualise the posterior distribution

hist(
  posterior_samples,
  probability = TRUE,
  breaks = 40,
  col = "lightblue",
  border = "white",
  main = "Posterior Distribution of Export Growth Probability",
  xlab = expression(theta)
)

lines(
  density(posterior_samples),
  col = "blue",
  lwd = 2
)

abline(
  v = posterior_mean,
  col = "red",
  lwd = 2
)

abline(
  v = credible_interval,
  col = "darkgreen",
  lty = 2,
  lwd = 2
)

abline(v = 0.5, col = "black", lty = 3)

legend(
  "topright",
  legend = c("Posterior mean", "95% credible interval", "50% probability"),
  col = c("red", "darkgreen", "black"),
  lty = c(1, 2, 3),
  lwd = 2
)

#Validation against the analytical posterior

# Prior parameters
a <- 1
b <- 1

# Exact posterior parameters
a_post <- a + K
b_post <- b + n - K

# Analytical posterior mean
exact_mean <- a_post / (a_post + b_post)

# Analytical posterior standard deviation
exact_sd <- sqrt(
  (a_post * b_post) /
    ((a_post + b_post)^2 *
       (a_post + b_post + 1))
)

# Analytical credible interval
exact_CI <- qbeta(
  c(0.025, 0.975),
  a_post,
  b_post
)

# Analytical probability that theta > 0.5
exact_prob <- 1 - pbeta(
  0.5, a_post, b_post
)

# Compare MCMC and analytical results
comparison <- data.frame(
  Method = c("Metropolis MCMC", "Analytical"),
  Mean = c(posterior_mean, exact_mean),
  SD = c(posterior_sd, exact_sd),
  Lower_95 = c(credible_interval[1], exact_CI[1]),
  Upper_95 = c(credible_interval[2], exact_CI[2]),
  Prob_Above_50 = c(prob_above_50, exact_prob)
)

print(comparison, digits = 4)

#Visual comparison

hist(
  posterior_samples,
  probability = TRUE,
  breaks = 40,
  col = "lightblue",
  border = "white",
  main = "MCMC vs Analytical Posterior",
  xlab = expression(theta),
  xlim = c(0.3, 0.8)
)

curve(
  dbeta(x, a_post, b_post),
  from = 0,
  to = 1,
  add = TRUE,
  col = "red",
  lwd = 3
)

legend(
  "topright",
  legend = c("MCMC", "Analytical Beta posterior"),
  col = c("lightblue", "red"),
  lwd = 3
)

#Compare observed and replicated growth counts
set.seed(605)

# Select 4000 posterior samples
B <- 4000

theta_draws <- sample(
  posterior_samples,
  size = B
)

# Generate replicated training datasets
replicated_data <- sapply(
  theta_draws,
  function(p) {
    rbinom(n, size = 1, prob = p)
  }
)

# Count positive growth months
replicated_counts <- colSums(replicated_data)

# Observed number of growth months
observed_count <- sum(train$Y)

# Summary
cat("Observed growth months:", observed_count, "\n")

cat("Mean replicated growth months:",
    mean(replicated_counts), "\n")

quantile(
  replicated_counts,
  c(0.025, 0.975)
)
#Visualise the posterior predictive distribution
hist(
  replicated_counts,
  breaks = seq(
    min(replicated_counts) - 0.5,
    max(replicated_counts) + 0.5,
    by = 1
  ),
  col = "lightblue",
  border = "white",
  main = "Posterior Predictive Check: Growth Months",
  xlab = "Number of Growth Months"
)

abline(
  v = observed_count,
  col = "red",
  lwd = 3
)

legend(
  "topright",
  legend = "Observed Growth Months",
  col = "red",
  lwd = 3
)

#Calculate the posterior predictive tail probability
ppc_probability <- mean(
  replicated_counts >= observed_count
)

print(ppc_probability)

#Check consecutive export growth periods

# Function to calculate the longest growth sequence
longest_run <- function(y) {
  
  runs <- rle(y)
  
  max(c(0, runs$lengths[runs$values == 1]))
}

# Observed longest growth sequence
observed_run <- longest_run(train$Y)

# Replicated longest growth sequences
replicated_runs <- apply(
  replicated_data,
  2,
  longest_run
)

cat("Observed longest growth period:",
    observed_run, "\n")

cat("Mean replicated longest growth period:",
    mean(replicated_runs), "\n")

quantile(
  replicated_runs,
  c(0.025, 0.975)
)

hist(
  replicated_runs,
  breaks = seq(
    min(replicated_runs) - 0.5,
    max(replicated_runs) + 0.5,
    by = 1
  ),
  col = "lightgreen",
  border = "white",
  main = "Posterior Predictive Check: Growth Sequences",
  xlab = "Longest Consecutive Growth Period"
)

abline(
  v = observed_run,
  col = "red",
  lwd = 3
)

legend(
  "topright",
  legend = "Observed Longest Growth Sequence",
  col = "red",
  lwd = 3
)

#Generate posterior predictions

set.seed(606)

# Generate posterior predictive samples
predicted_growth <- rbinom(
  length(posterior_samples),
  size = n_test,
  prob = posterior_samples
)

# Expected number of growth months
expected_growth <- mean(predicted_growth)

# Predictive interval
predictive_interval <- quantile(
  predicted_growth,
  c(0.025, 0.975),
  type = 1
)

# Actual growth months
actual_growth <- sum(test$Y)

# Present results
cat("Expected growth months:",
    expected_growth, "\n")

cat("Actual growth months:",
    actual_growth, "\n")

print(predictive_interval)

predictive_probabilities <- prop.table(
  table(
    factor(predicted_growth, levels = 0:n_test)
  )
)

positions <- barplot(
  predictive_probabilities,
  col = "steelblue",
  main = "Posterior Predictive Distribution: Testing Period",
  xlab = "Number of Growth Months",
  ylab = "Predictive Probability"
)

abline(
  v = positions[actual_growth + 1],
  col = "red",
  lwd = 3
)

legend(
  "topleft",
  legend = "Actual Number of Growth Months",
  col = "red",
  lwd = 3
)

#Calculate the Brier score

# Predicted probability from Bayesian model
p_pred <- mean(posterior_samples)

# Bayesian model Brier score
brier_model <- mean(
  (test$Y - p_pred)^2
)

# Baseline model: probability = 0.5
brier_baseline <- mean(
  (test$Y - 0.5)^2
)

# Historical proportion baseline
brier_historical <- mean(
  (test$Y - K/n)^2
)

brier_results <- data.frame(
  Model = c(
    "Bayesian Model",
    "Equal Probability Baseline",
    "Historical Proportion"
  ),
  Brier_Score = c(
    brier_model,
    brier_baseline,
    brier_historical
  )
)

print(brier_results)

#Prior sensitivity comparison
#Run MCMC under different priors
set.seed(607)

# Define alternative priors
priors <- data.frame(
  Prior = c(
    "Beta(1,1)",
    "Beta(2,2)",
    "Beta(6,4)",
    "Beta(4,6)"
  ),
  a = c(1, 2, 6, 4),
  b = c(1, 2, 4, 6)
)

# Store results
sensitivity_results <- list()

sensitivity_summary <- data.frame()

for (i in 1:nrow(priors)) {
  
  # Run four chains for each prior
  prior_chains <- lapply(
    initial_values,
    function(initial) {
      
      metropolis(
        K = K,
        n = n,
        a = priors$a[i],
        b = priors$b[i],
        iterations = 20000,
        initial = initial,
        proposal_sd = 0.05
      )
    }
  )
  
  # Remove burn-in
  prior_retained <- lapply(
    prior_chains,
    function(x) x$samples[-(1:2000)]
  )
  
  # Check convergence
  prior_mcmc <- do.call(
    coda::mcmc.list,
    lapply(prior_retained, coda::mcmc)
  )
  
  prior_rhat <- gelman.diag(
    prior_mcmc,
    autoburnin = FALSE,
    multivariate = FALSE
  )$psrf[1, 1]
  
  prior_ess <- as.numeric(
    effectiveSize(prior_mcmc)
  )[1]
  
  # Combine posterior samples
  samples <- unlist(prior_retained)
  
  sensitivity_results[[priors$Prior[i]]] <- samples
  
  CI <- quantile(samples, c(0.025, 0.975))
  
  # Summarise results
  sensitivity_summary <- rbind(
    sensitivity_summary,
    data.frame(
      Prior = priors$Prior[i],
      Prior_Mean = priors$a[i] /
        (priors$a[i] + priors$b[i]),
      Posterior_Mean = mean(samples),
      Lower_95 = CI[1],
      Upper_95 = CI[2],
      Prob_Above_50 = mean(samples > 0.5),
      Rhat = prior_rhat,
      ESS = prior_ess
    )
  )
}

print(sensitivity_summary, digits = 4)

#Compare posterior distributions
colours <- c(
  "grey40",
  "blue",
  "darkgreen",
  "orange3"
)

# Calculate posterior densities
posterior_densities <- lapply(
  sensitivity_results,
  density
)

# Set common vertical axis
ymax <- max(
  sapply(posterior_densities, function(d) max(d$y))
)

plot(
  posterior_densities[[1]],
  col = colours[1],
  lwd = 2,
  xlim = c(0.3, 0.8),
  ylim = c(0, ymax * 1.05),
  main = "Prior Sensitivity Analysis",
  xlab = "Probability of Export Growth",
  ylab = "Posterior Density"
)

for (i in 2:length(posterior_densities)) {
  
  lines(
    posterior_densities[[i]],
    col = colours[i],
    lwd = 2
  )
}

abline(v = 0.5, lty = 2)

legend(
  "topright",
  legend = names(sensitivity_results),
  col = colours,
  lwd = 2
)