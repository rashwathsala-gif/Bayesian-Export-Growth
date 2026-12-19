# Bayesian Estimation of Monthly Export Growth Probability

## Project Overview

This study estimates the probability of positive monthly export growth for Sri Lanka's knitted apparel category using Bayesian inference and the random-walk Metropolis MCMC algorithm.

The dataset contains 117 monthly export FOB observations from January 2016 to September 2025.

## Methodology

- Data preparation and chronological training/testing split
- Bayesian inference using a Beta-Binomial model
- Manual implementation of the Metropolis MCMC algorithm
- MCMC convergence diagnostics
- Posterior estimation
- Posterior predictive checking
- Out-of-sample predictive assessment
- Prior sensitivity analysis

## Reproducibility

1. Download the repository files.
2. Open `Bayesian_Assignment_results.Rmd` in RStudio.
3. Install the required R packages.
4. Place the dataset in the same directory as the R Markdown file.
5. Run the code or knit the document to HTML.

Random seeds are specified in the analysis to ensure reproducibility.

## Main Results

- Posterior mean: 0.5365
- Posterior standard deviation: 0.0479
- 95% credible interval: (0.4413, 0.6300)
- Probability of the growth parameter exceeding 0.5: 77.86%
- Gelman–Rubin diagnostic: 1.00
- Effective sample size: 9356.701

## Author

Rashmi Wathsala

DSA 604 – Bayesian Computation
