###===--- latent Tutorial ---===###
# by: Marcos Jimenez and Vithor R Franco
# 18 of September, 2025

### Install and load latent====
# devtools::install_github("marcosjnez/latent", force = TRUE)
library(latent)

### Data set====
## Get the dataset from the package
data <- gss82
head(data)
dim(data)

## Print the levels of each variable
lapply(1:ncol(data), function(i) {
  levels(data[,i])
})

## Generate 30 random missing observations
# Set seed for reproducibility
set.seed(1234)
# Define the number of missing cases
nmiss <- 30
# Select nmiss rows to transform to NA
missrow <- sample(1:nrow(data), size = nmiss)
# Select nmiss columns to transform to NA
misscol <- sample(1:ncol(data), size = nmiss, replace = TRUE)
# Loop over possible missingness
for(i in 1:nmiss) {
  data[missrow[i], misscol[i]] <- NA
}
# Loop over columns to check distribution of data
lapply(1:ncol(data), function(i) {
  table(data[,i], useNA="always") |> prop.table() |> round(digits=3)
})

### Fit the model: Discrete indicators====
## Define that the items are categorical
item <- rep("multinomial", ncol(data))

## Define the number of latent classes
nclasses <- 3

## Fit the multinomial model to the dataset
fit <- latent::lca(data = data, item = item, nclasses = nclasses,
                   penalties = TRUE, control = NULL, do.fit = TRUE)
# Basic summary
print(fit)
# Time taken to fit the model
fit@timing
# Estimated loglikelihood
fit@loglik
# Estimated penalized loglikelihood
fit@penalized_loglik
# Number of optimization iterations
fit@Optim$opt$iterations
# Check if the model converged
fit@Optim$opt$convergence

## Get fit indices
latent::getfit(fit)

## Inspect model objects
# Overall probabilities for each class
latent::latInspect(fit, what = "classes")
# The probability of each class per response per item
latent::latInspect(fit, what = "profile")
# Posterior probability for each respondent
head(latent::latInspect(fit, what = "posterior"))
# Most likely class - the latent "state"
latent::latInspect(fit, what = "state") |> table() |> prop.table() |> round(digits=3)
# All the observed response patterns
head(latent::latInspect(fit, what = "pattern"))
# Complete information table for each response pattern
head(latent::latInspect(fit, what = "table"))

## Get confidence intervals
CI <- latent::ci(fit, type = "standard", model = "user",
                 confidence = 0.95, digits = 2)
CI$table

### Exploratory LCA: Discrete indicators====
## Define the number of latent classes
nClassesVec <- 2:6

## Control parameters
control <- list(opt = "lbfgs", rstarts = 100, cores=15)

## Fit the multinomial model to the dataset
fitMult <- latent::lca(data = data, item = item, nclasses = nClassesVec,
                       penalties = TRUE, control = NULL, do.fit = TRUE)

## Get fit indices per model
fitPerModel <- sapply(fitMult, function(i) {
  latent::getfit(i)
})
# Identify each model per column
colnames(fitPerModel) <- paste0("Model_nC_",nClassesVec)
# Print the resulting table
fitPerModel

## Prepare dataset of fit indices per model
# Indices to compare
compare <- c("AIC", "BIC", "AIC3", "CAIC", "KIC", "SABIC")
color   <- c("red", "gold", "darkgreen", "blue", "magenta", "darkgray")
indices <- fitPerModel[compare,]
forPlot <- data.frame(x=rep(nClassesVec, each=length(compare)),
                      index=compare, y=c(indices))
## Create the plot
# Basic point plot
plot(forPlot$y ~ forPlot$x, xlab="Class Solution", ylab="Value",
     main="Elbow Plot of Information Criteria per Class Solution")
# Add default grid
grid()
# Draw lines for each index
for(i in seq_along(compare)) {
  what <- compare[i]
  lines(forPlot[forPlot$index == what,"y"] ~ forPlot[forPlot$index == what,"x"],
        col=color[i], lwd=2)
}
# Legend for interpretation
legend("topleft", legend=compare, col=color, lty=1, lwd=2, bty="p")

### Fit the model: Continuous indicators====
## Load the data set
data <- empathy[,1:6]

## Define the number of latent classes
nclasses <- 4

## Define that the items are continuous
item <- rep("gaussian", ncol(data))

## Generate 30 random missing observations
# Set seed for reproducibility
set.seed(1234)
# Define the number of missing cases
nmiss <- 30
# Select nmiss rows to transform to NA
missrow <- sample(1:nrow(data), size = nmiss)
# Select nmiss columns to transform to NA
misscol <- sample(1:ncol(data), size = nmiss, replace = TRUE)
# Loop over possible missingness
for(i in 1:nmiss) {
  data[missrow[i], misscol[i]] <- NA
}

## Fit the Gaussian model to the dataset
fit <- latent::lca(data = data, item = item, nclasses = nclasses,
                   penalties = TRUE, control = NULL, do.fit = TRUE)
# Return general model fit info
fit
# Get specific information
fit@timing
fit@loglik
fit@penalized_loglik
fit@Optim$opt$iterations
fit@Optim$opt$convergence

## Get fit indices
latent::getfit(fit)

## Elbow plot
# Define the number of latent classes
nClassesVec <- 2:6

# Control parameters
control <- list(opt = "lbfgs", rstarts = 100, cores=15)

## Fit the multinomial model to the dataset
fitMult <- latent::lca(data = data, item = item, nclasses = nClassesVec,
                       penalties = TRUE, control = NULL, do.fit = TRUE)

# Get fit indices per model
fitPerModel <- sapply(fitMult, function(i) {
  latent::getfit(i)
})
# Identify each model per column
colnames(fitPerModel) <- paste0("Model_nC_",nClassesVec)
# Print the resulting table
fitPerModel

# Prepare dataset of fit indices per model
# Indices to compare
compare <- c("AIC", "BIC", "AIC3", "CAIC", "KIC", "SABIC")
color   <- c("red", "gold", "darkgreen", "blue", "magenta", "darkgray")
indices <- fitPerModel[compare,]
forPlot <- data.frame(x=rep(nClassesVec, each=length(compare)),
                      index=compare, y=c(indices))
# Create the plot
# Basic point plot
plot(forPlot$y ~ forPlot$x, xlab="Class Solution", ylab="Value",
     main="Elbow Plot of Information Criteria per Class Solution")
# Add default grid
grid()
# Draw lines for each index
for(i in seq_along(compare)) {
  what <- compare[i]
  lines(forPlot[forPlot$index == what,"y"] ~ forPlot[forPlot$index == what,"x"],
        col=color[i], lwd=2)
}
# Legend for interpretation
legend("bottomleft", legend=compare, col=color, lty=1, lwd=2, bty="p")

### Fit the model: Mixed indicators====
## Load the data set
data <- cancer[, 1:6]
names(data)

## Define that the type of each item
item <- c("gaussian", "gaussian",
          "multinomial", "multinomial",
          "gaussian", "gaussian")

## Define the number of latent classes
nclasses <- 3

## Regularization
penalties <- list(
  class = list(alpha = 1), # Regularization for class probabilities
  prob  = list(alpha = 1), # Regularization for conditional probabilities
  sd    = list(alpha = 1)  # Regularization for standard deviations
)

## Control parameters for the optimizer
#' The em-lbfgs optimizer runs EM 50 times, then pick up the 10 sets of
#' parameter values with best loglik, and submits these sets to LBFGS to get
#' the final convergence.
control <- list(opt = "em-lbfgs",
                rstarts_em = 50L, # Number of random starts with EM
                rstarts = 10L,    # Number of random starts with LBFGS
                cores = 32L)      # Number of cores

## Fit the Mixed model to the dataset
fit <- latent::lca(data = data, item = item, nclasses = nclasses,
                    penalties = penalties, control = control, do.fit = TRUE)
# Return general model fit info
fit
# Get specific information
fit@timing
fit@loglik
fit@penalized_loglik
fit@Optim$opt$iterations
fit@Optim$opt$convergence

## Get fit indices
latent::getfit(fit)

## Elbow plot
# Define the number of latent classes
nClassesVec <- 2:6

# Control parameters
control <- list(opt = "lbfgs", rstarts = 100, cores=15)

## Fit the multinomial model to the dataset
fitMult <- latent::lca(data = data, item = item, nclasses = nClassesVec,
                       penalties = TRUE, control = NULL, do.fit = TRUE)

# Get fit indices per model
fitPerModel <- sapply(fitMult, function(i) {
  latent::getfit(i)
})
# Identify each model per column
colnames(fitPerModel) <- paste0("Model_nC_",nClassesVec)
# Print the resulting table
fitPerModel

# Prepare dataset of fit indices per model
# Indices to compare
compare <- c("AIC", "BIC", "AIC3", "CAIC", "KIC", "SABIC")
color   <- c("red", "gold", "darkgreen", "blue", "magenta", "darkgray")
indices <- fitPerModel[compare,]
forPlot <- data.frame(x=rep(nClassesVec, each=length(compare)),
                      index=compare, y=c(indices))
# Create the plot
# Basic point plot
plot(forPlot$y ~ forPlot$x, xlab="Class Solution", ylab="Value",
     main="Elbow Plot of Information Criteria per Class Solution")
# Add default grid
grid()
# Draw lines for each index
for(i in seq_along(compare)) {
  what <- compare[i]
  lines(forPlot[forPlot$index == what,"y"] ~ forPlot[forPlot$index == what,"x"],
        col=color[i], lwd=2)
}
# Legend for interpretation
legend("bottomleft", legend=compare, col=color, lty=1, lwd=2, bty="p")

### Confirmatory Factor analysis====
## Load the traditional dataset
data <- HolzingerSwineford1939

## Specify the model using lavaan's syntax
model <- 'visual  =~ x1 + x2 + x3
          textual =~ x4 + x5 + x6
          speed   =~ x7 + x8 + x9'

## Choose the estimator
estimator <- "ml"

## Set the controls for the optimization algorithm
control <- list(opt = "lbfgs", maxit = 1000L, rstarts = 1L,
                cores = 1L, eps = 1e-05)

## Fit the model
fit <- latent::cfast(data, model = model,
                     estimator = estimator, cor = "pearson",
                     std.lv = TRUE, positive = FALSE,
                     control = control, do.fit = TRUE)

## Get detailed summary
summary(fit)
# Get specific information
fit@timing
fit@loglik
fit@penalized_loglik
fit@Optim$opt$iterations
fit@Optim$opt$convergence

## Get fit indices
latent::getfit(fit)

## Inspect model objects
# Factor loadings
latent::latInspect(fit, what = "loadings", digits = 3)
# Latent correlations
latent::latInspect(fit, what = "psi", digits = 3)
# Uniqueness
latent::latInspect(fit, what = "uniquenesses", digits = 3)
# Estimated correlation matrix
latent::latInspect(fit, what = "rhat", digits = 3)

### Compare our method to lavaan====
## Load the required library
library(lavaan)

## Specify a problematic model
model <- 'visual  =~ x1 + x2 + x3
          textual =~ x4 + x5 + x6
          speed   =~ x7 + x8 + x9
          x1 ~~ x5
          x1 ~~ x4
          x4 ~~ x5
          x4 ~~ x6'

## Specify the estimator
estimator <- "ml"

## Fit the model using lavaan
fit2 <- lavaan::cfa(model, data = HolzingerSwineford1939, estimator = "ml",
                    std.lv = TRUE, std.ov = TRUE)
# Basic summary
print(fit2)
# Check the problem with the loadings
lavaan::lavInspect(fit2, what = "est")$lambda
# Check the problem with the observed variances
lavaan::lavInspect(fit2, what = "est")$theta

## Fit the model using latent
# Specify adequate optimization settings
control <- list(opt = "lbfgs", maxit = 1000L, rstarts = 100L,
                cores = 16L, eps = 1e-05)
# Fit the model
fit <- latent::cfast(data, model = model,
                     estimator = estimator, cor = "pearson",
                     std.lv = TRUE, positive = TRUE,
                     control = control, do.fit = TRUE)
# Basic summary
print(fit)
# Check the problem with the loadings
latent::latInspect(fit, what = "loadings", digits = 3)
# Check the problem with the observed variances
latent::latInspect(fit, what = "theta", digits = 3)

####====---- THE END ----====####